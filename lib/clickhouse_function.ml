open Sql
open Sql.Type

type error =
  | Unknown_name
  | Invalid_arity

let variables count = List.init count (fun index -> Var index)
let array_of element = Compound_of (Array element)
let array_kind element = Compound (Array (strict element))

module Aggregate = struct
  let entries =
    let fixed ret args = Sql.signature (F (ret, args)) in
    let float = Typ (depends Float) in
    [
      ["count"], (fun arity ->
        fixed (Typ (strict Int)) (if Int.equal arity 0 then [] else [Typ (depends Any)]) arity);
      ["sum"; "min"; "max"; "any"; "anyLast"; "anyHeavy"; "quantileExact";
       "groupBitAnd"; "groupBitOr"; "groupBitXor"], fixed (Var 0) [Var 0];
      ["argMin"; "argMax"], fixed (Var 0) [Var 0; Var 1];
      ["avg"; "quantile"; "quantileTiming"; "median"; "stddevPop"; "stddevSamp"; "varPop"; "varSamp"],
        fixed float [Var 0];
      ["covarPop"; "covarSamp"; "corr"], fixed float [Var 0; Var 1];
      ["uniq"; "uniqExact"; "uniqCombined"; "uniqCombined64"; "uniqHLL12"; "uniqTheta"], (fun arity ->
        if arity < 1 then None else Some (Typ (strict UInt64), variables arity));
      ["groupArray"; "groupUniqArray"; "topK"], fixed (array_of (Var 0)) [Var 0];
      ["quantiles"], fixed (Typ (strict (array_kind Float))) [Var 0];
    ] |> List.concat_map (fun (names, signature) -> List.map (fun name -> name, signature) names)

  type combinator =
    | If [@as "if"]
    | Array_values [@as "array"]
    | Distinct [@as "distinct"]
    | Or_default [@as "ordefault"]
    | State [@as "state"]
    | Merge [@as "merge"]
  [@@deriving enumerate, to_string]

  let resolve =
    let names = List.map (fun (name, signature) -> String.lowercase_ascii name, signature) entries in
    let apply combinator signature arity =
      match combinator with
      | If -> Option.map (fun (ret, args) -> ret, args @ [Typ (depends Bool)]) (signature (arity - 1))
      | Array_values ->
        Option.map (fun (ret, args) -> ret, List.map array_of args) (signature arity)
      | Distinct | Or_default -> signature arity
      | State -> Option.map (fun (_, args) -> Typ (strict Blob), args) (signature arity)
      | Merge when Int.equal arity 1 ->
        (* The state does not carry its argument types; only a fixed result survives. *)
        List.find_map signature [0; 1; 2]
        |> Option.map (fun (ret, _) ->
          let ret = match ret with
            | Typ _ -> ret
            | Var _ | Compound_of _ -> Typ (depends Any)
          in
          ret, [Typ (depends Any)])
      | Merge -> None
    in
    let rec parse name =
      match List.assoc_opt name names with
      | Some _ as signature -> signature
      | None ->
        List.find_map (fun combinator ->
          let suffix = combinator_to_string combinator in
          if String.ends_with ~suffix name then
            let base = String.sub name 0 (String.length name - String.length suffix) in
            Option.map (apply combinator) (parse base)
          else None)
          all_of_combinator
    in
    fun name arity ->
      match name with
      | "count" | "sum" | "avg" | "min" | "max" -> Error Unknown_name
      | _ ->
        match parse name with
        | None -> Error Unknown_name
        | Some signature ->
          signature arity
          |> Option.map (fun (ret, args) -> Agg (Typed (ret, args)))
          |> Stdlib.Option.to_result ~none:Invalid_arity
end

let functions =
  let table = Hashtbl.create 512 in
  let register names resolve =
    List.iter (fun name ->
      let key = String.lowercase_ascii name in
      if Hashtbl.mem table key then invalid_arg ("Duplicate ClickHouse function: " ^ name);
      Hashtbl.add table key (name, resolve)) names
  in
  let each names signatures =
    register names (fun arity ->
      List.find_opt (fun signature -> Option.is_some (Sql.signature signature arity)) signatures)
  in
  let optional_last ret args last = [F (ret, args); F (ret, args @ [last])] in
  let any = Typ (depends Any) in
  let text = Typ (depends Text) in
  let returns kind = Typ (depends kind) in
  let always kind = Typ (strict kind) in
  let element = Var 0 in
  let array = array_of element in
  let map = Compound_of (Map (Var 0, Var 1)) in
  let predicate = Compound_of (Fun ([element], always Bool)) in
  let conversions ?(extra = []) names kind =
    let standard = F (returns kind, [element]) in
    List.iter (fun name ->
      each [name] (standard :: extra);
      each [name ^ "OrZero"; name ^ "OrDefault"] [standard];
      each [name ^ "OrNull"] [F (Typ (nullable kind), [element])]) names
  in
  let hash = Multi { ret = returns UInt64; fixed_args = [any]; repeating_pattern = [any] } in
  let json kind = Multi { ret = returns kind; fixed_args = [text]; repeating_pattern = [any] } in
  register ["arrayMap"] (fun arity ->
    if arity < 2 then None
    else
      let elements = variables (arity - 1) in
      let result = Var (arity - 1) in
      Some (F (array_of result, Compound_of (Fun (elements, result)) :: List.map array_of elements)));
  register ["arrayElement"] (function 2 -> Some Element_access | _ -> None);
  register ["array"] (function
    | 0 -> Some (F (always (array_kind Any), []))
    | arity -> Some (F (array, List.init arity (fun _ -> element))));
  register ["map"] (function
    | 0 -> Some (F (always (Compound (Map (strict Any, strict Any))), []))
    | arity ->
      Sql.multi_args ~fixed_args:[] ~repeating_pattern:[Var 0; Var 1] arity
      |> Result.map (fun args -> F (map, args))
      |> Result.to_option);
  register ["tuple"] (fun arity ->
    let elements = variables arity in
    Some (F (Compound_of (Tuple elements), elements)));
  register ["multiIf"] (fun arity ->
    let branch = [returns Bool; element] in
    Sql.multi_args ~fixed_args:branch ~repeating_pattern:branch (arity - 1)
    |> Result.map (fun args -> F (element, args @ [element]))
    |> Result.to_option);
  conversions ["toInt8"; "toInt16"; "toInt32"; "toInt64"] Int;
  conversions ["toUInt8"; "toUInt16"; "toUInt32"; "toUInt64"] UInt64;
  conversions ["toFloat32"; "toFloat64"] Float;
  conversions ["toDate"; "toDate32"] Datetime;
  conversions ~extra:[F (returns Datetime, [element; text])] ["toDateTime"] Datetime;
  conversions ["toUUID"] Blob;
  conversions ["toBool"] Bool;
  each ["toString"] (optional_last (returns Text) [element] text);
  each ["toDateTime64"] (optional_last (returns Datetime) [element; any] text);
  each ["toDecimal32"; "toDecimal64"; "toDecimal128"; "toDecimal256"]
      [F (returns (Decimal { precision = None; scale = None }), [Var 0; any])];
  each ["today"; "yesterday"] [F (always Datetime, [])];
  each ["now"] [F (always Datetime, []); F (always Datetime, [text])];
  each ["now64"] [F (always Datetime, []); F (always Datetime, [any]); F (always Datetime, [any; text])];
  each
      ["toStartOfYear"; "toStartOfQuarter"; "toStartOfMonth"; "toStartOfWeek"; "toStartOfDay";
       "toStartOfHour"; "toStartOfMinute"; "toStartOfSecond"; "toStartOfFiveMinutes";
       "toStartOfFiveMinute"; "toStartOfTenMinutes"; "toStartOfFifteenMinutes"; "toMonday";
       "toTimeZone"]
      (optional_last (returns Datetime) [element] text);
  each ["toStartOfInterval"] (optional_last (returns Datetime) [element; any] text);
  each
      ["toYear"; "toQuarter"; "toMonth"; "toDayOfMonth"; "toDayOfWeek"; "toDayOfYear"; "toHour";
       "toMinute"; "toSecond"; "toYYYYMM"; "toYYYYMMDD"; "toYYYYMMDDhhmmss"; "toUnixTimestamp";
       "toISOWeek"; "toISOYear"; "toRelativeDayNum"]
      (optional_last (returns Int) [element] text);
  each ["dateDiff"; "date_diff"] (optional_last (returns Int) [text; element; Var 1] text);
  each ["dateAdd"; "date_add"; "dateSub"; "date_sub"] [F (returns Datetime, [text; any; Var 0])];
  each
      ["addSeconds"; "addMinutes"; "addHours"; "addDays"; "addWeeks"; "addMonths"; "addQuarters";
       "addYears"; "subtractSeconds"; "subtractMinutes"; "subtractHours"; "subtractDays";
       "subtractWeeks"; "subtractMonths"; "subtractQuarters"; "subtractYears"]
      [F (returns Datetime, [Var 0; any])];
  each ["formatDateTime"] (optional_last (returns Text) [element; text] text);
  each ["parseDateTimeBestEffort"; "parseDateTimeBestEffortOrZero"]
      (optional_last (returns Datetime) [text] text);
  each ["parseDateTimeBestEffortOrNull"] (optional_last (Typ (nullable Datetime)) [text] text);
  each ["fromUnixTimestamp"] [F (returns Datetime, [any])];
  each ["isNull"; "isNotNull"] [F (always Bool, [any])];
  each ["length"; "lengthUTF8"] [F (returns UInt64, [Var 0])];
  each ["empty"; "notEmpty"] [F (returns Bool, [Var 0])];
  each
      ["lowerUTF8"; "upperUTF8"; "trimBoth"; "trimLeft"; "trimRight"; "reverse"; "base64Encode";
       "base64Decode"]
      [F (returns Text, [text])];
  each ["replaceAll"; "replaceOne"; "replaceRegexpAll"; "replaceRegexpOne"] [F (returns Text, [text; text; text])];
  each ["position"; "positionCaseInsensitive"; "positionUTF8"] [F (returns UInt64, [text; text])];
  each ["startsWith"; "endsWith"; "match"] [F (returns Bool, [text; text])];
  each ["extract"] [F (returns Text, [text; text])];
  each ["extractAll"; "splitByChar"; "splitByString"; "splitByRegexp"] [F (returns (array_kind Text), [text; text])];
  each ["arrayStringConcat"] (optional_last (returns Text) [array] text);
  each ["leftPad"; "rightPad"] (optional_last (returns Text) [text; returns Int] text);
  each ["cityHash64"; "sipHash64"; "xxHash64"; "murmurHash3_64"; "farmHash64"; "xxh3"] [hash];
  each ["JSONExtractString"; "JSONExtractRaw"] [json Text];
  each ["JSONExtractInt"] [json Int];
  each ["JSONExtractUInt"; "JSONLength"] [json UInt64];
  each ["JSONExtractFloat"] [json Float];
  each ["JSONExtractBool"; "JSONHas"] [json Bool];
  each ["JSONExtractKeys"] [json (array_kind Text)];
  each ["arrayFilter"] [F (array, [predicate; array])];
  each ["arraySum"] [F (element, [array]); F (Var 1, [Compound_of (Fun ([element], Var 1)); array])];
  each ["has"] [F (always Bool, [array; element])];
  each ["arrayJoin"; "arrayMin"; "arrayMax"; "arrayProduct"] [F (element, [array])];
  each ["arrayAvg"] [F (returns Float, [array])];
  each ["hasAny"; "hasAll"] [F (always Bool, [array; array])];
  each ["indexOf"; "countEqual"] [F (always UInt64, [array; element])];
  each ["arrayConcat"] [Multi { ret = array; fixed_args = [array]; repeating_pattern = [array] }];
  each
      ["arrayDistinct"; "arrayReverse"; "arrayCompact";
       "arrayShuffle"; "arrayPopBack"; "arrayPopFront"]
      [F (array, [array])];
  each ["arraySort"; "arrayReverseSort"] [F (array, [array]); F (array, [Compound_of (Fun ([element], Var 1)); array])];
  each ["arrayExists"; "arrayAll"] [F (always Bool, [predicate; array])];
  each ["arrayCount"] [F (always UInt64, [array]); F (always UInt64, [predicate; array])];
  each ["arrayFirst"; "arrayLast"] [F (element, [predicate; array])];
  each ["arrayFirstIndex"; "arrayLastIndex"] [F (always UInt64, [predicate; array])];
  each ["arraySlice"] (optional_last array [array; returns Int] (returns Int));
  each ["arrayPushBack"; "arrayPushFront"] [F (array, [array; element])];
  each ["arrayUniq"] [F (always UInt64, [array])];
  each ["arrayEnumerate"] [F (always (array_kind UInt64), [array])];
  each ["range"] (optional_last (always (array_kind UInt64)) [any] any);
  each ["arrayZip"]
    (List.map (fun arity ->
      let elements = variables arity in
      F (array_of (Compound_of (Tuple elements)), List.map array_of elements)) [2; 3]);
  each ["arrayFlatten"; "flatten"] [F (array, [array_of array])];
  each ["mapKeys"] [F (array_of (Var 0), [map])];
  each ["mapValues"] [F (array_of (Var 1), [map])];
  each ["mapContains"] [F (always Bool, [map; Var 0])];
  each ["toTypeName"] [F (always Text, [any])];
  each ["generateUUIDv4"] [F (always Blob, [])];
  each ["rand"; "rand64"] [F (always UInt64, [])];
  each ["intDiv"; "intDivOrZero"] [F (Var 0, [Var 0; Var 0])];
  each ["row_number"; "rank"; "dense_rank"] [Agg (Typed (always UInt64, []))];
  table

let names =
  List.map fst Aggregate.entries
  @ List.of_seq (Seq.map fst (Hashtbl.to_seq_values functions))
  |> List.sort_uniq String.compare

let resolve name argument_count =
  let name = String.lowercase_ascii name in
  match Hashtbl.find_opt functions name with
  | Some (_, signature) -> Stdlib.Option.to_result ~none:Invalid_arity (signature argument_count)
  | None -> Aggregate.resolve name argument_count
