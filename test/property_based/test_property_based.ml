(* Property-based laws for Type and Meta. *)

open Printf
open ExtLib
open OUnit
open Sqlgg
open Sql

let any_of l = QCheck.Gen.(oneof (List.map return l))

let arb_type =
  let open QCheck.Gen in
  let simple = Type.[ Int; UInt64; Text; Blob; Float; Bool; Datetime; Json; Json_path; One_or_all; Any ] in
  let ctors = list_size (int_range 1 3) (any_of [ "a"; "b"; "c" ]) in
  let kind = oneof [
    any_of simple;
    map2 (fun ctors is_closed -> Type.Union { ctors = Type.Enum_kind.make ctors; is_closed }) ctors bool;
    map (fun s -> Type.StringLiteral s) (any_of [ "a"; "b"; "{}" ]);
    map (fun f -> Type.FloatingLiteral f) (any_of [ 0.; 1.5 ]);
    map2 (fun precision scale -> Type.Decimal { precision; scale }) (option (int_range 1 10)) (option (int_range 0 4));
  ] in
  QCheck.make ~print:Type.show
    (map2 (fun t nullability -> { Type.t; nullability }) kind (any_of Type.[ Nullable; Strict; Depends ]))

let same_result a b =
  match a, b with
  | None, None -> true
  | Some a, Some b -> Type.equal a b
  | None, Some _ | Some _, None -> false

let qcheck (QCheck2.Test.Test cell) =
  QCheck2.Test.get_name cell >:: (fun () ->
    try QCheck2.Test.check_cell_exn ~rand:(Random.State.make [| 42 |]) cell
    with QCheck2.Test.Test_fail (_, msgs) -> assert_failure (String.concat "\n" msgs))

let arb_meta =
  let open QCheck.Gen in
  let entry = pair (any_of [ "module"; "get_column"; "set_param" ]) (any_of [ "A"; "B" ]) in
  QCheck.make ~print:(Format.asprintf "%a" Meta.pp)
    (map Meta.of_list (list_size (int_range 0 3) entry))

let arb_opt_meta = QCheck.option arb_meta

let same_meta a b =
  match a, b with
  | None, None -> true
  | Some a, Some b -> Meta.equal a b
  | None, Some _ | Some _, None -> false

let test_meta_laws = List.map qcheck [
  QCheck.Test.make ~count:2000 ~name:"common is commutative"
    (QCheck.pair arb_opt_meta arb_opt_meta)
    (fun (a, b) -> same_meta (Meta.common a b) (Meta.common b a));
  QCheck.Test.make ~count:2000 ~name:"common is associative"
    (QCheck.triple arb_opt_meta arb_opt_meta arb_opt_meta)
    (fun (a, b, c) -> same_meta (Meta.common a (Meta.common b c)) (Meta.common (Meta.common a b) c));
  QCheck.Test.make ~count:2000 ~name:"common is idempotent"
    arb_opt_meta (fun a -> same_meta (Meta.common a a) a);
  QCheck.Test.make ~count:2000 ~name:"an absent meta is the identity"
    arb_opt_meta (fun a -> same_meta (Meta.common None a) a);
  QCheck.Test.make ~count:2000 ~name:"an empty meta absorbs"
    arb_opt_meta
    (fun a -> same_meta (Meta.common (Some (Meta.empty ())) a) (Some (Meta.empty ())));
  QCheck.Test.make ~count:2000 ~name:"merge_right is associative"
    (QCheck.triple arb_meta arb_meta arb_meta)
    (fun (a, b, c) -> Meta.equal (Meta.merge_right a (Meta.merge_right b c)) (Meta.merge_right (Meta.merge_right a b) c));
  QCheck.Test.make ~count:2000 ~name:"merge_right keeps every key of the right side"
    (QCheck.pair arb_meta arb_meta)
    (fun (a, b) ->
      let m = Meta.merge_right a b in
      Prelude.String_map.for_all (fun k v -> Option.map_default (String.equal v) false (Meta.find_opt m k)) b);
  QCheck.Test.make ~count:2000 ~name:"merge_right keeps the left keys the right side does not mention"
    (QCheck.pair arb_meta arb_meta)
    (fun (a, b) ->
      let m = Meta.merge_right a b in
      Prelude.String_map.for_all (fun k v ->
        Option.is_some (Meta.find_opt b k)
        || Option.map_default (String.equal v) false (Meta.find_opt m k)) a);
  QCheck.Test.make ~count:2000 ~name:"an undeclared side does not erase"
    arb_meta (fun a -> Meta.equal (Meta.shared [ a; Meta.empty () ]) a);
]

let enums_of_different_shape a b =
  match a.Type.t, b.Type.t with
  | Type.Union x, Type.Union y -> not (Type.Enum_kind.Ctors.equal x.ctors y.ctors)
  | _ -> false

let test_type_laws = List.map qcheck [
  (* TODO enums of different shape are excluded: we keep one direction failing on purpose,
     see the TODO in order_kind. *)
  QCheck.Test.make ~count:2000 ~name:"common_type is commutative"
    (QCheck.pair arb_type arb_type)
    (fun (a, b) ->
      QCheck.assume (not (enums_of_different_shape a b));
      same_result (Type.common_type a b) (Type.common_type b a));
  QCheck.Test.make ~count:2000 ~name:"common_type is idempotent"
    arb_type
    (fun a -> same_result (Type.common_type a a) (Some a));
  QCheck.Test.make ~count:2000 ~name:"subtype and supertype are defined together"
    (QCheck.pair arb_type arb_type)
    (fun (a, b) -> Bool.equal (Option.is_some (Type.subtype a b)) (Option.is_some (Type.supertype a b)));
  QCheck.Test.make ~count:2000 ~name:"a nullable side makes the result nullable"
    (QCheck.pair arb_type arb_type)
    (fun (a, b) ->
      match Type.common_type a b with
      | Some r -> not (Type.is_nullable a || Type.is_nullable b) || Type.is_nullable r
      | None -> true);
  QCheck.Test.make ~count:2000 ~name:"two strict sides stay strict"
    (QCheck.pair arb_type arb_type)
    (fun (a, b) ->
      match Type.common_type a b with
      | Some r -> not (Type.is_strict a && Type.is_strict b) || Type.is_strict r
      | None -> true);
]

module Narrowing_model = struct

  let t1 = Sql.make_table_name "t1"
  let t2 = Sql.make_table_name "t2"

  let columns = [| t1, "a"; t2, "a"; t1, "b" |]
  let n_columns = Array.length columns
  let all_columns = Array.to_list (Array.init n_columns (fun i -> i))

  let show_column i = let (tn, name) = columns.(i) in sprintf "%s.%s" (Sql.show_table_name tn) name
  let show_column_set m =
    "{" ^ String.concat ", " (List.map show_column (List.filter (Array.get m) all_columns)) ^ "}"

  let refs = [|
    [ { cname = "a"; tname = Some t1; cpos = Sql.dummy_pos } ];
    [ { cname = "a"; tname = Some t2; cpos = Sql.dummy_pos } ];
    [ { cname = "b"; tname = Some t1; cpos = Sql.dummy_pos }; { cname = "b"; tname = None; cpos = Sql.dummy_pos } ];
  |]

  let column_of_ref (c : col_name) =
    let hit i =
      let (tn, name) = columns.(i) in
      String.equal name c.cname && Option.map_default (Sql.equal_table_name tn) true c.tname
    in
    match List.filter hit all_columns with
    | [ i ] -> Some i
    | [] | _ :: _ :: _ -> None

  let call kind parameters = Sql.fn "test" kind parameters
  let conj a b = call (Logical And) [ a; b ]
  let neg a = call Negation [ a ]
  let is_not_null a = call (Comparison Is_not_null) [ a ]
  let subquery =
    let select =
      { source_pos = None; columns = []; from = None; where = None;
        group = []; having = None }
    in
    SelectExpr ({ select_complete = { select = select, []; order = []; limit = None;
                                      select_row_locking = None }; cte = None }, `AsValue)

  let like a b = call Like [ a; b ]
  let like_escape a b esc = call Like_escape [ like a b; esc ]

  let list_param = make_located ~value:(Some "p") ~pos:(0, 0)

  let in_param kind x =
    let arg = Inparam (make_param ~id:list_param ~typ:(Source_type.depends Any), Meta.empty ()) in
    InChoice (list_param, kind, call Membership [ x; arg ])

  let in_tuple_list kind exprs =
    InTupleList (make_located ~pos:(0, 0)
      ~value:{ exprs; param_id = list_param; kind_in_tuple_list = kind })

  let binary_comparisons = [ Comp_equal; Comp_num_eq; Comp_num_cmp; Comp_text_cmp; Not_distinct_op ]

  let narrowed e =
    let resolve (c : col_name) : table_name Schema.Source.Attr.t option =
      column_of_ref c |> Option.map (fun i ->
        let (tn, name) = columns.(i) in
        { Schema.Source.Attr.attr = make_attribute' name Type.(nullable Int); sources = [ tn ] })
    in
    (Narrowing.narrow_columns ~resolve ~constrains:(fun _ -> true) e)
      .Narrowing.Attr_refinement.not_null

  let any_of l = QCheck2.Gen.(oneof (List.map return l))

  let gen_column =
    let open QCheck2.Gen in
    int_range 0 (n_columns - 1) >>= fun i -> map Sql.column (any_of refs.(i))

  let rec gen_scalar depth =
    let open QCheck2.Gen in
    if depth <= 0 then gen_column
    else oneof_weighted [
      5, gen_column;
      2, map2 (fun a b -> call (Arith (Source_type.depends Any)) [ a; b ])
           (gen_scalar (depth - 1)) (gen_scalar (depth - 1));
      2, map2 (fun a b -> call (Null_handling (Coalesce (Type.Var 0, Type.Var 0))) [ a; b ])
           (gen_scalar (depth - 1)) (gen_scalar (depth - 1));
      1, map2 (fun a b -> call (Null_handling If_null) [ a; b ])
           (gen_scalar (depth - 1)) (gen_scalar (depth - 1));
      2, map2 (fun branches else_ ->
           Case (dummy_loc { case = None; branches; else_ }))
           (list_size (int_range 1 2)
              (map2 (fun when_ then_ -> { when_; then_ }) (gen_cond (depth - 1)) (gen_scalar (depth - 1))))
           (option (gen_scalar (depth - 1)));
      1, map3 (fun scrutinee branches else_ ->
           Case (dummy_loc { case = Some scrutinee; branches; else_ }))
           (gen_scalar (depth - 1))
           (list_size (int_range 1 2)
              (map2 (fun when_ then_ -> { when_; then_ }) (gen_scalar (depth - 1)) (gen_scalar (depth - 1))))
           (option (gen_scalar (depth - 1)));
    ]

  and gen_cond depth =
    let open QCheck2.Gen in
    let scalar = gen_scalar (min depth 2) in
    let leaf = oneof_weighted [
      4, map3 (fun op a b -> call (Comparison op) [ a; b ]) (any_of binary_comparisons) scalar scalar;
      2, map is_not_null scalar;
      2, map (fun x -> call (Comparison Is_null) [ x ]) scalar;
      2, map2 (fun x l -> call Membership (x :: l)) scalar (list_size (int_range 1 2) scalar);
      2, map (fun x -> call Membership [ x; subquery ]) scalar;
      1, map3 (fun x lo hi -> call Range [ x; lo; hi ]) scalar scalar scalar;
      2, map2 in_param (any_of [ `In; `NotIn ]) scalar;
      2, map2 in_tuple_list (any_of [ `In; `NotIn ]) (list_size (int_range 1 2) scalar);
      2, map3 (fun op quantifier x -> call (Quantified_comparison { op; quantifier }) [ x; subquery ])
           (any_of binary_comparisons) (any_of [ `Any; `All ]) scalar;
      1, map2 like scalar scalar;
      1, map3 like_escape scalar scalar scalar;
    ] in
    if depth <= 0 then leaf
    else oneof_weighted [
      3, leaf;
      3, map2 conj (gen_cond (depth - 1)) (gen_cond (depth - 1));
      3, map2 (fun a b -> call (Logical Or) [ a; b ]) (gen_cond (depth - 1)) (gen_cond (depth - 1));
      2, map2 (fun a b -> call (Logical Xor) [ a; b ]) (gen_cond (depth - 1)) (gen_cond (depth - 1));
      2, map neg (gen_cond (depth - 1));
      2, map2 (fun branches else_ ->
           Case (dummy_loc { case = None; branches; else_ }))
           (list_size (int_range 1 2)
              (map2 (fun when_ then_ -> { when_; then_ }) (gen_cond (depth - 1)) (gen_cond (depth - 1))))
           (option (gen_cond (depth - 1)));
      2, map3 (fun scrutinee branches else_ ->
           Case (dummy_loc { case = Some scrutinee; branches; else_ }))
           scalar
           (list_size (int_range 1 2)
              (map2 (fun when_ then_ -> { when_; then_ }) scalar (gen_cond (depth - 1))))
           (option (gen_cond (depth - 1)));
      1, map2 (fun a b ->
           Choices (make_located ~value:(Some "q") ~pos:(0, 0),
             [ { ctor = make_located ~value:(Some "A") ~pos:(0, 0); ctor_pos = (0, 0); body = Some a };
               { ctor = make_located ~value:(Some "B") ~pos:(0, 0); ctor_pos = (0, 0); body = Some b } ]))
           (gen_cond (depth - 1)) (gen_cond (depth - 1));
    ]

  type element = Equal | Distinct | Null
  type in_side = Empty_list | One_tuple of element list

  type row = { cols : int option array; sub : int option list; in_side : in_side }

  let in_sides arity =
    let rec patterns n =
      if n = 0 then [ [] ]
      else List.concat_map (fun c -> List.map (List.cons c) (patterns (n - 1))) [ Equal; Distinct; Null ]
    in
    Empty_list :: List.map (fun p -> One_tuple p) (patterns arity)

  let rec max_in_arity e =
    let own =
      match e with
      | InChoice (_, _, Fun { kind = Membership; parameters = _ :: _; _ }) -> 1
      | InTupleList { value = { exprs; _ }; _ } -> List.length exprs
      | Value _ | Param _ | Inparam _ | Choices _ | InChoice _ | Fun _ | SelectExpr _
      | Column _ | OptionActions _ | Case _ | Of_values _ -> 0
    in
    List.fold_left (fun acc e -> max acc (max_in_arity e)) own (Sql.sub_exprs e)

  let kleene_and a b =
    match a, b with
    | Some false, _ | _, Some false -> Some false
    | Some true, Some true -> Some true
    | None, _ | _, None -> None
  let kleene_or a b =
    match a, b with
    | Some true, _ | _, Some true -> Some true
    | Some false, Some false -> Some false
    | None, _ | _, None -> None

  let in_side_holds row values =
    let compare_element element x =
      match x, element with
      | None, _ | Some _, Null -> None
      | Some _, Equal -> Some true
      | Some _, Distinct -> Some false
    in
    match row.in_side with
    | Empty_list -> Some false
    | One_tuple pattern ->
      List.fold_left2 (fun acc element x -> kleene_and acc (compare_element element x))
        (Some true) (List.take (List.length values) pattern) values

  let rec eval_scalar row = function
    | Column c -> Option.map_default (Array.get row.cols) None (column_of_ref c.collated)
    | Fun { kind = Arith _; parameters = [ a; b ]; _ } ->
      (match eval_scalar row a, eval_scalar row b with Some a, Some b -> Some (a + b) | _ -> None)
    | Fun { kind = Null_handling (Coalesce _ | If_null); parameters = [ a; b ]; _ } ->
      (match eval_scalar row a with None -> eval_scalar row b | v -> v)
    | Case { value = { case; branches; else_ }; _ } ->
      let rec taken = function
        | [] -> Option.map_default (eval_scalar row) None else_
        | b :: rest -> if guard row case b = Some true then eval_scalar row b.then_ else taken rest
      in
      taken branches
    | Value _ -> None
    | Fun _ | Param _ | Inparam _ | Choices _ | InChoice _ | SelectExpr _
    | InTupleList _ | OptionActions _ | Of_values _ as e ->
      failwith ("oracle: not a scalar: " ^ Format.asprintf "%a" Sql.pp_expr e)

  and strict_binop op row a b =
    match eval_scalar row a, eval_scalar row b with Some a, Some b -> Some (op a b) | _ -> None

  and guard row case { when_; _ } =
    match case with
    | None -> eval_condition row when_
    | Some scrutinee -> strict_binop ( = ) row scrutinee when_

  and kleene_cmp op a b =
    let strict f = match a, b with Some a, Some b -> Some (f a b) | None, _ | _, None -> None in
    match op with
    | Comp_equal -> strict Int.equal
    | Comp_num_eq -> strict (fun a b -> not (Int.equal a b))
    | Comp_num_cmp -> strict (fun a b -> Int.compare a b < 0)
    | Comp_text_cmp -> strict (fun a b -> Int.compare a b > 0)
    | Not_distinct_op -> Some (Stdlib.Option.equal Int.equal a b)
    | Is_null | Is_not_null -> failwith "oracle: unary comparison used as a binary one"

  and eval_condition row e =
    match e with
    | Fun { kind = Comparison ((Comp_equal | Comp_num_eq | Comp_num_cmp | Comp_text_cmp
                               | Not_distinct_op) as op); parameters = [ a; b ]; _ } ->
      kleene_cmp op (eval_scalar row a) (eval_scalar row b)
    | Fun { kind = Like; parameters = [ a; b ]; _ } -> strict_binop ( = ) row a b
    | Fun { kind = Like_escape; parameters = [ e; esc ]; _ } ->
      Option.map_default (fun _ -> eval_condition row e) None (eval_scalar row esc)
    | Fun { kind = Comparison Is_null; parameters = [ a ]; _ } -> Some (eval_scalar row a = None)
    | Fun { kind = Comparison Is_not_null; parameters = [ a ]; _ } -> Some (eval_scalar row a <> None)
    | Fun { kind = Logical And; parameters = [ a; b ]; _ } -> kleene_and (eval_condition row a) (eval_condition row b)
    | Fun { kind = Logical Or; parameters = [ a; b ]; _ } -> kleene_or (eval_condition row a) (eval_condition row b)
    | Fun { kind = Logical Xor; parameters = [ a; b ]; _ } ->
      (match eval_condition row a, eval_condition row b with Some a, Some b -> Some (a <> b) | _ -> None)
    | Fun { kind = Negation; parameters = [ a ]; _ } -> Option.map not (eval_condition row a)
    | Fun { kind = Membership; parameters = [ x; SelectExpr _ ]; _ } ->
      let x = eval_scalar row x in
      List.fold_left (fun acc v -> kleene_or acc (kleene_cmp Comp_equal x v)) (Some false) row.sub
    | Fun { kind = Membership; parameters = x :: candidates; _ } ->
      let x = eval_scalar row x in
      List.fold_left (fun acc c -> kleene_or acc (kleene_cmp Comp_equal x (eval_scalar row c)))
        (Some false) candidates
    | Fun { kind = Range; parameters = [ x; lo; hi ]; _ } ->
      kleene_and (strict_binop ( >= ) row x lo) (strict_binop ( <= ) row x hi)
    | InChoice (_, kind, Fun { kind = Membership; parameters = x :: _; _ }) ->
      let member = in_side_holds row [ eval_scalar row x ] in
      begin match kind with `In -> member | `NotIn -> Option.map not member end
    | InTupleList { value = { exprs; kind_in_tuple_list; _ }; _ } ->
      let member = in_side_holds row (List.map (eval_scalar row) exprs) in
      begin match kind_in_tuple_list with `In -> member | `NotIn -> Option.map not member end
    | Fun { kind = Quantified_comparison { op; quantifier }; parameters = x :: _; _ } ->
      let x = eval_scalar row x in
      let fold combine unit = List.fold_left (fun acc v -> combine acc (kleene_cmp op x v)) unit row.sub in
      begin match quantifier with
      | `All -> fold kleene_and (Some true)
      | `Any -> fold kleene_or (Some false)
      end
    | Case { value = { case; branches; else_ }; _ } ->
      let rec taken = function
        | [] -> Option.map_default (eval_condition row) None else_
        | b :: rest -> if guard row case b = Some true then eval_condition row b.then_ else taken rest
      in
      taken branches
    | Fun _ | Value _ | Param _ | Inparam _ | Choices _ | InChoice _ | SelectExpr _
    | OptionActions _ | Column _ | Of_values _ as e ->
      failwith ("oracle: not a condition: " ^ Format.asprintf "%a" Sql.pp_expr e)

  let rec disambiguate e =
    let cartesian parameters =
      List.fold_right (fun p acc ->
        List.concat_map (fun p -> List.map (List.cons p) acc) (disambiguate p)) parameters [ [] ]
    in
    match e with
    | Choices (_, alternatives) ->
      List.concat_map (fun c -> Option.map_default disambiguate [] c.Sql.body) alternatives
    | Fun ({ kind = Like_escape; parameters = [ Fun ({ kind = Like; parameters = [ a; b ]; _ } as inner); esc ]; _ } as f) ->
      List.concat_map (fun a ->
        List.concat_map (fun b ->
          List.concat_map (fun esc ->
            let node = Fun { f with parameters = [ Fun { inner with parameters = [ a; b ] }; esc ] } in
            [ node; neg node ]) (disambiguate esc)) (disambiguate b)) (disambiguate a)
    | Fun ({ kind = Membership | Range | Like | Like_escape; _ } as f) ->
      List.concat_map (fun parameters ->
        let node = Fun { f with parameters } in [ node; neg node ]) (cartesian f.parameters)
    | Fun ({ parameters; _ } as f) ->
      List.map (fun parameters -> Fun { f with parameters }) (cartesian parameters)
    | InChoice (id, kind, Fun ({ kind = Membership; parameters = x :: rest; _ } as f)) ->
      List.map (fun x -> InChoice (id, kind, Fun { f with parameters = x :: rest })) (disambiguate x)
    | InTupleList ({ value = ({ exprs; _ } as tuples); _ } as l) ->
      List.map (fun exprs -> InTupleList { l with value = { tuples with exprs } }) (cartesian exprs)
    | Case ({ value = { case; branches; else_ }; _ } as located) ->
      let opt = function None -> [ None ] | Some e -> List.map (fun e -> Some e) (disambiguate e) in
      let branches =
        List.fold_right (fun { when_; then_ } acc ->
          List.concat_map (fun when_ ->
            List.concat_map (fun then_ ->
              List.map (List.cons { when_; then_ }) acc) (disambiguate then_)) (disambiguate when_))
          branches [ [] ]
      in
      let elses = opt else_ in
      List.concat_map (fun case ->
        List.concat_map (fun branches ->
          List.map (fun else_ ->
            Case { located with value = { case; branches; else_ } })
            elses)
          branches)
        (opt case)
    | e -> [ e ]

  let rows_for arity =
    let rec tuples values n =
      if n = 0 then [ [] ]
      else List.concat_map (fun v -> List.map (List.cons v) (tuples values (n - 1))) values
    in
    let cols = List.map Array.of_list (tuples [ None; Some 0; Some 1; Some 2 ] n_columns) in
    let subs = [ []; [ Some 0 ]; [ Some 1 ]; [ None ]; [ Some 0; None ]; [ Some 0; Some 1 ] ] in
    List.concat_map (fun cols ->
      List.concat_map (fun sub ->
        List.map (fun in_side -> { cols; sub; in_side }) (in_sides arity)) subs) cols

  let show = Format.asprintf "%a" Sql.pp_expr

  let shrink e =
    let opt = Option.map_default (fun e -> [ e ]) [] in
    List.to_seq @@
    match e with
    | Fun { kind = Logical _ | Negation; parameters; _ } -> parameters
    | Case { value = { case = None; branches; else_ }; _ } ->
      List.concat_map (fun b -> [ b.when_; b.then_ ]) branches @ opt else_
    | Case { value = { case = Some _; branches; else_ }; _ } ->
      List.map (fun b -> b.then_) branches @ opt else_
    | Choices (_, alternatives) -> List.filter_map (fun c -> c.Sql.body) alternatives
    | Fun _ | Value _ | Param _ | Inparam _ | InChoice _ | SelectExpr _ | Column _
    | InTupleList _ | OptionActions _ | Of_values _ -> []

  let any_condition = QCheck2.Gen.(set_shrink shrink (sized_size (int_range 0 3) gen_cond))

  let marked_columns promised =
    Narrowing.Qualified_attr.Set.elements promised
    |> List.map (fun (k : Narrowing.Qualified_attr.t) ->
      let hit i =
        let (tn, name) = columns.(i) in
        String.equal name k.name && (match k.sources with [ s ] -> Sql.equal_table_name tn s | _ -> false)
      in
      match List.find_opt hit all_columns with
      | Some i -> i
      | None ->
        QCheck2.Test.fail_reportf "narrowing promised unknown column [%s].%s"
          (String.concat ";" (List.map Sql.show_table_name k.sources)) k.name)

  let column_set l = let a = Array.make n_columns false in List.iter (fun i -> a.(i) <- true) l; a

  let marks_only_non_null e =
    let promised = marked_columns (narrowed e) in
    let promised_null row = List.find_opt (fun i -> row.cols.(i) = None) promised in
    let broken =
      if promised = [] then None
      else
        let rows = rows_for (max_in_arity e) in
        List.find_map (fun instance ->
          List.find_map (fun row ->
            match promised_null row with
            | Some i when eval_condition row instance = Some true -> Some (instance, row, i)
            | Some _ | None -> None)
            rows)
          (disambiguate e)
    in
    match broken with
    | None -> true
    | Some (instance, row, i) ->
      let show_in_side = function
        | Empty_list -> "empty"
        | One_tuple pattern ->
          String.concat ", " (List.map (function Equal -> "equal" | Distinct -> "distinct" | Null -> "NULL") pattern)
      in
      QCheck2.Test.fail_reportf
        "@[<v>promised %s is NULL in a kept row@,instance: %s@,row: %s@,subquery: %s@,list parameter: %s@]"
        (show_column i) (show instance)
        (String.concat ", " (List.mapi (fun i v ->
          sprintf "%s=%s" (show_column i) (Option.map_default string_of_int "NULL" v)) (Array.to_list row.cols)))
        (String.concat ", " (List.map (Option.map_default string_of_int "NULL") row.sub))
        (show_in_side row.in_side)

  let rec mentions acc = function
    | Column c -> Option.map_default (fun i -> i :: acc) acc (column_of_ref c.collated)
    | Fun { parameters; _ } -> List.fold_left mentions acc parameters
    | InChoice (_, _, e) -> mentions acc e
    | InTupleList { value = { exprs; _ }; _ } -> List.fold_left mentions acc exprs
    | Case _ | Value _ | Param _ | Inparam _ | Choices _ | SelectExpr _
    | OptionActions _ | Of_values _ -> acc

  let rec gen_strict_scalar depth =
    let open QCheck2.Gen in
    if depth <= 0 then gen_column
    else oneof_weighted [
      3, gen_column;
      2, map2 (fun a b -> call (Arith (Source_type.depends Any)) [ a; b ])
           (gen_strict_scalar (depth - 1)) (gen_strict_scalar (depth - 1));
    ]

  let any_strict_conjunction =
    let open QCheck2.Gen in
    let scalar = gen_strict_scalar 2 in
    let atom = oneof_weighted [
      3, map3 (fun op a b -> call (Comparison op) [ a; b ])
           (any_of [ Comp_equal; Comp_num_eq; Comp_num_cmp; Comp_text_cmp ]) scalar scalar;
      2, map is_not_null scalar;
      1, map2 like scalar scalar;
      1, map3 like_escape scalar scalar scalar;
      2, map (in_param `In) scalar;
      2, map (in_tuple_list `In) (list_size (int_range 1 2) scalar);
    ] in
    set_shrink shrink
      (sized_size (int_range 0 3)
         (fix (fun self depth ->
           if depth <= 0 then atom
           else oneof_weighted [ 2, atom; 3, map2 conj (self (depth - 1)) (self (depth - 1)) ])))

  let marks_every_non_null e =
    let expected = column_set (mentions [] e) in
    let got = column_set (marked_columns (narrowed e)) in
    if expected = got then true
    else
      QCheck2.Test.fail_reportf
        "@[<v>a conjunction of strict atoms must narrow every column it mentions@,expr: %s@,expected: %s@,got: %s@]"
        (show e) (show_column_set expected) (show_column_set got)

end

module Template_model = struct
  open Sqlgg_ir

  type cond =
    | Param_last of string
    | Param_first of string
    | In_list of string
    | In_tuple
    | Both of cond * cond
    | Optional of { padded : bool; body : cond }
    | Choice of cond option list

  let product prefixes suffixes =
    List.concat_map (fun prefix -> List.map (fun suffix -> prefix ^ suffix) suffixes) prefixes

  let rec render path = function
    | Param_last column ->
      let text = sprintf "%s = @p%s" column path in
      text, [ text ]
    | Param_first column ->
      let text = sprintf "@p%s = %s" path column in
      text, [ text ]
    | In_list column ->
      let text = sprintf "%s IN @p%s" column path in
      text, [ text ]
    | In_tuple ->
      let text = sprintf "(a, b) IN @p%s" path in
      text, [ text ]
    | Both (left, right) ->
      let left, lefts = render (path ^ "l") left in
      let right, rights = render (path ^ "r") right in
      left ^ " AND " ^ right, product lefts (List.map (( ^ ) " AND ") rights)
    | Optional { padded; body } ->
      let pad = if padded then " " else "" in
      let body, bodies = render (path ^ "o") body in
      sprintf "{%s%s%s}?" pad body pad,
      "<None> TRUE " :: List.map (fun body -> sprintf "<Some> ( %s%s%s ) " pad body pad) bodies
    | Choice arms ->
      let arms =
        List.mapi
          (fun index body ->
            let name = String.make 1 (Char.chr (Char.code 'A' + index)) in
            match body with
            | None -> name, [ sprintf "<%s>" name ]
            | Some body ->
              let body, bodies = render (path ^ string_of_int index) body in
              sprintf "%s {%s}" name body, List.map (sprintf "<%s> (%s) " name) bodies)
          arms
      in
      sprintf "@c%s { %s }" path (String.concat " | " (List.map fst arms)), List.concat_map snd arms

  let show cond = fst (render "" cond)

  let any_cond =
    let open QCheck2.Gen in
    let column = map (fun a -> if a then "a" else "b") bool in
    let leaf =
      oneof [
        map (fun column -> Param_last column) column;
        map (fun column -> Param_first column) column;
        map (fun column -> In_list column) column;
        return In_tuple;
      ]
    in
    sized_size (int_range 0 3)
      (fix (fun self depth ->
        if depth <= 0 then leaf
        else oneof [
          leaf;
          map2 (fun left right -> Both (left, right)) (self (depth - 1)) (self (depth - 1));
          map2 (fun padded body -> Optional { padded; body }) bool
            (oneof [
              leaf;
              map2 (fun rest own -> Both (rest, own)) (self (depth - 1)) leaf;
              map2 (fun own rest -> Both (own, rest)) leaf (self (depth - 1));
            ]);
          map2 (fun body arms -> Choice (Some body :: arms)) (self (depth - 1))
            (list_size (int_range 0 2) (option (self (depth - 1))));
        ]))

  let name (id : Sql.param_id) = Option.default "" id.value

  let rec alternatives fragments =
    List.fold_left (fun prefixes fragment -> product prefixes (fragment_alternatives fragment)) [ "" ] fragments

  and fragment_alternatives = function
    | `Text text -> [ text ]
    | `Choice (_, arms) ->
      List.concat_map
        (fun (arm : _ Sql_template.arm) ->
          List.map (( ^ ) (sprintf "<%s>" (name arm.ctor))) (alternatives arm.sql))
        arms
    | `Optional (_, ({ some; none; _ } : _ Sql_template.optional)) ->
      ("<None>" ^ none) :: List.map (( ^ ) "<Some>") (alternatives some)
    | `DynamicIn (_, _, fragments) -> alternatives fragments
    | `SubstIn ((param : _ Sql.param), _) -> [ "@" ^ name param.id ]
    | `SubstTuple (id, _) -> [ "@" ^ name id ]
    | `DynamicSelect _ | `Cond _ -> QCheck2.Test.fail_report "the model does not generate dynamic selects"
    | `Relation _ -> QCheck2.Test.fail_report "the model does not generate source parameters"

  let context = Test_helpers.context "CREATE TABLE t (id INT NOT NULL, a INT NOT NULL, b INT NOT NULL)"

  let select = "SELECT id FROM t WHERE "

  let resolves_to_source cond =
    let source, expected = render "" cond in
    match Test_helpers.analyze ~context (select ^ source) with
    | Error (first, rest) ->
      QCheck2.Test.fail_reportf "analysis failed: %s" (Test_helpers.messages (first :: rest))
    | Ok (_, { typed = { sql; vars; _ }; _ }) ->
      let expected = Stdlib.List.sort String.compare (List.map (( ^ ) select) expected) in
      let got =
        Stdlib.List.sort String.compare
          (alternatives
             (Sql_template.fill
                ~spell:(fun _ (bind : Sql_template.bind) -> bind.original)
                (Sql_template.of_sql sql vars)))
      in
      if Stdlib.List.equal String.equal expected got then true
      else
        QCheck2.Test.fail_reportf "@[<v>expected:@,%s@,got:@,%s@]"
          (String.concat "\n" expected) (String.concat "\n" got)
end

let test_template_laws = [
  qcheck (QCheck2.Test.make ~count:1000 ~print:Template_model.show
    ~name:"every way to resolve a template yields the source with each fragment replaced by the chosen arm"
    Template_model.any_cond Template_model.resolves_to_source);
]

let test_narrowing_laws = [
  qcheck (QCheck2.Test.make ~count:2000 ~print:Narrowing_model.show
    ~name:"soundness: where Kleene reads the condition TRUE, every column narrowing marked is non-NULL"
    Narrowing_model.any_condition Narrowing_model.marks_only_non_null);
  qcheck (QCheck2.Test.make ~count:1000 ~print:Narrowing_model.show
    ~name:"completeness: on ANDed strict atoms, narrowing marks every column Kleene forces non-NULL"
    Narrowing_model.any_strict_conjunction Narrowing_model.marks_every_non_null);
]

module Source_parameter_oracle = struct
  type column = { cname : string; kind : string; nullable : bool }
  type completeness = Exact | Conservative
  type case = { tables : (string * column list) list; query : string; source_parameters : string list; completeness : completeness }

  let ddl (name, cols) =
    sprintf "CREATE TABLE %s (%s)" name (String.concat ", " (List.map (fun c ->
      sprintf "%s %s%s" c.cname c.kind (if c.nullable then "" else " NOT NULL")) cols))

  let show { tables; query; _ } = String.concat "\n" (List.map ddl tables @ [ query ])

  let gen =
    let open QCheck2.Gen in
    let queries = [
      "SELECT COUNT(1) AS n FROM @l AS l JOIN @r AS r ON l.id = r.id", ["l"; "r"], Exact;
      "SELECT l.a FROM @l AS l JOIN @r AS r ON l.a = r.b", ["l"; "r"], Exact;
      "SELECT l.id, r.a FROM @l AS l, @r AS r WHERE l.a = r.a AND r.id = @p", ["l"; "r"], Exact;
      "SELECT s.a FROM @s AS s WHERE s.id = @p", ["s"], Exact;
      "SELECT c.id FROM @s AS c JOIN @s AS p ON c.a = p.id", ["s"], Exact;
      "SELECT COUNT(1) AS n FROM @l AS l JOIN @r AS r ON l.id = r.id WHERE l.a = 1.5", ["l"; "r"], Exact;
      "SELECT l.a + r.b AS x FROM @l AS l, @r AS r", ["l"; "r"], Conservative;
      "SELECT COALESCE(l.a, r.a) AS x FROM @l AS l, @r AS r WHERE l.id = r.id", ["l"; "r"], Conservative;
      "SELECT COUNT(1) AS n WHERE (SELECT l.id FROM @l AS l) = (SELECT r.id FROM @r AS r)", ["l"; "r"], Exact;
      "SELECT COUNT(1) AS n FROM @l AS l WHERE l.id IN (SELECT r.a FROM @r AS r)", ["l"; "r"], Exact;
      "SELECT COUNT(1) AS n FROM (SELECT l.id FROM @l AS l) t JOIN (SELECT r.a FROM @r AS r) u ON t.id = u.a", ["l"; "r"], Exact;
      "WITH c AS (SELECT l.id FROM @l AS l), d AS (SELECT r.a FROM @r AS r) SELECT COUNT(1) AS n FROM c JOIN d ON c.id = d.a",
      ["l"; "r"], Exact;
      "SELECT t.id FROM (SELECT l.id FROM @l AS l) t JOIN @r AS r ON r.a = t.id WHERE r.id = @p", ["l"; "r"], Exact;
      "SELECT COUNT(1) AS n FROM @l AS l WHERE EXISTS (SELECT 1 FROM @r AS r WHERE r.a = l.id)", ["l"; "r"], Exact;
    ] in
    let column cname = map2 (fun kind nullable -> { cname; kind; nullable }) (oneof_list ["INT"; "TEXT"]) bool in
    let table i =
      map (fun cols -> sprintf "t%d" i, List.filter_map identity cols)
        (flatten_list (List.map (fun c -> map2 (fun keep col -> if keep then Some col else None) bool (column c)) ["id"; "a"; "b"]))
    in
    int_range 1 3 >>= fun n ->
    flatten_list (List.init n table) >>= fun tables ->
    oneof_list queries >|= fun (query, source_parameters, completeness) ->
    { tables = List.filter (fun (_, cols) -> cols <> []) tables; query; source_parameters; completeness }

  let load tables =
    Compile.reset ();
    List.iter (fun table -> ignore (Syntax.parse (ddl table))) tables

  let compiled sql =
    match Syntax.parse sql with
    | r -> Some r
    | exception (Failure _ | Schema.Error _ | Prelude.At (_, (Failure _ | Schema.Error _))) -> None

  let named_params vars =
    List.filter_map (function
      | Single (p, _) -> Option.map (fun n -> n, p.typ) p.id.value
      | SingleIn _ | ChoiceIn _ | Choice _ | DynamicSelect _ | DynamicSelectJoin _ | TupleList _
      | OptionActionChoice _ | SharedVarsGroup _ | SourceParameter _ -> None) (all_vars vars)

  let column_types (r : Syntax.result) = List.map (fun (a : attr) -> a.domain) (schema_of_columns r.typed.schema)

  let check_substitution ~same ~completeness query =
    let with_source_parameters = compiled query in
    let agree a b =
      not (Source_parameter.equal_index (Source_parameter.index a) (Source_parameter.index b))
      ||
      match a, b with
      | Source_parameter.Column_type (_, (a : attr)), Source_parameter.Column_type (_, (b : attr)) -> Type.equal a.domain b.domain
      | Parameter_type (_, (t1, _)), Parameter_type (_, (t2, _)) -> Type.equal t1 t2
      | Coupling_kind (_, k1), Coupling_kind (_, k2) -> Source_parameter.Kind_class.equal k1 k2
      | (Column_type _ | Parameter_type _ | Coupling_kind _), _ -> false
    in
    let rec collect source_parameters evidence = function
      | [] ->
        if List.for_all (fun a -> List.for_all (agree a) evidence) evidence
        then Some evidence else None
      | (source_parameter, tname) :: rest ->
        let instance =
          List.find_map (fun (s : Source_parameter.t) ->
            if String.equal s.name source_parameter then
              List.find_opt (fun (inst : Source_parameter.instance) ->
                match inst.candidate with
                | Table t -> String.equal t.tn tname
                | Query _ -> false) (Source_parameter.instances s)
            else None) source_parameters
        in
        Stdlib.Option.bind instance (fun inst -> collect source_parameters (inst.evidence @ evidence) rest)
    in
    fun combo ->
      let sql = List.fold_left (fun q (source_parameter, table) ->
        String.concat (table ^ " ") (String.nsplit q ("@" ^ source_parameter ^ " "))) query combo in
      let offered = Stdlib.Option.bind with_source_parameters (fun r ->
        Option.map (fun evidence -> r, evidence) (collect r.source_parameters [] combo)) in
      match offered, compiled sql with
      | Some _, None -> QCheck2.Test.fail_reportf "unsound: accepted but does not compile: %s" sql
      | None, None -> true
      | None, Some full ->
        (match completeness full with
         | Exact -> QCheck2.Test.fail_reportf "incomplete: compiles but is rejected: %s" sql
         | Conservative -> true)
      | Some (r, evidence), Some full ->
        let predicted index fallback =
          Option.default fallback (List.find_map (fun item ->
            if not (Source_parameter.equal_index index (Source_parameter.index item)) then None else
            match item with
            | Column_type (_, a) -> Some a.domain
            | Parameter_type (_, (t, _)) -> Some t
            | Coupling_kind _ -> None) evidence)
        in
        let columns = List.mapi (fun i -> predicted (Column i)) (column_types r) in
        let actual = column_types full in
        if not (List.equal same columns actual) then begin
          let show ts = String.concat ", " (List.map Type.show ts) in
          QCheck2.Test.fail_reportf "%s: predicted result types %s, actual %s" sql (show columns) (show actual)
        end;
        let params = List.map (fun (n, t) -> n, predicted (Parameter n) t) (named_params r.typed.vars) in
        let actual = named_params full.typed.vars in
        let agrees (n, t) = List.for_all (fun (n', t') -> not (String.equal n n') || same t t') actual in
        if not (List.equal String.equal (List.map fst params) (List.map fst actual) && List.for_all agrees params) then begin
          let show ps = String.concat ", " (List.map (fun (n, t) -> "@" ^ n ^ ": " ^ Type.show t) ps) in
          QCheck2.Test.fail_reportf "%s: predicted parameters %s, actual %s" sql (show params) (show actual)
        end;
        true

  let check case =
    load case.tables;
    let combos =
      List.fold_left (fun acc source_parameter ->
        List.concat_map (fun combo -> List.map (fun (t, _) -> combo @ [ source_parameter, t ]) case.tables) acc)
        [ [] ] case.source_parameters
    in
    List.for_all (check_substitution ~same:Type.equal ~completeness:(fun _ -> case.completeness) case.query) combos
end

module Source_parameter_order = struct
  open Source_parameter_oracle

  type use = Compared | Made
  type case = { column : column; use : use; query : string }

  let kinds = [ "INT"; "BIGINT UNSIGNED"; "FLOAT"; "DECIMAL(10,2)"; "TEXT"; "BLOB"; "DATETIME"; "BOOLEAN"; "JSON"; "ENUM('a','b')" ]

  let known =
    List.concat (List.mapi (fun i kind ->
      [ { cname = sprintf "k%d" i; kind; nullable = false }; { cname = sprintf "n%d" i; kind; nullable = true } ]) kinds)

  let show { column; query; use = _ } = ddl ("t", [ column ]) ^ "\n" ^ query

  let gen =
    let open QCheck2.Gen in
    let known_met =
      oneof [
        oneof_list [ "1"; "1.5"; "'a'"; "'2020-01-01'"; "TRUE"; "NULL" ];
        map (fun (c : column) -> "k." ^ c.cname) (oneof_list known);
      ]
    in
    let met = oneof [ known_met; return "@p" ] in
    let met2 = oneof [ pair known_met known_met; return ("@p", "@q") ] in
    let compared = sprintf "SELECT COUNT(1) AS n FROM k, @s AS s WHERE %s" in
    let made = sprintf "SELECT %s AS x FROM k, @s AS s" in
    let use =
      oneof [
        map2 (fun op m -> Compared, compared (sprintf "s.c %s %s" op m)) (oneof_list [ "="; "<>"; "<"; ">=" ]) met;
        map (fun m -> Compared, compared (sprintf "%s = s.c" m)) met;
        map (fun (a, b) -> Compared, compared (sprintf "s.c IN (%s, %s)" a b)) met2;
        map (fun (a, b) -> Compared, compared (sprintf "s.c BETWEEN %s AND %s" a b)) met2;
        map (fun m -> Compared, compared (sprintf "s.c IS NOT NULL AND s.c = %s" m)) met;
        map (fun m -> Made, made (sprintf "s.c + %s" m)) met;
        map (fun m -> Made, made (sprintf "COALESCE(s.c, %s)" m)) met;
        map (fun m -> Made, made (sprintf "IFNULL(%s, s.c)" m)) met;
        map (fun m -> Made, made (sprintf "CASE WHEN k.k0 > 0 THEN s.c ELSE %s END" m)) met;
        map (fun m -> Made, made (sprintf "CASE WHEN k.k0 > 0 THEN %s ELSE s.c END" m)) met;
        map (fun m -> Made, sprintf "SELECT s.c AS x FROM @s AS s UNION SELECT %s FROM k" m) met;
      ]
    in
    map3 (fun kind nullable (use, query) -> { column = { cname = "c"; kind; nullable }; use; query })
      (oneof_list kinds) bool use

  let check { column; use; query } =
    load [ "t", [ column ]; "k", known ];
    let same_kind a b =
      match Source_parameter.Kind_class.of_type a, Source_parameter.Kind_class.of_type b with
      | Some a, Some b -> Source_parameter.Kind_class.equal a b
      | Some _, None | None, (Some _ | None) -> false
    in
    let completeness full =
      match use with
      | Compared -> Exact
      | Made ->
        let result (r : Syntax.result) =
          match r.typed.schema with
          | [ Attr a ] -> a.value.domain
          | [] | [ Dynamic _ ] | _ :: _ :: _ -> QCheck2.Test.fail_report "one result column expected"
        in
        if same_kind (result full) (result (Syntax.parse "SELECT s.c FROM t AS s")) then Exact else Conservative
    in
    let same (a : Type.t) (b : Type.t) =
      Type.equal a b || same_kind a b && (Type.equal_nullability a.nullability b.nullability || Type.equal_kind b.t Json)
    in
    check_substitution ~same ~completeness query [ "s", "t" ]
end

let test_source_parameter_oracle = [
  qcheck (QCheck2.Test.make ~count:300 ~print:Source_parameter_oracle.show
    ~name:"source parameters agree with substituting every combination of tables"
    Source_parameter_oracle.gen Source_parameter_oracle.check);
  qcheck (QCheck2.Test.make ~count:5000 ~print:Source_parameter_order.show
    ~name:"a column of a source parameter is compared and makes values as that column of a table does"
    Source_parameter_order.gen Source_parameter_order.check);
]

let () =
(* [f] sees the tables of [ddl] alone, under [dialect]; the registries and the dialect are put back after it *)
let with_schema dialect ddl f =
  let selected = !Dialect.selected in
  Fun.protect ~finally:(fun () -> Dialect.set_selected selected) (fun () ->
    Analysis.with_context (fun () ->
      Dialect.set_selected dialect;
      List.iter (fun ddl -> ignore (Syntax.parse ddl)) ddl;
      f ()))
in
let test_join_cardinality_laws =
  let module Model = struct
    type join = Inner | Left
    type key = Primary | Unique
    type stage = { join : join; key : key; suffix : int list }
    type case = { lookup : int; prefix : stage list; last : stage; omitted : int }
    type proof = Complete | Drop_component of int | Drop_constraint

    let gen =
      let open QCheck2.Gen in
      let stage =
        map3 (fun join key suffix -> { join; key; suffix })
          (oneof_list [Inner; Left]) (oneof_list [Primary; Unique]) (list_size (int_range 0 3) (int_range 0 7))
      in
      triple (int_range 0 7) (list_size (int_range 0 3) stage) stage >>= fun (lookup, prefix, last) ->
      int_range 0 (List.length last.suffix) >|= fun omitted ->
      { lookup; prefix; last; omitted }

    (* the proof applies to the last stage; each stage joins [k0] to the previous [v] and the rest of
       its key to literals *)
    let sql { lookup; prefix; last; _ } proof =
      let stages = List.map (fun stage -> stage, Complete) prefix @ [last, proof] in
      let columns stage = List.init (1 + List.length stage.suffix) (sprintf "k%d") in
      let ddl = "CREATE TABLE root (v INT NOT NULL PRIMARY KEY)" :: List.mapi (fun i (stage, proof) ->
        let fields = List.map (fun name -> name ^ " INT NOT NULL") (columns stage @ ["v"]) in
        let key = String.concat ", " (columns stage) in
        let fields =
          match proof, stage.key with
          | Drop_constraint, (Primary | Unique) -> fields
          | (Complete | Drop_component _), Primary -> fields @ [sprintf "PRIMARY KEY (%s)" key]
          | (Complete | Drop_component _), Unique -> fields @ [sprintf "UNIQUE (%s)" key]
        in
        sprintf "CREATE TABLE stage%d (%s)" i (String.concat ", " fields)) stages
      in
      let joins = List.mapi (fun i (stage, proof) ->
        let equalities = List.mapi (fun n (name, value) ->
          match proof with
          | Drop_component omitted when omitted = n -> "TRUE"
          | Complete | Drop_constraint | Drop_component _ -> sprintf "a%d.%s = %s" (i + 1) name value)
          (List.combine (columns stage) (sprintf "a%d.v" i :: List.map string_of_int stage.suffix))
        in
        let join = match stage.join with Inner -> "JOIN" | Left -> "LEFT JOIN" in
        sprintf "%s stage%d AS a%d ON %s" join i (i + 1) (String.concat " AND " equalities)) stages
      in
      ddl, sprintf "SELECT a%d.v FROM root AS a0 %s WHERE a0.v = %d" (List.length stages) (String.concat " " joins) lookup
  end in
  let check case proof expected =
    let ddl, sql = Model.sql case proof in
    let kind = with_schema Dialect.MySQL ddl (fun () -> (Syntax.parse sql).typed.kind) in
    if kind <> Stmt.Select expected then
      QCheck2.Test.fail_reportf "Expected %s, got %s:\n%s;"
        (Stmt.show_kind (Select expected)) (Stmt.show_kind kind) (String.concat ";\n" (ddl @ [sql]));
    true
  in
  [
    qcheck (QCheck2.Test.make ~count:500 ~name:"a key lookup and a chain of full key joins bound the result to one row"
      Model.gen (fun case -> check case Complete `Zero_one));
    qcheck (QCheck2.Test.make ~count:500 ~name:"dropping any key equality of the last join loses the bound"
      Model.gen (fun case -> check case (Drop_component case.omitted) `Nat));
    qcheck (QCheck2.Test.make ~count:500 ~name:"dropping the key constraint of the last table loses the bound"
      Model.gen (fun case -> check case Drop_constraint `Nat));
  ]
in
let test_key_equality_oracle =
  let module Model = struct
    type key =
      | Integer | Unsigned | Collated_integer | Text | Collated_text | Binary | Uuid | Boolean
      | Date | Time | Datetime | Timestamp | Decimal | Float | Json | Enum
    type param = Int_param | Text_param | Blob_param | Bool_param | Datetime_param | Double_param
    type value =
      | Int_literal | String_literal | Hex_literal | Bool_literal | Datetime_literal | Current_timestamp
      | Float_literal | Null_literal | Untyped_param | Typed_param of param | Expression
      | Column of key
    type side = Key_left | Key_right

    let keys : Dialect.t -> key list = function
      | MySQL | TiDB ->
        [Integer; Unsigned; Text; Collated_text; Binary; Uuid; Boolean; Date; Time; Datetime; Timestamp;
         Decimal; Float; Json; Enum]
      | PostgreSQL -> [Integer; Text; Collated_text; Binary; Uuid; Boolean; Date; Time; Timestamp; Decimal; Float; Json]
      | SQLite ->
        [Integer; Collated_integer; Text; Collated_text; Binary; Boolean; Date; Time; Datetime; Timestamp;
         Decimal; Float]

    let ddl (dialect : Dialect.t) = function
      | Integer -> "BIGINT"
      | Unsigned -> "INT UNSIGNED"
      | Collated_integer -> "INTEGER COLLATE NOCASE"
      | Text -> (match dialect with MySQL | TiDB -> "VARCHAR(10)" | PostgreSQL | SQLite -> "TEXT")
      | Collated_text ->
        (match dialect with
         | MySQL | TiDB -> "VARCHAR(10) COLLATE utf8mb4_bin"
         | PostgreSQL -> "TEXT COLLATE \"C\""
         | SQLite -> "TEXT COLLATE NOCASE")
      | Binary -> (match dialect with MySQL | TiDB -> "VARBINARY(16)" | PostgreSQL -> "bytea" | SQLite -> "BLOB")
      | Uuid -> "UUID"
      | Boolean -> "BOOLEAN"
      | Date -> "DATE"
      | Time -> "TIME"
      | Datetime -> "DATETIME"
      | Timestamp -> "TIMESTAMP"
      | Decimal -> "DECIMAL(30,25)"
      | Float -> (match dialect with MySQL | TiDB -> "DOUBLE" | PostgreSQL -> "int8" | SQLite -> "REAL")
      | Json -> "JSON"
      | Enum -> "ENUM('a', 'b')"

    let sql = function
      | Int_literal -> "1"
      | String_literal -> "'a'"
      | Hex_literal -> "x'01'"
      | Bool_literal -> "TRUE"
      | Datetime_literal -> "TIMESTAMP '2024-11-03 01:30:00'"
      | Current_timestamp -> "CURRENT_TIMESTAMP"
      | Float_literal -> "1.5"
      | Null_literal -> "NULL"
      | Untyped_param -> "@v"
      | Typed_param param ->
        "@v::" ^ (match param with
          | Int_param -> "INT" | Text_param -> "TEXT" | Blob_param -> "BLOB" | Bool_param -> "BOOLEAN"
          | Datetime_param -> "DATETIME" | Double_param -> "DOUBLE")
      | Expression -> "@v + 1"
      | Column _ -> "root.v"

    (* The safety matrix restated: [key = value] fixes one stored key when the database takes the
       value to the key's type, collation and time zone. Beyond the matrix: NULL matches no row, a
       hex literal is a string of bytes, and a PostgreSQL TIMESTAMP keeps only the string literal
       since CURRENT_TIMESTAMP, a timestamptz, parses like a datetime literal. *)
    let expected (dialect : Dialect.t) key value =
      let local_datetime =
        match key, dialect with
        | (Date | Datetime), (MySQL | TiDB) | Date, PostgreSQL | (Date | Time | Datetime | Timestamp), SQLite -> true
        | _ -> false
      in
      let at_most_one =
        match key, value with
        | _, Null_literal -> true
        | _, Expression -> false
        | (Integer | Unsigned), Column (Integer | Unsigned)
        | Binary, Column Binary
        | Uuid, Column Uuid -> true
        | Text, Column Text -> (match dialect with PostgreSQL | SQLite -> true | MySQL | TiDB -> false)
        | _, Column _ -> false
        | (Integer | Unsigned | Collated_integer), (Int_literal | Untyped_param | Typed_param Int_param)
        | (Text | Collated_text), (String_literal | Untyped_param | Typed_param Text_param)
        | Binary, (String_literal | Hex_literal | Untyped_param | Typed_param Blob_param)
        | Uuid, (String_literal | Untyped_param)
        | Boolean, (Bool_literal | Untyped_param | Typed_param Bool_param) -> true
        | _, (String_literal | Datetime_literal | Current_timestamp | Untyped_param | Typed_param Datetime_param)
          when local_datetime -> true
        | Timestamp, String_literal -> dialect = PostgreSQL
        | _ -> false
      in
      if at_most_one then `Zero_one else `Nat

    let every_case =
      List.concat_map (fun dialect ->
        let values =
          [Int_literal; String_literal; Hex_literal; Bool_literal; Datetime_literal; Current_timestamp;
           Float_literal; Null_literal; Untyped_param; Expression]
          @ List.map (fun param -> Typed_param param) [Int_param; Text_param; Blob_param; Bool_param; Datetime_param; Double_param]
          @ List.map (fun key -> Column key) (keys dialect)
        in
        List.concat_map (fun key ->
          List.concat_map (fun value -> List.map (fun side -> dialect, key, value, side) [Key_left; Key_right]) values)
          (keys dialect))
        Dialect.[MySQL; TiDB; PostgreSQL; SQLite]

    let print (dialect, key, value, side) =
      let value = match value with Column v -> sprintf "root.v %s" (ddl dialect v) | v -> sql v in
      sprintf "%s: k %s, %s = %s" (Dialect.show dialect) (ddl dialect key)
        (match side with Key_left -> "k" | Key_right -> "value") value

    let verdict ((dialect, key, value, side) as case) =
      let column = match value with Column v -> ddl dialect v | _ -> "INT" in
      with_schema dialect [
        sprintf "CREATE TABLE root (id INT NOT NULL PRIMARY KEY, v %s NOT NULL)" column;
        sprintf "CREATE TABLE kt (k %s NOT NULL PRIMARY KEY)" (ddl dialect key);
      ] (fun () ->
        let equality =
          match side with
          | Key_left -> sprintf "kt.k = %s" (sql value)
          | Key_right -> sprintf "%s = kt.k" (sql value)
        in
        let single = sprintf "SELECT kt.k FROM kt WHERE %s" equality in
        let joined = sprintf "SELECT root.id FROM root JOIN kt ON %s WHERE root.id = @id" equality in
        let queries = match value with Column _ -> [joined] | _ -> [single; joined] in
        (* sqlgg rejects comparing, say, an integer key to a string literal *)
        match List.map (fun sql -> sql, (Syntax.parse sql).typed.kind) queries with
        | exception Failure _ -> `Ill_typed
        | kinds ->
          let expected = Stmt.Select (expected dialect key value) in
          match List.filter (fun (_, kind) -> kind <> expected) kinds with
          | [] -> `Agrees
          | (sql, kind) :: _ ->
            `Disagrees (sprintf "%s\n%s: expected %s, got %s" (print case) sql
              (Stmt.show_kind expected) (Stmt.show_kind kind)))
  end in
  [
    ("every declared key type and value source agrees with the key equality oracle" >:: fun () ->
      let checked =
        List.fold_left (fun checked case ->
          match Model.verdict case with
          | `Agrees -> checked + 1
          | `Ill_typed -> checked
          | `Disagrees report -> assert_failure report) 0 Model.every_case
      in
      assert_bool (sprintf "only %d well-typed cases" checked) (3 * checked > List.length Model.every_case));
  ]
in

  let suite = "qcheck laws" >::: [
    "test_type_laws" >::: test_type_laws;
    "test_meta_laws" >::: test_meta_laws;
    "test_narrowing_laws" >::: test_narrowing_laws;
    "test_template_laws" >::: test_template_laws;
    "test_source_parameter_oracle" >::: test_source_parameter_oracle;
    "key join cardinality laws" >::: test_join_cardinality_laws;
    "key equality oracle" >::: test_key_equality_oracle;
  ] in
  let results = run_test_tt suite in
  exit @@ if List.exists (function RFailure _ | RError _ -> true | _ -> false) results then 1 else 0
