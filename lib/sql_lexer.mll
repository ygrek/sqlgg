
{
  open Printf
  open Lexing
  open ExtLib
  open Sql_tokens
  module T = Sql.Type

let pos lexbuf = (lexeme_start lexbuf, lexeme_end lexbuf)

exception Error of string * Sql.Pos.t

let error lexbuf msg = raise (Error (msg, pos lexbuf))

let unescape char s =
  let quote = String.make 1 char in
  String.nsplit s (quote ^ quote) |> String.concat quote

let fixed_keywords =
  let all token words = List.map (fun word -> word, token) words in
  let open Sql in
  List.concat [
  [
   "action", ACTION;
   "add",ADD;
   "after",AFTER;
   "all",ALL;
   "alter",ALTER;
   "and",AND;
   "any",ANY;
   "as",AS;
   "asc",ASC;
   "ascii",ASCII;
   "begin", BEGIN;
   "between",BETWEEN;
   "binary",BINARY;
   "by",BY;
   "bytea",BINARY;
   "cache",CACHE;
   "cascade",CASCADE;
   "case", CASE;
   "cast", CAST;
   "change", CHANGE;
   "character",CHARACTER;
   "charset",CHARSET;
   "check",CHECK;
   "collate",COLLATE;
   "column",COLUMN;
   "comment", COMMENT;
   "conflict",CONFLICT;
   "constraint",CONSTRAINT;
   "convert", CONVERT;
   "create",CREATE;
   "cross",CROSS;
   "current", CURRENT;
   "date",DATE;
   "day_hour", DAY_HOUR;
   "day_microsecond", DAY_MICROSECOND;
   "day_minute", DAY_MINUTE;
   "day_second", DAY_SECOND;
   "default",DEFAULT;
   "delayed", DELAYED;
   "delete",DELETE;
   "desc",DESC;
   "distinct",DISTINCT;
   "div", DIV;
   "drop",DROP;
   "duplicate", DUPLICATE;
   "else", ELSE;
   "end", END;
   "enum", ENUM;
   "escape",ESCAPE;
   "except",EXCEPT;
   "exists",EXISTS;
   "extract",EXTRACT;
   "false", FALSE;
   "first",FIRST;
   "first_value",FIRST_VALUE;
   "following", FOLLOWING;
   "for", FOR;
   "foreign",FOREIGN;
   "from",FROM;
   "fulltext",FULLTEXT;
   "function", FUNCTION;
   "global",GLOBAL;
   "group",GROUP;
   "group_concat", GROUP_CONCAT;
   "having",HAVING;
   "json_arrayagg", JSON_ARRAYAGG;
   "hour_microsecond", HOUR_MICROSECOND;
   "hour_minute", HOUR_MINUTE;
   "hour_second", HOUR_SECOND;
   "if",IF;
   "in",IN;
   "index",INDEX;
   "insert",INSERT;
   "intersect",INTERSECT;
   "interval", INTERVAL;
   "into",INTO;
   "is", IS;
   "join",JOIN;
   "straight_join",STRAIGHT_JOIN;
   "key",KEY;
   "lag", LAG;
   "language", LANGUAGE;
   "last_value", LAST_VALUE;
   "lead", LEAD;
   "like", LIKE;
   "limit",LIMIT;
   "local",LOCAL;
   "lock", LOCK;
   "shared", SHARED;
   "exclusive", EXCLUSIVE;
   "none", NONE;
   "minute_microsecond", MINUTE_MICROSECOND;
   "minute_second", MINUTE_SECOND;
   "mod", MOD;
   "mode", MODE;
   "modify", MODIFY;
   "national",NATIONAL;
   "natural",NATURAL;
   "no", NO;
   "nocache",NOCACHE;
   "not",NOT;
   "nothing", NOTHING;
   "nowait", NOWAIT;
   "null",NULL;
   "of", OF;
   "offset",OFFSET;
   "on",ON;
   "do",DO;
   "or",OR;
   "order",ORDER;
   "over",OVER;
   "partition",PARTITION;
   "preceding", PRECEDING;
   "precision",PRECISION;
   "primary",PRIMARY;
   "procedure", PROCEDURE;
   "range", RANGE;
   "references",REFERENCES;
   "rename",RENAME;
   "replace",REPLACE;
   "restrict",RESTRICT;
   "returns", RETURNS;
   "row", ROW;
   "rows", ROWS;
   "second_microsecond", SECOND_MICROSECOND;
   "select",SELECT;
   "set",SET;
   "separator", SEPARATOR;
   "share", SHARE;
   "some",SOME;
   "spatial", SPATIAL;
   "statement", STATEMENT;
   "substr", SUBSTRING;
   "substring", SUBSTRING;
   "table",TABLE;
   "temporary",TEMPORARY;
   "then", THEN;
   "time",TIME;
   "timestamp",TIMESTAMP;
   "to",TO;
   "true", TRUE;
   "unbounded", UNBOUNDED;
   "unicode",UNICODE;
   "union",UNION;
   "unique",UNIQUE;
   "signed",SIGNED;
   "unsigned",UNSIGNED;
   "update",UPDATE;
   "using",USING;
   "values",VALUES;
   "varying",VARYING;
   "view",VIEW;
   "when", WHEN;
   "where",WHERE;
   "with", WITH;
   "year_month", YEAR_MONTH;
   "generated", GENERATED;
   "always", ALWAYS;
   "virtual", VIRTUAL;
   "stored", STORED;
   "left", LEFT;
   "right", RIGHT;
   "full", FULL;
   "inner", INNER;
   "outer", OUTER;
   "instant", INSTANT;
   "inplace", INPLACE;
   "algorithm", ALGORITHM;
   "copy", COPY;
   "recursive", RECURSIVE;
   "ttl", TTL;
   "ttl_enable", TTL_ENABLE;
   "ttl_job_interval", TTL_JOB_INTERVAL;
   "remove", REMOVE;
  ];
  List.map (fun unit -> unit, INTERVAL_UNIT unit)
    ["microsecond"; "second"; "minute"; "hour"; "day"; "week"; "month"; "quarter"; "year"];
  all DATETIME_FUNC ["current_date"; "current_timestamp"; "current_time"; "localtime"; "localtimestamp"; "now"; "getdate"];
  all CONFLICT_ALGO ["ignore"; "abort"; "fail"; "rollback"];
  all LIKE_OP ["glob"; "regexp"; "match"];
  all AUTOINCREMENT ["autoincrement"; "auto_increment"];
(* standard built-in types
      CHARACTER, CHARACTER VARYING, CHARACTER LARGE OBJECT,
      BINARY, BINARY VARYING, BINARY LARGE OBJECT,
      NUMERIC, DECIMAL, INTEGER, SMALLINT, BIGINT,
      FLOAT, REAL, DOUBLE PRECISION,
      BOOLEAN,
      DATE, TIME, TIMESTAMP, INTERVAL
    *)
  all (T_INTEGER None) ["integer"; "int"; "serial"; "identity"; "number"];
  all (T_INTEGER (Some Tiny)) ["tinyint"];
  all (T_INTEGER (Some Small)) ["smallint"];
  all (T_INTEGER (Some Medium)) ["mediumint"; "middleint"];
  all (T_INTEGER (Some Big)) ["bigint"];
  all T_DECIMAL ["numeric"; "decimal"; "dec"; "fixed"];
  all T_BOOLEAN ["bool"; "boolean"];
  all T_FLOAT ["float"; "real"; "float4"; "float8"; "int1"; "int2"; "int3"; "int4"; "int8"];
  all T_DOUBLE ["double"];
  all T_BLOB ["blob"];
  all T_TINYBLOB ["tinyblob"];
  all T_MEDIUMBLOB ["mediumblob"];
  all T_LONGBLOB ["longblob"];
  all T_VARBINARY ["varbinary"];
  all T_TEXT ["text"];
  all T_TINYTEXT ["tinytext"];
  all T_MEDIUMTEXT ["mediumtext"];
  all T_LONGTEXT ["longtext"];
  all T_CHAR ["char"];
  all T_VARCHAR ["varchar"];
  all T_VARCHAR2 ["varchar2"];
  all T_JSON ["json"];
  all T_DATETIME ["datetime"];
  all T_UUID ["uuid"];
  ]
  |> List.fold_left (fun keywords (word, token) ->
    Prelude.String_map.update word (function
      | None -> Some token
      | Some _ -> failwith (sprintf "Lexeme %s is already associated with keyword." word)) keywords)
    Prelude.String_map.empty

let is_fixed_keyword =
  let tokens =
    Hashtbl.of_seq (Seq.map (fun (_, token) -> token, ()) (Prelude.String_map.to_seq fixed_keywords))
  in
  Hashtbl.mem tokens

(* ClickHouse identifiers are case-sensitive; the other dialects fold them. *)
let identifier_spelling (dialect : Dialect.t) str =
  match dialect with
  | ClickHouse -> str
  | MySQL | PostgreSQL | SQLite | TiDB -> String.lowercase_ascii str

let clickhouse_type_keyword spelling =
  let scalar kind = Some (CLICKHOUSE_SCALAR (spelling, kind)) in
  let decimal precision = Some (CLICKHOUSE_DECIMAL (spelling, precision)) in
  match String.lowercase_ascii spelling with
  | "int8" | "int16" | "int32" | "int64" -> scalar T.Int
  | "uint8" | "uint16" | "uint32" | "uint64" -> scalar T.UInt64
  | "float32" | "float64" | "bfloat16" -> scalar T.Float
  | "string" -> scalar T.Text
  | "bool" | "boolean" -> scalar T.Bool
  | "json" -> scalar T.Json
  | "date" | "date32" -> scalar T.Datetime
  | "uuid" | "ipv4" | "ipv6" -> scalar T.Blob
  | "array" -> Some (CLICKHOUSE_ARRAY spelling)
  | "map" -> Some (CLICKHOUSE_MAP spelling)
  | "tuple" -> Some (CLICKHOUSE_TUPLE spelling)
  | "nullable" -> Some (CLICKHOUSE_NULLABLE spelling)
  | "lowcardinality" -> Some (CLICKHOUSE_LOWCARDINALITY spelling)
  | "fixedstring" -> Some (CLICKHOUSE_FIXED_STRING spelling)
  | "datetime" -> Some (CLICKHOUSE_DATETIME spelling)
  | "datetime64" -> Some (CLICKHOUSE_DATETIME64 spelling)
  | "decimal" -> decimal None
  | "decimal32" -> decimal (Some 9)
  | "decimal64" -> decimal (Some 18)
  | "decimal128" -> decimal (Some 38)
  | "decimal256" -> decimal (Some 76)
  | "enum" | "enum8" | "enum16" -> Some (CLICKHOUSE_ENUM spelling)
  | "aggregatefunction" -> Some (CLICKHOUSE_AGGREGATE_FUNCTION spelling)
  | "simpleaggregatefunction" -> Some (CLICKHOUSE_SIMPLE_AGGREGATE_FUNCTION spelling)
  | _ -> None

let get_ident (dialect : Dialect.t) str =
  let keyword = String.lowercase_ascii str in
  let native_type =
    match dialect with
    | ClickHouse -> clickhouse_type_keyword str
    | MySQL | PostgreSQL | SQLite | TiDB -> None
  in
  match native_type with
  | Some token -> token
  | None ->
  match dialect, keyword with
  | ClickHouse, "now" -> IDENT str
  | ClickHouse, "prewhere" -> PREWHERE
  | ClickHouse, "final" -> FINAL
  | ClickHouse, "sample" -> SAMPLE
  | ClickHouse, "settings" -> SETTINGS
  | ClickHouse, "format" -> FORMAT
  | ClickHouse, "semi" -> SEMI
  | ClickHouse, "anti" -> ANTI
  | ClickHouse, "asof" -> ASOF
  | ClickHouse, "materialized" -> MATERIALIZED str
  | ClickHouse, "alias" -> ALIAS str
  | ClickHouse, "ephemeral" -> EPHEMERAL str
  | ClickHouse, "codec" -> CODEC str
  | ClickHouse, "cluster" -> CLUSTER str
  | ClickHouse, "populate" -> POPULATE str
  | ClickHouse, "engine" -> ENGINE str
  | ClickHouse, "granularity" -> GRANULARITY str
  | ClickHouse, "projection" -> PROJECTION str
  | ClickHouse, "sync" -> SYNC str
  | ClickHouse, "optimize" -> OPTIMIZE str
  | ClickHouse, "deduplicate" -> DEDUPLICATE str
  | ClickHouse,
    ("int128" | "int256" | "uint128" | "uint256" | "nested" | "variant" | "dynamic" | "object") ->
    CLICKHOUSE_UNSUPPORTED str
  | _, keyword ->
    match Prelude.String_map.find_opt keyword fixed_keywords with
    | Some token -> token
    | None ->
      (* Contextual keywords can also serve as identifiers, so carry their spelling. *)
      let name = identifier_spelling dialect str in
      match keyword with
      | "extension" -> EXTENSION name
      | "schema" -> SCHEMA name
      | "version" -> VERSION name
      | "truncate" -> TRUNCATE name
      | "database" -> DATABASE name
      | "recover" -> RECOVER name
      | "exchange" -> EXCHANGE name
      | "reorganize" -> REORGANIZE name
      | "maxvalue" -> MAXVALUE name
      | "force" -> FORCE name
      | "auto_random_base" -> AUTO_RANDOM_BASE name
      | "auto_id_cache" -> AUTO_ID_CACHE name
      | "shard_row_id_bits" -> SHARD_ROW_ID_BITS name
      | "visible" -> VISIBLE name
      | "invisible" -> INVISIBLE name
      | "less" -> LESS name
      | "than" -> THAN name
      | "type" -> TYPE name
      | "partitioning" -> PARTITIONING name
      | "partitions" -> PARTITIONS name
      | "linear" -> LINEAR name
      | "hash" -> HASH name
      | "list" -> LIST name
      | "columns" -> COLUMNS name
      | "tiflash" -> TIFLASH name
      | "replica" -> REPLICA name
      | "location" -> LOCATION name
      | "labels" -> LABELS name
      | "hypo" -> HYPO name
      | "sequence" -> SEQUENCE name
      | "increment" -> INCREMENT name
      | "start" -> START name
      | "minvalue" -> MINVALUE name
      | "nominvalue" -> NOMINVALUE name
      | "nomaxvalue" -> NOMAXVALUE name
      | "cycle" -> CYCLE name
      | "nocycle" -> NOCYCLE name
      | "restart" -> RESTART name
      | "enforced" -> ENFORCED name
      | _ -> IDENT name

}

let digit = ['0'-'9']
let alpha = ['a'-'z' 'A'-'Z']
let ident = (alpha) (alpha | digit | '_' )*
let wsp = [' ' '\r' '\t']
let blank = [' ' '\n' '\r' '\t']

let cmnt = "--" | "//" | "#"
let line_comment = cmnt [^'\n']* '\n'?
let comment_body = ([^'*'] | '*'+ [^'*' '/'])*
let block_comment = "/*" comment_body '*'+ '/'
let open_comment = "/*" comment_body '*'*

let dq = ([^'"' '\n'] | "\"\"")*
let sq = ([^'\'' '\n'] | "''")*
let bq = ([^'`' '\n'] | "``")*
let sb = [^']' '\n']*
let open_string = '"' dq | "'" sq | '`' bq

let plain = [^ ';' '"' '\'' '`' '[' '$' '-' '/' '#' ' ' '\n' '\r' '\t']

(* extract separate statements *)
rule ruleStatement dialect = parse
  | cmnt wsp* "[sqlgg]" wsp+ (ident+ as n) wsp* "=" wsp* ([^'\n']* as v) '\n' { `Props [(n, String.trim v)] }
  | cmnt wsp* "[sqlgg]" wsp+ (ident+ as n) wsp* '\n' { `Props [(n, "")] }
  | cmnt wsp* "@" (ident+ as name) wsp* "|" ([^'\n']* as props) '\n'?
    { match rulePropList [] (Lexing.from_string props) with
      | Some props -> `Props (("name", name) :: props)
      | None -> `Bad_props }
  | cmnt wsp* "@" (ident+ as name) [^'|' '\n']* '\n' { `Props [("name", name)] }
  | '"' dq '"' | "'" sq "'" | '`' bq '`' { `Literal }
  | '[' {
      match (dialect : Dialect.t) with
      | MySQL | PostgreSQL | SQLite | TiDB ->
        if Option.is_some (ruleBracket lexbuf) then `Literal else `Open_literal
      | ClickHouse -> `Text
    }
  | "$" (ident? as tag) "$" { if Option.is_some (ruleInDollarQuotes tag lexbuf) then `Literal else `Open_literal }
  | '#' wsp* (digit+ as line) wsp* '"' (([^'"' '\\' '\n'] | '\\' [^'\n'])+ as file) '"' wsp* '\n'?
    { try
        match int_of_string_opt line with
        | Some line -> `Line_directive (line, Scanf.unescaped file)
        | None -> `Comment
      with Scanf.Scan_failure _ -> `Comment }
  | line_comment | block_comment { `Comment }
  | open_string | open_comment { `Open_literal }
  | ';' { `Semicolon }
  | blank+ { `Blank }
  | plain+ (blank+ plain+)* | [^ ';'] { `Text }
  | eof { `Eof }
and
ruleBracket = parse
  | (sb as s) ']' { Some s }
  | sb { None }
and
rulePropList acc = parse
  | wsp* (ident as k) wsp* ':' wsp* ([^',']* as v) ','? { rulePropList ((k, String.trim v) :: acc) lexbuf }
  | wsp* eof { Some (List.rev acc) }
  | _ { None }
(* extract tail of the input *)
and
ruleTail = parse
  | _* as tail { tail }
and
ruleMain dialect = parse
  | blank { ruleMain dialect lexbuf }

  | '('                { LPAREN }
  | ')'                { RPAREN }
  | ','   { COMMA }
  | '.'   { DOT }
  | '{'   { LCURLY (lexeme_start lexbuf) }
  | '}'   { RCURLY (lexeme_start lexbuf) }

  | line_comment | block_comment { ruleMain dialect lexbuf }

  | "*" { ASTERISK }
  | "=" { EQUAL }
  | "!" { EXCL }
  | "~" { TILDE }
  | "||" { CONCAT_OP }
  | "+" { PLUS }
  | "-" { MINUS }

  | "/" | "%" { NUM_DIV_OP } (* FIXME: in PostgreSQL, "%" is both int modulo and a trigram comparison operator *)
  | "<<" | ">>" { NUM_BIT_SHIFT }
  | "|" { NUM_BIT_OR }
  | "&" { NUM_BIT_AND }
  | ">" | ">=" | "<=" | "<" { NUM_CMP_OP }
  | "<>" | "!=" | "==" { NUM_EQ_OP }
  | "<=>" { NOT_DISTINCT_OP }
  | "<%" | "%>" | "<<%" | "%>>" { TEXT_CMP_OP }
  | "<->" | "<<->" | "<->>" | "<<<->" | "<->>>" { TEXT_DIST_OP }

  | "->"  {
      match (dialect : Dialect.t) with
      | ClickHouse -> LAMBDA_ARROW
      | MySQL | PostgreSQL | SQLite | TiDB -> JSON_EXTRACT_OP
    }
  | "->>" { JSON_UNQUOTE_EXTRACT_OP }

  | "?"   { QSTN }
  | "??"  { TWO_QSTN }
  | [':' '@'] (ident as str) { PARAM (Sql.make_located ~value:(Some str) ~pos:(pos lexbuf)) }
  | '&' (ident as value) { SHARED_QUERY_REF { value; pos = pos lexbuf } }
  | "::" { DOUBLECOLON }

  | '"' (dq as s) '"' { IDENT (identifier_spelling dialect (unescape '"' s)) }
  | '`' (bq as s) '`' { IDENT (identifier_spelling dialect (unescape '`' s)) }
  | '[' {
      match (dialect : Dialect.t) with
      | MySQL | PostgreSQL | SQLite | TiDB ->
        let start_p = lexbuf.lex_start_p in
        begin match ruleBracket lexbuf with
        | Some s -> lexbuf.lex_start_p <- start_p; IDENT (String.lowercase_ascii s)
        | None -> error lexbuf "unterminated string literal"
        end
      | ClickHouse -> LBRACKET
    }
  | ']' { RBRACKET }
  | "'" (sq as s) "'" { TEXT (unescape '\'' s) }
  | ['x' 'X'] "'" (sq as s) "'" { BLOB (unescape '\'' s) }
  (* http://www.postgresql.org/docs/current/interactive/sql-syntax-lexical.html#SQL-SYNTAX-DOLLAR-QUOTING *)
  | "$" (ident? as tag) "$" {
      let start_p = lexeme_start_p lexbuf in
      let body_start = lexbuf.lex_curr_pos in
      match ruleInDollarQuotes tag lexbuf with
      | Some stop -> lexbuf.lex_start_p <- start_p; TEXT (sub_lexeme lexbuf body_start stop)
      | None -> raise (Error ("unterminated dollar quote", (start_p.pos_cnum, lexeme_end lexbuf)))
    }
  | open_string { error lexbuf "unterminated string literal" }
  | open_comment { error lexbuf "unterminated comment" }

  | ident as str { if !Parser_state.mode = Ident then IDENT str (* no keywords, preserve case *) else get_ident dialect str }
  | digit+ as str { INTEGER (int_of_string str) }
  | digit+ '.' digit+ as str { FLOAT (float_of_string str) }
  | eof		{ EOF }
  | _	{ error lexbuf "unexpected character" }
and
ruleInDollarQuotes tag = parse
  | "$" (ident? as tag_) "$" { if String.equal tag_ tag then Some lexbuf.lex_start_pos else ruleInDollarQuotes tag lexbuf }
  | eof	        { None }
  | [^'$']+ | '$' { ruleInDollarQuotes tag lexbuf }

{

  let parse_rule semantics lexbuf =
    let token = ruleMain semantics.Dialect_semantics.dialect lexbuf in
    match !Parser_state.mode with
    | Normal | Ident -> token
    | Ignore -> if token = EOF then token else IGNORED

}
