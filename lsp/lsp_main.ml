open Sqlgg_lsp
open Linol_lwt

let position lines offset =
  let { Line_index.line; character } = Line_index.position lines offset in
  Position.create ~line ~character

let range lines (start, stop) =
  Range.create ~start:(position lines start) ~end_:(position lines stop)

module Session = struct
  module Line_indexes = Hashtbl.Make (DocumentUri)

  type line_index = {
    version : int;
    index : Line_index.t;
  }

  type t = {
    documents : Document.Cache.t;
    line_indexes : line_index Line_indexes.t;
  }

  let create () =
    { documents = Document.Cache.create (); line_indexes = Line_indexes.create 16 }

  let lines t ~encoding ~version uri content =
    match Line_indexes.find_opt t.line_indexes uri with
    | Some cached when Int.equal cached.version version ->
      cached.index
    | Some _ | None ->
      let index = Line_index.make ~position_encoding:encoding content in
      Line_indexes.replace t.line_indexes uri { version; index };
      index

  let offset lines (pos : Position.t) =
    Line_index.offset lines ~line:pos.line ~character:pos.character

  let locations ~encoding ~here ~lines locs =
    let indexes = Hashtbl.create 4 in
    let read file =
      match Hashtbl.find_opt indexes file with
      | Some index -> index
      | None ->
        let index =
          match Line_index.of_file ~position_encoding:encoding file with
          | lines -> Some lines
          | exception Sys_error msg ->
            prerr_endline ("sqlgg-lsp: " ^ msg);
            None
        in
        Hashtbl.add indexes file index;
        index
    in
    List.filter_map (fun (loc : Symbol.loc) ->
      let index =
        if String.equal loc.file here then Some lines else read loc.file
      in
      Option.map (fun index ->
        Location.create ~uri:(DocumentUri.of_path loc.file)
          ~range:(range index loc.pos))
        index)
      locs

  let diagnostics lines document =
    document.Document.statements
    |> Array.to_seq
    |> Seq.concat_map (fun (statement : Document.checked_statement) ->
      List.to_seq (Document.errors statement.stmt))
    |> Seq.map (fun (e : Document.error) ->
      Diagnostic.create ~range:(range lines e.pos) ~severity:DiagnosticSeverity.Error
        ~source:"sqlgg" ~message:(`String e.msg) ())
    |> List.of_seq

  let semantic_tokens lines document =
    let delta (prev : Position.t) (token : Ide.token) =
      let pos = position lines (fst token.pos) in
      let stop = position lines (snd token.pos) in
      let delta_line = pos.line - prev.line in
      let delta_char =
        if Int.equal delta_line 0 then pos.character - prev.character else pos.character
      in
      let type_index =
        match token.typ with
        | Params.Parameter -> 0
        | Enum -> 1
        | Enum_member -> 2
      in
      pos,
      [ delta_line; delta_char; stop.character - pos.character; type_index; 0 ]
    in
    let (_, deltas) =
      Ide.semantic_tokens ~lines document
      |> List.fold_left_map delta (Position.create ~line:0 ~character:0)
    in
    Some (SemanticTokens.create ~data:(Array.of_list (List.concat deltas)) ())

  let hover pos lines document =
    Option.bind (Ide.create document ~offset:(offset lines pos)) Ide.hover
    |> Option.map (fun (markdown, pos) ->
      let contents =
        `MarkupContent (MarkupContent.create ~kind:MarkupKind.Markdown ~value:markdown)
      in
      Hover.create ~contents ~range:(range lines pos) ())

  let definition ~encoding pos lines document =
    let locs = Option.fold ~none:[] ~some:Ide.definition (Ide.create document ~offset:(offset lines pos)) in
    match locations ~encoding ~here:document.Document.path ~lines locs with
    | [] -> None
    | found -> Some (`Location found)

  let completion pos lines document =
    let (replace, completions) = Completion.make document (offset lines pos) in
    match completions with
    | [] -> None
    | completions ->
      let edit_range = range lines replace in
      let completion (candidate : Completion.item) =
        CompletionItem.create ~label:candidate.label ~detail:candidate.detail ~kind:candidate.kind
          ~sortText:(Printf.sprintf "%03d%s" candidate.rank candidate.label)
          ~textEdit:(`TextEdit (TextEdit.create ~range:edit_range ~newText:candidate.label)) ()
      in
      Some (`List (List.map completion completions))

  let forget t uri =
    Document.Cache.forget t.documents (DocumentUri.to_path uri);
    Line_indexes.remove t.line_indexes uri
end

let with_document ~request ~session ~encoding ~uri ~config ~version content f =
  let path = DocumentUri.to_path uri in
  match
    Document.analyze ~cache:session.Session.documents ~config ~path content
    |> Result.map (fun document -> f (Session.lines session ~encoding ~version uri content) document)
  with
  | result -> Result.map_error (fun error -> `Config error) result
  | exception (Out_of_memory as exn) -> raise exn
  | exception exn ->
    Printf.eprintf "sqlgg-lsp: %s failed for %s: %s (%s)\n%s%!"
      request path
      (Sqlgg.Parser_utils.message_of_exn exn) (Printexc.to_string exn)
      (Printexc.get_backtrace ());
    Error (`Unexpected exn)

let project_request ~request ~session ~encoding ~uri doc f =
  Option.bind (Project.locate (DocumentUri.to_path uri)) (fun config ->
    with_document ~request ~session ~encoding ~uri ~config
      ~version:doc.Linol_lwt.Jsonrpc2.version doc.content f
    |> Result.value ~default:None)

let diagnostic_result ~request ~session ~encoding ~uri ~config ~version content =
  let error message =
    let start = Position.create ~line:0 ~character:0 in
    [ Diagnostic.create
        ~range:(Range.create ~start
          ~end_:(Position.create ~line:0 ~character:1))
        ~severity:DiagnosticSeverity.Error ~source:"sqlgg"
        ~message:(`String message)
        () ]
  in
  match with_document ~request ~session ~encoding ~uri ~config ~version content Session.diagnostics with
  | Ok result -> result
  | Error (`Config config) -> error (Project.error_message config)
  | Error (`Unexpected exn) -> error ("sqlgg-lsp: " ^ Sqlgg.Parser_utils.message_of_exn exn)

let publish_diagnostics
    (notify_back : Linol_lwt.Jsonrpc2.notify_back) ~version uri diagnostics =
  let params = PublishDiagnosticsParams.create ~uri ~version ~diagnostics () in
  notify_back#send_notification
    (Linol.Lsp.Server_notification.PublishDiagnostics params)

class sqlgg_lsp =
  object (self)
    inherit Linol_lwt.Jsonrpc2.server as super

    method spawn_query_handler f = Linol_lwt.spawn f

    method! config_hover = Some (`Bool true)
    method! config_definition = Some (`Bool true)

    method! config_completion =
      Some (CompletionOptions.create ~triggerCharacters:[ "."; "@" ] ())

    method! config_modify_capabilities (capabilities : ServerCapabilities.t) =
      let capabilities = super#config_modify_capabilities capabilities in
      let types = List.map Params.token_type_to_string Params.all_of_token_type in
      let legend = SemanticTokensLegend.create ~tokenTypes:types ~tokenModifiers:[] in
      { capabilities with
        semanticTokensProvider =
          Some (`SemanticTokensOptions (SemanticTokensOptions.create ~legend ~full:(`Bool true) ())) }

    val session = Session.create ()

    method on_notif_doc_did_open ~notify_back doc ~content =
      let path = DocumentUri.to_path doc.TextDocumentItem.uri in
      let diagnostics =
        match Project.locate path with
        | Some config ->
          Printf.eprintf "sqlgg-lsp: %s: schema from %s\n%!" path config;
          diagnostic_result ~request:"didOpen" ~session ~encoding:positionEncoding
            ~uri:doc.uri ~config ~version:doc.version content
      | None ->
        Printf.eprintf
          "sqlgg-lsp: %s: disabled (no sqlgg.json above this file)\n%!" path;
        []
      in
      publish_diagnostics notify_back ~version:doc.version doc.uri diagnostics

    method on_notif_doc_did_change ~notify_back doc _changes ~old_content:_ ~new_content =
      let diagnostics =
        let config = Project.locate (DocumentUri.to_path doc.uri) in
        Option.fold config ~none:[] ~some:(fun config ->
          diagnostic_result ~request:"didChange" ~session ~encoding:positionEncoding
            ~uri:doc.uri ~config ~version:doc.version new_content)
      in
      publish_diagnostics notify_back ~version:doc.version doc.uri diagnostics

    method on_notif_doc_did_close ~notify_back doc =
      Session.forget session doc.TextDocumentIdentifier.uri;
      Hashtbl.remove docs doc.uri;
      notify_back#send_diagnostic []

    method! on_request_unhandled : type r.
        notify_back:Linol_lwt.Jsonrpc2.notify_back ->
        id:Linol_lwt.Jsonrpc2.Req_id.t ->
        r Linol.Lsp.Client_request.t ->
        r Linol_lwt.t =
      fun ~notify_back ~id req ->
        match req with
        | Linol.Lsp.Client_request.SemanticTokensFull
            { textDocument = identifier; _ } ->
          begin match self#find_doc identifier.TextDocumentIdentifier.uri with
          | None -> Linol_lwt.return None
          | Some state ->
            project_request ~request:"semanticTokens" ~session ~encoding:positionEncoding
              ~uri:identifier.uri state Session.semantic_tokens
            |> Linol_lwt.return
          end
        | _ -> super#on_request_unhandled ~notify_back ~id req

    method! on_req_hover ~notify_back:_ ~id:_ ~uri ~pos ~workDoneToken:_ doc =
      project_request ~request:"hover" ~session ~encoding:positionEncoding ~uri doc
        (Session.hover pos)
      |> Linol_lwt.return

    method! on_req_definition ~notify_back:_ ~id:_ ~uri ~pos ~workDoneToken:_
        ~partialResultToken:_ doc =
      project_request ~request:"definition" ~session ~encoding:positionEncoding ~uri doc
        (Session.definition ~encoding:positionEncoding pos)
      |> Linol_lwt.return

    method! on_req_completion ~notify_back:_ ~id:_ ~uri ~pos ~ctx:_
        ~workDoneToken:_ ~partialResultToken:_ doc =
      project_request ~request:"completion" ~session ~encoding:positionEncoding ~uri doc
        (Session.completion pos)
      |> Linol_lwt.return
  end

let () =
  Printexc.record_backtrace true;
  let server = new sqlgg_lsp in
  let rpc = Linol_lwt.Jsonrpc2.create_stdio ~env:() server in
  try
    Linol_lwt.run
      (Linol_lwt.Jsonrpc2.run
        ~shutdown:(fun () -> server#get_status = `ReceivedExit) rpc)
  with exn ->
    let backtrace = Printexc.get_backtrace () in
    Printf.eprintf "sqlgg-lsp fatal: %s\n%s%!" (Printexc.to_string exn) backtrace;
    exit 1
