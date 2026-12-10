module S = Chains.Sqlgg(Print_impl)

let run label f =
  Printf.printf "=== %s ===\n%!" label;
  Print_impl.clear_mock_responses ();
  Print_impl.setup_select_response [];
  f ()

let run_one label f =
  Printf.printf "=== %s ===\n%!" label;
  Print_impl.clear_mock_responses ();
  Print_impl.setup_select_one_response None;
  f ()

let () =
  let open S.Chain in
  run_one "chain: pick id" (fun () -> ignore (select () id ~uid:1L));
  run_one "chain: pick bio" (fun () -> ignore (select () bio ~uid:1L));
  run_one "chain: pick url (pulls profiles transitively)" (fun () -> ignore (select () url ~uid:1L));
  run_one "chain: pick all" (fun () ->
    ignore (select () (let+ i = id and+ b = bio and+ u = url in (i, b, u)) ~uid:1L))

let () =
  let open S.Chain3 in
  run_one "chain3: pick label (pulls the whole ancestor chain)" (fun () ->
    ignore (select () label ~uid:1L));
  run_one "chain3: pick url (badges not pulled)" (fun () ->
    ignore (select () url ~uid:1L))

let () =
  let open S.Diamond in
  run_one "diamond: pick url (one branch)" (fun () ->
    ignore (select () url ~uid:1L));
  run_one "diamond: pick label (other branch)" (fun () ->
    ignore (select () label ~uid:1L));
  run_one "diamond: pick both (parent emitted once)" (fun () ->
    ignore (select () (let+ u = url and+ l = label in (u, l)) ~uid:1L))

let () =
  let open S.Chain_pinned in
  run "chain_pinned: pick id (WHERE pins the whole chain, no joins dropped)" (fun () ->
    ignore (List.select () id ~label:"x"))
