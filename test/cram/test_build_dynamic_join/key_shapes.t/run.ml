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

module Key_shapes = Key_shapes.Sqlgg(Print_impl)

let () =
  let open Key_shapes.Unique_key in
  run "key_shapes/unique: pick id -> join kept (MySQL TEXT key equated to a TEXT column)" (fun () -> ignore (List.select () id ~uid:1L));
  run "key_shapes/unique: pick label -> join present" (fun () -> ignore (List.select () label ~uid:1L))

let () =
  let open Key_shapes.Composite_partial in
  run "key_shapes/composite_partial: pick id -> join kept" (fun () -> ignore (List.select () id ~uid:1L))

let () =
  let open Key_shapes.Composite_full in
  run_one "key_shapes/composite_full: pick id -> join dropped" (fun () -> ignore (select () id ~uid:1L));
  run_one "key_shapes/composite_full: pick title -> join present" (fun () -> ignore (select () title ~uid:1L))
