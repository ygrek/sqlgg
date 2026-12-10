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

module Whitespace = Whitespace.Sqlgg(Print_impl)

let () =
  let open Whitespace.Ws in
  run_one "ws: pick id -> both joins dropped, no gaps" (fun () ->
    ignore (select () id ~uid:1L));
  run_one "ws: pick id + bio -> profiles kept, billing gap collapsed" (fun () ->
    ignore (select () (let+ i = id and+ b = bio in (i, b)) ~uid:1L));
  run_one "ws: pick id + plan -> profiles gap collapsed, billing kept" (fun () ->
    ignore (select () (let+ i = id and+ p = plan in (i, p)) ~uid:1L));
  run_one "ws: pick all -> both joins, single spaces" (fun () ->
    ignore (select ()
      (let+ i = id and+ b = bio and+ p = plan in (i, b, p))
      ~uid:1L))
