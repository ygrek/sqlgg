module Q = Reusable.Sqlgg(Print_impl)
open Q.Pick_filtered

let run ~min_id ~filter =
  Print_impl.clear_mock_responses ();
  Print_impl.setup_select_response [];
  select () ~before:"b" ~mid:7L ~min_id ~filter ~after:5L
    ~src:(Src.query_active_users ~status:"on") (fun ~before:_ ~id:_ -> ())

let () =
  run ~min_id:(Some 1L) ~filter:(`Status "outer");
  run ~min_id:None ~filter:`All
