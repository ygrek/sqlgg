module Q = Q.Sqlgg (Print_impl)
open Q.Pick_type

let () =
  Print_impl.clear_mock_responses ();
  Print_impl.setup_select_response [];
  select () ~type_:Type_.table_users ~key:5L ~statuses:[ "a"; "b" ] (fun ~id:_ -> ())
