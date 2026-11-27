module Q = Q.Sqlgg (Print_impl)
open Q.Pick_type

let () =
  Print_impl.clear_mock_responses ();
  Print_impl.setup_select_response [];
  select () ~type_:(Type_.query_active ~type_:"on" ~p:10L) ~key:5L ~statuses:[ "a"; "b" ] (fun ~id:_ -> ())
