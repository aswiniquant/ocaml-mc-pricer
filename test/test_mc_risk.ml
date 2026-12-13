let assert_close ~label ~expected ~actual ~tol =
  let diff = abs_float (expected -. actual) in
  if diff > tol then
    failwith
      (Printf.sprintf "%s: expected %.8f, got %.8f (diff=%.2e > tol=%.2e)" label
         expected actual diff tol)

let () =
  let pnl = [| 10.0; 5.0; 2.0; 0.0; -4.0; -8.0; -12.0; -16.0; -20.0; -30.0 |] in
  match Mc_risk.metrics_of_pnl ~confidence:0.9 pnl with
  | Error e -> failwith ("unexpected error: " ^ e)
  | Ok m ->
      assert_close ~label:"var_90" ~expected:21.0 ~actual:m.var_loss ~tol:1e-12;
      assert_close ~label:"es_90" ~expected:30.0 ~actual:m.es_loss ~tol:1e-12;
      if m.es_loss < m.var_loss then failwith "expected ES >= VaR";
      if m.sample_count <> 10 then failwith "expected sample_count = 10";
      (match
         Mc_risk.combine_pnl
           [ (1.0, [| 2.0; -1.0; 4.0 |]); (2.0, [| -0.5; 3.0; -1.0 |]) ]
       with
      | Error e -> failwith ("combine_pnl failed: " ^ e)
      | Ok agg ->
          assert_close ~label:"agg_0" ~expected:1.0 ~actual:agg.(0) ~tol:1e-12;
          assert_close ~label:"agg_1" ~expected:5.0 ~actual:agg.(1) ~tol:1e-12;
          assert_close ~label:"agg_2" ~expected:2.0 ~actual:agg.(2) ~tol:1e-12);
      if Result.is_ok (Mc_risk.var_of_pnl ~confidence:1.0 pnl) then
        failwith "expected confidence=1.0 to fail";
      if Result.is_ok (Mc_risk.var_of_pnl ~confidence:0.9 [||]) then
        failwith "expected empty array to fail";
      print_endline "test_mc_risk: ok"
