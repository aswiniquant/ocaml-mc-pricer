let contains_substring ~haystack ~needle =
  let h_len = String.length haystack in
  let n_len = String.length needle in
  if n_len = 0 then true
  else if n_len > h_len then false
  else
    let rec loop i =
      if i > h_len - n_len then false
      else if String.sub haystack i n_len = needle then true
      else loop (i + 1)
    in
    loop 0

let read_file path =
  let ic = open_in path in
  let len = in_channel_length ic in
  let content = really_input_string ic len in
  close_in ic;
  content

let run_cmd_capture cmd =
  let ic = Unix.open_process_in cmd in
  let buf = Buffer.create 512 in
  (try
     while true do
       Buffer.add_char buf (input_char ic)
     done
   with End_of_file -> ());
  let status = Unix.close_process_in ic in
  (status, Buffer.contents buf)

let find_cli_binary () =
  let candidates =
    [
      "../bin/main.exe";
      "../../_build/default/bin/main.exe";
      "_build/default/bin/main.exe";
    ]
  in
  List.find_opt Sys.file_exists candidates

let () =
  let metrics : Mc_risk.metrics =
    {
      confidence = 0.95;
      var_loss = 18.5;
      es_loss = 24.25;
      sample_count = 1000;
    }
  in
  let report : Mc_report.run_report =
    {
      label = "eur_call_basket";
      price = 12.3456;
      std_err = 0.0123;
      risk = metrics;
    }
  in
  (match Mc_report.to_json report with
  | Error e -> failwith ("to_json failed: " ^ e)
  | Ok json ->
      if not (contains_substring ~haystack:json ~needle:"\"label\": \"eur_call_basket\"") then
        failwith "json missing label";
      if not (contains_substring ~haystack:json ~needle:"\"sample_count\": 1000") then
        failwith "json missing sample_count");
  (match Mc_report.to_csv report with
  | Error e -> failwith ("to_csv failed: " ^ e)
  | Ok csv ->
      if
        not
          (contains_substring ~haystack:csv
             ~needle:"label,price,std_err,confidence,var_loss,es_loss,sample_count")
      then failwith "csv missing header";
      if
        not
          (contains_substring ~haystack:csv
             ~needle:"eur_call_basket,12.3456,0.0123,0.95,18.5,24.25,1000")
      then failwith "csv missing row");
  (match Mc_report.format_summary report with
  | Error e -> failwith ("format_summary failed: " ^ e)
  | Ok summary ->
      if not (contains_substring ~haystack:summary ~needle:"[eur_call_basket]") then
        failwith "summary missing label");
  let bad_report = { report with label = "   " } in
  if Result.is_ok (Mc_report.to_json bad_report) then
    failwith "expected blank label to fail validation";

  (match find_cli_binary () with
  | None ->
      failwith "could not locate built CLI binary for integration check"
  | Some bin_path ->
      let status_json, out_json =
        run_cmd_capture (Printf.sprintf "%s --format json" (Filename.quote bin_path))
      in
      if status_json <> Unix.WEXITED 0 then
        failwith "CLI --format json exited non-zero";
      if not (contains_substring ~haystack:out_json ~needle:"\"var_loss\":") then
        failwith "CLI json missing var_loss";

      let tmp_csv = Filename.temp_file "mc_pricer_test_" ".csv" in
      let status_csv, _ =
        run_cmd_capture
          (Printf.sprintf "%s --format csv --confidence 0.99 --out %s"
             (Filename.quote bin_path) (Filename.quote tmp_csv))
      in
      if status_csv <> Unix.WEXITED 0 then begin
        (try Sys.remove tmp_csv with Sys_error _ -> ());
        failwith "CLI --format csv --out exited non-zero"
      end;
      let csv_content = read_file tmp_csv in
      (try Sys.remove tmp_csv with Sys_error _ -> ());
      if
        not
          (contains_substring ~haystack:csv_content
             ~needle:"label,price,std_err,confidence,var_loss,es_loss,sample_count")
      then failwith "CLI csv file missing header";
      if not (contains_substring ~haystack:csv_content ~needle:",0.99,") then
        failwith "CLI csv file missing confidence 0.99";

      let status_bad_fmt, _ =
        run_cmd_capture
          (Printf.sprintf "%s --format xml" (Filename.quote bin_path))
      in
      if status_bad_fmt = Unix.WEXITED 0 then
        failwith "expected invalid --format to exit non-zero";

      let status_bad_conf, _ =
        run_cmd_capture
          (Printf.sprintf "%s --format json --confidence 1.5" (Filename.quote bin_path))
      in
      if status_bad_conf = Unix.WEXITED 0 then
        failwith "expected out-of-range --confidence to exit non-zero");

  print_endline "test_mc_report: ok"
