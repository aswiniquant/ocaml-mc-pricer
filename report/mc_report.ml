type run_report = {
  label : string;
  price : float;
  std_err : float;
  risk : Mc_risk.metrics;
}

let escape_json_string s =
  let buf = Buffer.create (String.length s + 8) in
  Buffer.add_char buf '"';
  String.iter
    (function
      | '"' -> Buffer.add_string buf "\\\""
      | '\\' -> Buffer.add_string buf "\\\\"
      | '\n' -> Buffer.add_string buf "\\n"
      | '\r' -> Buffer.add_string buf "\\r"
      | '\t' -> Buffer.add_string buf "\\t"
      | c -> Buffer.add_char buf c)
    s;
  Buffer.add_char buf '"';
  Buffer.contents buf

let escape_csv_field s =
  let needs_quotes =
    String.contains s ',' || String.contains s '"' || String.contains s '\n'
    || String.contains s '\r'
  in
  if not needs_quotes then s
  else
    let buf = Buffer.create (String.length s + 4) in
    Buffer.add_char buf '"';
    String.iter
      (function
        | '"' -> Buffer.add_string buf "\"\""
        | c -> Buffer.add_char buf c)
      s;
    Buffer.add_char buf '"';
    Buffer.contents buf

let validate_report r =
  if String.length (String.trim r.label) = 0 then
    Error "Mc_report: label must be non-empty"
  else if
    not
      (Float.is_finite r.price && Float.is_finite r.std_err
     && Float.is_finite r.risk.confidence
     && Float.is_finite r.risk.var_loss
     && Float.is_finite r.risk.es_loss)
  then Error "Mc_report: numeric fields must be finite"
  else if r.risk.sample_count <= 0 then
    Error "Mc_report: sample_count must be positive"
  else Ok ()

let to_json r =
  match validate_report r with
  | Error e -> Error e
  | Ok () ->
      Ok
        (Printf.sprintf
           "{\n  \"label\": %s,\n  \"price\": %.10g,\n  \"std_err\": %.10g,\n  \"risk\": {\n    \"confidence\": %.10g,\n    \"var_loss\": %.10g,\n    \"es_loss\": %.10g,\n    \"sample_count\": %d\n  }\n}\n"
           (escape_json_string r.label) r.price r.std_err r.risk.confidence
           r.risk.var_loss r.risk.es_loss r.risk.sample_count)

let to_csv r =
  match validate_report r with
  | Error e -> Error e
  | Ok () ->
      let header = "label,price,std_err,confidence,var_loss,es_loss,sample_count" in
      let row =
        Printf.sprintf "%s,%.10g,%.10g,%.10g,%.10g,%.10g,%d"
          (escape_csv_field r.label) r.price r.std_err r.risk.confidence
          r.risk.var_loss r.risk.es_loss r.risk.sample_count
      in
      Ok (header ^ "\n" ^ row ^ "\n")

let format_summary r =
  match validate_report r with
  | Error e -> Error e
  | Ok () ->
      Ok
        (Printf.sprintf
           "[%s] price=%.6f (se=%.6f) | VaR(%.2f)=%.6f | ES(%.2f)=%.6f | n=%d"
           r.label r.price r.std_err r.risk.confidence r.risk.var_loss
           r.risk.confidence r.risk.es_loss r.risk.sample_count)
