type metrics = {
  confidence : float;
  var_loss : float;
  es_loss : float;
  sample_count : int;
}

let is_valid_confidence c = Float.is_finite c && c > 0.0 && c < 1.0

let check_finite_array name arr =
  let n = Array.length arr in
  if n = 0 then Error (Printf.sprintf "%s: sample array must be non-empty" name)
  else
    let rec scan i =
      if i = n then Ok ()
      else if not (Float.is_finite arr.(i)) then
        Error (Printf.sprintf "%s: non-finite value at index %d" name i)
      else scan (i + 1)
    in
    scan 0

let combine_pnl legs =
  match legs with
  | [] -> Error "Mc_risk.combine_pnl: at least one position leg is required"
  | (w0, p0) :: rest -> (
      match check_finite_array "Mc_risk.combine_pnl" p0 with
      | Error e -> Error e
      | Ok () ->
          if not (Float.is_finite w0) then
            Error "Mc_risk.combine_pnl: non-finite leg weight"
          else
            let n = Array.length p0 in
            let rec validate_legs = function
              | [] -> Ok ()
              | (w, p) :: tl ->
                  if not (Float.is_finite w) then
                    Error "Mc_risk.combine_pnl: non-finite leg weight"
                  else if Array.length p <> n then
                    Error
                      (Printf.sprintf
                         "Mc_risk.combine_pnl: leg length %d does not match %d"
                         (Array.length p) n)
                  else
                    match check_finite_array "Mc_risk.combine_pnl" p with
                    | Error e -> Error e
                    | Ok () -> validate_legs tl
            in
            match validate_legs rest with
            | Error e -> Error e
            | Ok () ->
                let acc = Array.init n (fun i -> w0 *. p0.(i)) in
                List.iter
                  (fun (w, p) ->
                    for i = 0 to n - 1 do
                      acc.(i) <- acc.(i) +. (w *. p.(i))
                    done)
                  rest;
                Ok acc)

let losses_of_pnl pnl =
  match check_finite_array "Mc_risk.losses_of_pnl" pnl with
  | Error e -> Error e
  | Ok () -> Ok (Array.map (fun x -> -.x) pnl)

let sorted_losses_of_pnl pnl =
  match losses_of_pnl pnl with
  | Error e -> Error e
  | Ok losses ->
      let sorted = Array.copy losses in
      Array.sort Float.compare sorted;
      Ok sorted

let quantile_sorted sorted confidence =
  let n = Array.length sorted in
  if n = 1 then sorted.(0)
  else
    let pos = confidence *. float_of_int (n - 1) in
    let lo = int_of_float (floor pos) in
    let hi = min (n - 1) (lo + 1) in
    let frac = pos -. float_of_int lo in
    (sorted.(lo) *. (1.0 -. frac)) +. (sorted.(hi) *. frac)

let es_from_sorted sorted var_thresh =
  let n = Array.length sorted in
  let rec sum_tail i acc cnt =
    if i = n then (acc, cnt)
    else if sorted.(i) >= var_thresh then
      sum_tail (i + 1) (acc +. sorted.(i)) (cnt + 1)
    else sum_tail (i + 1) acc cnt
  in
  let tail_sum, tail_cnt = sum_tail 0 0.0 0 in
  if tail_cnt > 0 then tail_sum /. float_of_int tail_cnt
  else sorted.(n - 1)

let var_of_pnl ~confidence pnl =
  if not (is_valid_confidence confidence) then
    Error "Mc_risk.var_of_pnl: confidence must be finite and in (0, 1)"
  else
    match sorted_losses_of_pnl pnl with
    | Error e -> Error e
    | Ok sorted -> Ok (quantile_sorted sorted confidence)

let es_of_pnl ~confidence pnl =
  if not (is_valid_confidence confidence) then
    Error "Mc_risk.es_of_pnl: confidence must be finite and in (0, 1)"
  else
    match sorted_losses_of_pnl pnl with
    | Error e -> Error e
    | Ok sorted ->
        let v = quantile_sorted sorted confidence in
        Ok (es_from_sorted sorted v)

let metrics_of_pnl ~confidence pnl =
  if not (is_valid_confidence confidence) then
    Error "Mc_risk.metrics_of_pnl: confidence must be finite and in (0, 1)"
  else
    match sorted_losses_of_pnl pnl with
    | Error e -> Error e
    | Ok sorted ->
        let var_loss = quantile_sorted sorted confidence in
        let es_loss = es_from_sorted sorted var_loss in
        Ok
          {
            confidence;
            var_loss;
            es_loss;
            sample_count = Array.length sorted;
          }
