type option_kind = Call | Put

type barrier_kind =
  | Up_and_out
  | Down_and_out
  | Up_and_in
  | Down_and_in

type greeks = {
  delta : float;
  gamma : float;
  vega : float;
  theta : float;
  rho : float;
}

type mc_result = {
  estimate : float;
  std_error : float;
  ci_95_half_width : float;
}

let z_95 = 1.959963984540054
let sqrt_2pi = 2.5066282746310002

let is_finite x =
  match classify_float x with
  | FP_normal | FP_subnormal | FP_zero -> true
  | FP_infinite | FP_nan -> false

(* Standard normal PDF *)
let norm_pdf x = exp (-0.5 *. x *. x) /. sqrt_2pi

(* Standard normal CDF via Abramowitz & Stegun 26.2.17 rational approximation *)
let norm_cdf x =
  if x <= -38.0 then 0.0
  else if x >= 38.0 then 1.0
  else
    let abs_x = abs_float x in
    let p = 0.2316419 in
    let b1 = 0.319381530 in
    let b2 = -0.356563782 in
    let b3 = 1.781477937 in
    let b4 = -1.821255978 in
    let b5 = 1.330274429 in
    let t = 1.0 /. (1.0 +. (p *. abs_x)) in
    let poly =
      ((((b5 *. t +. b4) *. t +. b3) *. t +. b2) *. t +. b1) *. t
    in
    let cdf_pos = 1.0 -. (norm_pdf abs_x *. poly) in
    if x >= 0.0 then cdf_pos else 1.0 -. cdf_pos

let payoff_of_kind ~kind ~spot ~strike =
  match kind with
  | Call -> max 0.0 (spot -. strike)
  | Put -> max 0.0 (strike -. spot)

let validate_market ~spot ~strike ~rate ~div ~vol ~maturity =
  if not (is_finite spot && spot > 0.0) then Error "spot must be finite and > 0"
  else if not (is_finite strike && strike > 0.0) then
    Error "strike must be finite and > 0"
  else if not (is_finite rate) then Error "rate must be finite"
  else if not (is_finite div) then Error "div must be finite"
  else if not (is_finite vol && vol >= 0.0) then
    Error "vol must be finite and >= 0"
  else if not (is_finite maturity && maturity > 0.0) then
    Error "maturity must be finite and > 0"
  else Ok ()

let validate_mc_counts ~paths ~steps =
  if paths <= 0 then Error "paths must be > 0"
  else if steps <= 0 then Error "steps must be > 0"
  else Ok ()

let bs_price ~kind ~spot ~strike ~rate ~div ~vol ~maturity =
  let disc_r = exp (-.rate *. maturity) in
  let disc_q = exp (-.div *. maturity) in
  let fwd = spot *. disc_q in
  let pv_k = strike *. disc_r in
  if vol <= 1e-15 || maturity <= 1e-15 then
    match kind with
    | Call -> max 0.0 (fwd -. pv_k)
    | Put -> max 0.0 (pv_k -. fwd)
  else
    let sqrt_t = sqrt maturity in
    let v_sqrt_t = vol *. sqrt_t in
    let d1 =
      (log (spot /. strike) +. ((rate -. div +. (0.5 *. vol *. vol)) *. maturity))
      /. v_sqrt_t
    in
    let d2 = d1 -. v_sqrt_t in
    match kind with
    | Call -> (fwd *. norm_cdf d1) -. (pv_k *. norm_cdf d2)
    | Put -> (pv_k *. norm_cdf (-.d2)) -. (fwd *. norm_cdf (-.d1))

let bs_greeks ~kind ~spot ~strike ~rate ~div ~vol ~maturity =
  let disc_r = exp (-.rate *. maturity) in
  let disc_q = exp (-.div *. maturity) in
  if vol <= 1e-15 || maturity <= 1e-15 then
    let fwd = spot *. disc_q in
    let pv_k = strike *. disc_r in
    let delta =
      match kind with
      | Call -> if fwd > pv_k then disc_q else 0.0
      | Put -> if pv_k > fwd then -.disc_q else 0.0
    in
    { delta; gamma = 0.0; vega = 0.0; theta = 0.0; rho = 0.0 }
  else
    let sqrt_t = sqrt maturity in
    let v_sqrt_t = vol *. sqrt_t in
    let d1 =
      (log (spot /. strike) +. ((rate -. div +. (0.5 *. vol *. vol)) *. maturity))
      /. v_sqrt_t
    in
    let d2 = d1 -. v_sqrt_t in
    let pdf_d1 = norm_pdf d1 in
    let gamma = (disc_q *. pdf_d1) /. (spot *. v_sqrt_t) in
    let vega = spot *. disc_q *. pdf_d1 *. sqrt_t in
    match kind with
    | Call ->
        let delta = disc_q *. norm_cdf d1 in
        let dv_dt =
          (-0.5 *. spot *. disc_q *. pdf_d1 *. vol /. sqrt_t)
          -. (rate *. strike *. disc_r *. norm_cdf d2)
          +. (div *. spot *. disc_q *. norm_cdf d1)
        in
        let rho = maturity *. strike *. disc_r *. norm_cdf d2 in
        { delta; gamma; vega; theta = -.dv_dt; rho }
    | Put ->
        let delta = disc_q *. (norm_cdf d1 -. 1.0) in
        let dv_dt =
          (-0.5 *. spot *. disc_q *. pdf_d1 *. vol /. sqrt_t)
          +. (rate *. strike *. disc_r *. norm_cdf (-.d2))
          -. (div *. spot *. disc_q *. norm_cdf (-.d1))
        in
        let rho = -.maturity *. strike *. disc_r *. norm_cdf (-.d2) in
        { delta; gamma; vega; theta = -.dv_dt; rho }

let implied_vol_bs ~kind ~target_price ~spot ~strike ~rate ~div ~maturity =
  match validate_market ~spot ~strike ~rate ~div ~vol:0.2 ~maturity with
  | Error e -> Error e
  | Ok () ->
      if not (is_finite target_price) || target_price < 0.0 then
        Error "target_price must be finite and >= 0"
      else
        let lo_init = 1e-6 in
        let hi_init = 5.0 in
        let f sigma =
          bs_price ~kind ~spot ~strike ~rate ~div ~vol:sigma ~maturity
          -. target_price
        in
        let f_lo = f lo_init in
        let f_hi = f hi_init in
        if abs_float f_lo <= 1e-10 then Ok lo_init
        else if abs_float f_hi <= 1e-10 then Ok hi_init
        else if f_lo *. f_hi > 0.0 then
          Error "target_price outside implied volatility bracket [1e-6, 5.0]"
        else
          let rec bisect ~lo ~f_lo ~hi ~f_hi iter =
            if iter >= 120 || abs_float (hi -. lo) <= 1e-10 then
              Ok (0.5 *. (lo +. hi))
            else
              let mid = 0.5 *. (lo +. hi) in
              let f_mid = f mid in
              if abs_float f_mid <= 1e-10 then Ok mid
              else if f_lo *. f_mid <= 0.0 then
                bisect ~lo ~f_lo ~hi:mid ~f_hi:f_mid (iter + 1)
              else bisect ~lo:mid ~f_lo:f_mid ~hi ~f_hi (iter + 1)
          in
          let rec newton sigma ~lo ~f_lo ~hi ~f_hi iter =
            if iter >= 40 then bisect ~lo ~f_lo ~hi ~f_hi 0
            else
              let diff = f sigma in
              if abs_float diff <= 1e-10 then Ok sigma
              else
                let lo', f_lo', hi', f_hi' =
                  if f_lo *. diff <= 0.0 then (lo, f_lo, sigma, diff)
                  else (sigma, diff, hi, f_hi)
                in
                let vega =
                  (bs_greeks ~kind ~spot ~strike ~rate ~div ~vol:sigma ~maturity)
                    .vega
                in
                if not (is_finite vega) || abs_float vega <= 1e-10 then
                  bisect ~lo:lo' ~f_lo:f_lo' ~hi:hi' ~f_hi:f_hi' 0
                else
                  let cand = sigma -. (diff /. vega) in
                  if cand > lo' && cand < hi' then
                    newton cand ~lo:lo' ~f_lo:f_lo' ~hi:hi' ~f_hi:f_hi' (iter + 1)
                  else bisect ~lo:lo' ~f_lo:f_lo' ~hi:hi' ~f_hi:f_hi' 0
          in
          let init_guess = 0.5 *. (lo_init +. hi_init) in
          newton init_guess ~lo:lo_init ~f_lo ~hi:hi_init ~f_hi 0

type welford = {
  n : int;
  mean : float;
  m2 : float;
}

let welford_empty = { n = 0; mean = 0.0; m2 = 0.0 }

let welford_add w x =
  let n' = w.n + 1 in
  let delta = x -. w.mean in
  let mean' = w.mean +. (delta /. float_of_int n') in
  let delta2 = x -. mean' in
  let m2' = w.m2 +. (delta *. delta2) in
  { n = n'; mean = mean'; m2 = m2' }

let result_of_welford w =
  if w.n <= 0 then { estimate = 0.0; std_error = 0.0; ci_95_half_width = 0.0 }
  else if w.n = 1 then
    { estimate = w.mean; std_error = 0.0; ci_95_half_width = 0.0 }
  else
    let sample_var = w.m2 /. float_of_int (w.n - 1) in
    let se = sqrt (max 0.0 sample_var /. float_of_int w.n) in
    { estimate = w.mean; std_error = se; ci_95_half_width = z_95 *. se }

let price_european_gbm ~kind ~spot ~strike ~rate ~div ~vol ~maturity ~paths
    ~antithetic rng =
  match validate_market ~spot ~strike ~rate ~div ~vol ~maturity with
  | Error e -> Error e
  | Ok () -> (
      match validate_mc_counts ~paths ~steps:1 with
      | Error e -> Error e
      | Ok () -> (
          match
            Mc_models.make_gbm ~s0:spot ~mu:(rate -. div) ~sigma:vol
          with
          | Error e -> Error e
          | Ok gbm ->
              let disc = exp (-.rate *. maturity) in
              if not antithetic then
                let rec loop i rng w =
                  if i = paths then Ok (result_of_welford w, rng)
                  else
                    let s_t, rng' =
                      Mc_models.Gbm.fold_path gbm ~t_end:maturity ~steps:1
                        ~init_acc:gbm.s0
                        ~f:(fun _acc ~step_idx:_ ~t:_ s -> s)
                        rng
                    in
                    let pv = disc *. payoff_of_kind ~kind ~spot:s_t ~strike in
                    loop (i + 1) rng' (welford_add w pv)
                in
                loop 0 rng welford_empty
              else
                let num_pairs = (paths + 1) / 2 in
                let drift =
                  (gbm.mu -. (0.5 *. gbm.sigma *. gbm.sigma)) *. maturity
                in
                let vol_sqrt_t = gbm.sigma *. sqrt maturity in
                let rec loop_pairs p rng w =
                  if p = num_pairs then Ok (result_of_welford w, rng)
                  else
                    let (z1, z2), rng' = Mc_rng.normal_antithetic rng in
                    let s_pos = gbm.s0 *. exp (drift +. (vol_sqrt_t *. z1)) in
                    let s_neg = gbm.s0 *. exp (drift +. (vol_sqrt_t *. z2)) in
                    let pv_pos = disc *. payoff_of_kind ~kind ~spot:s_pos ~strike in
                    let pv_neg = disc *. payoff_of_kind ~kind ~spot:s_neg ~strike in
                    let pair_avg = 0.5 *. (pv_pos +. pv_neg) in
                    loop_pairs (p + 1) rng' (welford_add w pair_avg)
                in
                loop_pairs 0 rng welford_empty))

let price_european_gbm_cv ~kind ~spot ~strike ~rate ~div ~vol ~maturity ~paths
    rng =
  match validate_market ~spot ~strike ~rate ~div ~vol ~maturity with
  | Error e -> Error e
  | Ok () -> (
      if paths < 2 then Error "paths must be >= 2 for control variate estimation"
      else
        match
          Mc_models.make_gbm ~s0:spot ~mu:(rate -. div) ~sigma:vol
        with
        | Error e -> Error e
        | Ok gbm ->
            let disc = exp (-.rate *. maturity) in
            let cv_exact_mean = spot *. exp (-.div *. maturity) in
            let n = paths in
            let ys = Array.make n 0.0 in
            let xs = Array.make n 0.0 in
            let rec collect i rng sum_y sum_x =
              if i = n then (sum_y /. float_of_int n, sum_x /. float_of_int n, rng)
              else
                let s_t, rng' =
                  Mc_models.Gbm.fold_path gbm ~t_end:maturity ~steps:1
                    ~init_acc:gbm.s0
                    ~f:(fun _acc ~step_idx:_ ~t:_ s -> s)
                    rng
                in
                let y = disc *. payoff_of_kind ~kind ~spot:s_t ~strike in
                let x = disc *. s_t in
                ys.(i) <- y;
                xs.(i) <- x;
                collect (i + 1) rng' (sum_y +. y) (sum_x +. x)
            in
            let mean_y, mean_x, rng_final = collect 0 rng 0.0 0.0 in
            let rec moments i cov var_x =
              if i = n then (cov, var_x)
              else
                let dy = ys.(i) -. mean_y in
                let dx = xs.(i) -. mean_x in
                moments (i + 1) (cov +. (dy *. dx)) (var_x +. (dx *. dx))
            in
            let cov_xy, var_x = moments 0 0.0 0.0 in
            let beta = if var_x <= 1e-24 then 0.0 else cov_xy /. var_x in
            let rec acc_cv i w =
              if i = n then result_of_welford w
              else
                let y_cv = ys.(i) -. (beta *. (xs.(i) -. cv_exact_mean)) in
                acc_cv (i + 1) (welford_add w y_cv)
            in
            Ok (acc_cv 0 welford_empty, rng_final))

let price_asian_gbm ~kind ~spot ~strike ~rate ~div ~vol ~maturity ~steps ~paths
    ~antithetic rng =
  match validate_market ~spot ~strike ~rate ~div ~vol ~maturity with
  | Error e -> Error e
  | Ok () -> (
      match validate_mc_counts ~paths ~steps with
      | Error e -> Error e
      | Ok () -> (
          match
            Mc_models.make_gbm ~s0:spot ~mu:(rate -. div) ~sigma:vol
          with
          | Error e -> Error e
          | Ok gbm ->
              let disc = exp (-.rate *. maturity) in
              let steps_f = float_of_int steps in
              let dt = maturity /. steps_f in
              let sqrt_dt = sqrt dt in
              let drift = (gbm.mu -. (0.5 *. gbm.sigma *. gbm.sigma)) *. dt in
              let run_with_normals ~use_neg rng =
                let rec step_loop k s sum_s rng =
                  if k > steps then (sum_s /. steps_f, rng)
                  else
                    let (z1, z2), rng' = Mc_rng.normal_antithetic rng in
                    let z = if use_neg then z2 else z1 in
                    let s' = s *. exp (drift +. (gbm.sigma *. sqrt_dt *. z)) in
                    step_loop (k + 1) s' (sum_s +. s') rng'
                in
                let avg_s, rng_end = step_loop 1 gbm.s0 0.0 rng in
                (disc *. payoff_of_kind ~kind ~spot:avg_s ~strike, rng_end)
              in
              if not antithetic then
                let rec loop i rng w =
                  if i = paths then Ok (result_of_welford w, rng)
                  else
                    let pv, rng' = run_with_normals ~use_neg:false rng in
                    loop (i + 1) rng' (welford_add w pv)
                in
                loop 0 rng welford_empty
              else
                let num_pairs = (paths + 1) / 2 in
                let rec loop_pairs p rng w =
                  if p = num_pairs then Ok (result_of_welford w, rng)
                  else
                    let pv_pos, rng1 = run_with_normals ~use_neg:false rng in
                    let pv_neg, rng2 = run_with_normals ~use_neg:true rng in
                    let _, rng_next = Mc_rng.split (Mc_rng.combine rng1 rng2) in
                    let pair_avg = 0.5 *. (pv_pos +. pv_neg) in
                    loop_pairs (p + 1) rng_next (welford_add w pair_avg)
                in
                loop_pairs 0 rng welford_empty))

let price_barrier_gbm ~kind ~barrier_kind ~spot ~strike ~barrier ~rate ~div
    ~vol ~maturity ~steps ~paths rng =
  match validate_market ~spot ~strike ~rate ~div ~vol ~maturity with
  | Error e -> Error e
  | Ok () -> (
      match validate_mc_counts ~paths ~steps with
      | Error e -> Error e
      | Ok () -> (
          if not (is_finite barrier && barrier > 0.0) then
            Error "barrier must be finite and > 0"
          else
            match
              Mc_models.make_gbm ~s0:spot ~mu:(rate -. div) ~sigma:vol
            with
            | Error e -> Error e
            | Ok gbm ->
                let disc = exp (-.rate *. maturity) in
                let is_up =
                  match barrier_kind with
                  | Up_and_out | Up_and_in -> true
                  | Down_and_out | Down_and_in -> false
                in
                let is_knock_out =
                  match barrier_kind with
                  | Up_and_out | Down_and_out -> true
                  | Up_and_in | Down_and_in -> false
                in
                let breached_at s =
                  if is_up then s >= barrier else s <= barrier
                in
                let rec loop i rng w =
                  if i = paths then Ok (result_of_welford w, rng)
                  else
                    let (hit, s_t), rng' =
                      Mc_models.Gbm.fold_path gbm ~t_end:maturity ~steps
                        ~init_acc:(false, gbm.s0)
                        ~f:(fun (already_hit, _prev_s) ~step_idx:_ ~t:_ s ->
                          (already_hit || breached_at s, s))
                        rng
                    in
                    let active =
                      if is_knock_out then not hit else hit
                    in
                    let pv =
                      if active then
                        disc *. payoff_of_kind ~kind ~spot:s_t ~strike
                      else 0.0
                    in
                    loop (i + 1) rng' (welford_add w pv)
                in
                loop 0 rng welford_empty))

let price_european_heston ~kind ~(params : Mc_models.heston_params) ~strike
    ~rate ~maturity ~steps ~paths rng =
  if not (is_finite strike && strike > 0.0) then
    Error "strike must be finite and > 0"
  else if not (is_finite rate) then Error "rate must be finite"
  else if not (is_finite maturity && maturity > 0.0) then
    Error "maturity must be finite and > 0"
  else
    match validate_mc_counts ~paths ~steps with
    | Error e -> Error e
    | Ok () ->
        let disc = exp (-.rate *. maturity) in
        let rec loop i rng w =
          if i = paths then Ok (result_of_welford w, rng)
          else
            let last_pt, rng' =
              Mc_models.Heston.fold_path params ~t_end:maturity ~steps
                ~init_acc:{ Mc_models.spot = params.s0; var_ = params.v0 }
                ~f:(fun _acc ~step_idx:_ ~t:_ pt -> pt)
                rng
            in
            let pv = disc *. payoff_of_kind ~kind ~spot:last_pt.spot ~strike in
            loop (i + 1) rng' (welford_add w pv)
        in
        loop 0 rng welford_empty

let price_european_merton ~kind ~(params : Mc_models.merton_params) ~strike
    ~rate ~maturity ~steps ~paths rng =
  if not (is_finite strike && strike > 0.0) then
    Error "strike must be finite and > 0"
  else if not (is_finite rate) then Error "rate must be finite"
  else if not (is_finite maturity && maturity > 0.0) then
    Error "maturity must be finite and > 0"
  else
    match validate_mc_counts ~paths ~steps with
    | Error e -> Error e
    | Ok () ->
        let disc = exp (-.rate *. maturity) in
        let rec loop i rng w =
          if i = paths then Ok (result_of_welford w, rng)
          else
            let s_t, rng' =
              Mc_models.Merton.fold_path params ~t_end:maturity ~steps
                ~init_acc:params.s0
                ~f:(fun _acc ~step_idx:_ ~t:_ s -> s)
                rng
            in
            let pv = disc *. payoff_of_kind ~kind ~spot:s_t ~strike in
            loop (i + 1) rng' (welford_add w pv)
        in
        loop 0 rng welford_empty

let fd_greeks_gbm ~kind ~spot ~strike ~rate ~div ~vol ~maturity ~paths ~seed =
  match validate_market ~spot ~strike ~rate ~div ~vol ~maturity with
  | Error e -> Error e
  | Ok () -> (
      if paths <= 0 then Error "paths must be > 0"
      else
        let eval ~s ~r ~v ~t_mat =
          match
            price_european_gbm ~kind ~spot:s ~strike ~rate:r ~div ~vol:v
              ~maturity:t_mat ~paths ~antithetic:true (Mc_rng.make seed)
          with
          | Ok (res, _) -> Ok res.estimate
          | Error e -> Error e
        in
        let h_s = max 1e-3 (0.01 *. spot) in
        let h_v = max 1e-4 (0.01 *. max vol 0.05) in
        let h_r = 1e-4 in
        let h_t = min (0.25 *. maturity) (max 1e-4 (0.01 *. maturity)) in
        let ( let* ) = Result.bind in
        let* p0 = eval ~s:spot ~r:rate ~v:vol ~t_mat:maturity in
        let* p_s_up = eval ~s:(spot +. h_s) ~r:rate ~v:vol ~t_mat:maturity in
        let* p_s_dn =
          let s_dn = max 1e-6 (spot -. h_s) in
          eval ~s:s_dn ~r:rate ~v:vol ~t_mat:maturity
        in
        let delta = (p_s_up -. p_s_dn) /. (2.0 *. h_s) in
        let gamma = (p_s_up -. (2.0 *. p0) +. p_s_dn) /. (h_s *. h_s) in
        let* p_v_up = eval ~s:spot ~r:rate ~v:(vol +. h_v) ~t_mat:maturity in
        let* p_v_dn =
          let v_dn = max 1e-6 (vol -. h_v) in
          eval ~s:spot ~r:rate ~v:v_dn ~t_mat:maturity
        in
        let vega = (p_v_up -. p_v_dn) /. (2.0 *. h_v) in
        let* p_r_up = eval ~s:spot ~r:(rate +. h_r) ~v:vol ~t_mat:maturity in
        let* p_r_dn = eval ~s:spot ~r:(rate -. h_r) ~v:vol ~t_mat:maturity in
        let rho = (p_r_up -. p_r_dn) /. (2.0 *. h_r) in
        let* p_t_up = eval ~s:spot ~r:rate ~v:vol ~t_mat:(maturity +. h_t) in
        let* p_t_dn = eval ~s:spot ~r:rate ~v:vol ~t_mat:(maturity -. h_t) in
        let dv_dt = (p_t_up -. p_t_dn) /. (2.0 *. h_t) in
        Ok { delta; gamma; vega; theta = -.dv_dt; rho })
