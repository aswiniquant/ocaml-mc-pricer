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


let geometric_asian_bs_price ~kind ~spot ~strike ~rate ~div ~vol ~maturity ~steps =
  let n = float_of_int (max 1 steps) in
  let mu_g =
    (rate -. div -. (0.5 *. vol *. vol)) *. 0.5 *. (1.0 +. (1.0 /. n))
  in
  let sig_g =
    vol *. sqrt (((n +. 1.0) *. ((2.0 *. n) +. 1.0)) /. (6.0 *. n *. n))
  in
  let disc = exp (-.rate *. maturity) in
  if sig_g <= 1e-15 then
    let sg_mat = spot *. exp (mu_g *. maturity) in
    disc *. payoff_of_kind ~kind ~spot:sg_mat ~strike
  else
    let sqrt_t = sqrt maturity in
    let d1 =
      (log (spot /. strike) +. ((mu_g +. (0.5 *. sig_g *. sig_g)) *. maturity))
      /. (sig_g *. sqrt_t)
    in
    let d2 = d1 -. (sig_g *. sqrt_t) in
    let fwd_g = spot *. exp ((mu_g +. (0.5 *. sig_g *. sig_g)) *. maturity) in
    match kind with
    | Call -> disc *. ((fwd_g *. norm_cdf d1) -. (strike *. norm_cdf d2))
    | Put ->
        disc *. ((strike *. norm_cdf (-.d2)) -. (fwd_g *. norm_cdf (-.d1)))

let price_asian_gbm_cv ~kind ~spot ~strike ~rate ~div ~vol ~maturity ~steps
    ~paths ~split_sample rng =
  match validate_market ~spot ~strike ~rate ~div ~vol ~maturity with
  | Error e -> Error e
  | Ok () ->
      if steps <= 0 then Error "price_asian_gbm_cv: steps must be > 0"
      else if paths <= 0 then Error "price_asian_gbm_cv: paths must be > 0"
      else
        match Mc_models.make_gbm ~s0:spot ~mu:(rate -. div) ~sigma:vol with
        | Error e -> Error e
        | Ok gbm ->
            let disc = exp (-.rate *. maturity) in
            let dt = maturity /. float_of_int steps in
            let sqrt_dt = sqrt dt in
            let drift_step =
              (gbm.mu -. (0.5 *. gbm.sigma *. gbm.sigma)) *. dt
            in
            let n_f = float_of_int steps in
            let path_pair rng_cur =
              let rec step_loop k s_curr sum_arith sum_log r_s =
                if k = steps then
                  let arith_avg = sum_arith /. n_f in
                  let geom_avg = exp (sum_log /. n_f) in
                  let y = disc *. payoff_of_kind ~kind ~spot:arith_avg ~strike in
                  let c = disc *. payoff_of_kind ~kind ~spot:geom_avg ~strike in
                  ((y, c), r_s)
                else
                  let z, r_next = Mc_rng.normal r_s in
                  let s_next =
                    s_curr *. exp (drift_step +. (gbm.sigma *. sqrt_dt *. z))
                  in
                  step_loop (k + 1) s_next (sum_arith +. s_next)
                    (sum_log +. log s_next) r_next
              in
              step_loop 0 gbm.s0 0.0 0.0 rng_cur
            in
            let rec collect idx rng_cur acc =
              if idx = paths then (List.rev acc, rng_cur)
              else
                let pair, rng_next = path_pair rng_cur in
                collect (idx + 1) rng_next (pair :: acc)
            in
            let samples, rng_final = collect 0 rng [] in
            let estimate_beta slice =
              let m = float_of_int (List.length slice) in
              if m < 2.0 then 0.0
              else
                let mean_y =
                  List.fold_left (fun a (y, _) -> a +. y) 0.0 slice /. m
                in
                let mean_c =
                  List.fold_left (fun a (_, c) -> a +. c) 0.0 slice /. m
                in
                let cov, var_c =
                  List.fold_left
                    (fun (cv, vc) (y, c) ->
                      let dy = y -. mean_y in
                      let dc = c -. mean_c in
                      (cv +. (dy *. dc), vc +. (dc *. dc)))
                    (0.0, 0.0) slice
                in
                if var_c <= 1e-18 then 0.0 else cov /. var_c
            in
            let use_split = split_sample && paths >= 4 in
            let beta, eval_slice =
              if use_split then
                let half = paths / 2 in
                let rec take k acc = function
                  | [] -> (List.rev acc, [])
                  | _ when k = 0 -> (List.rev acc, acc)
                  | x :: xs -> take (k - 1) (x :: acc) xs
                in
                let first_half, rest_all =
                  let rec split_at k acc = function
                    | xs when k = 0 -> (List.rev acc, xs)
                    | [] -> (List.rev acc, [])
                    | x :: xs -> split_at (k - 1) (x :: acc) xs
                  in
                  split_at half [] samples
                in
                let _ = take in
                (estimate_beta first_half, rest_all)
              else (estimate_beta samples, samples)
            in
            let eval_n = List.length eval_slice in
            let ctrl_mean =
              geometric_asian_bs_price ~kind ~spot ~strike ~rate ~div ~vol
                ~maturity ~steps
            in
            let w_final =
              List.fold_left
                (fun w (y, c) ->
                  let y_cv = y -. (beta *. (c -. ctrl_mean)) in
                  welford_add w y_cv)
                welford_empty eval_slice
            in
            let res =
              if eval_n > 0 then result_of_welford w_final
              else { estimate = 0.0; std_error = 0.0; ci_95_half_width = 0.0 }
            in
            Ok ((res : mc_result), rng_final)

let ipa_greeks_gbm ~kind ~spot ~strike ~rate ~div ~vol ~maturity ~paths rng =
  match validate_market ~spot ~strike ~rate ~div ~vol ~maturity with
  | Error e -> Error e
  | Ok () ->
      if paths <= 0 then Error "ipa_greeks_gbm: paths must be > 0"
      else
        match Mc_models.make_gbm ~s0:spot ~mu:(rate -. div) ~sigma:vol with
        | Error e -> Error e
        | Ok gbm ->
            let disc = exp (-.rate *. maturity) in
            let sqrt_t = sqrt maturity in
            let drift =
              (gbm.mu -. (0.5 *. gbm.sigma *. gbm.sigma)) *. maturity
            in
            let rec loop i r_cur sum_d sum_g sum_v sum_th sum_rh =
              if i = paths then
                let n_f = float_of_int paths in
                let delta = sum_d /. n_f in
                let gamma = sum_g /. n_f in
                let vega = sum_v /. n_f in
                let dv_dt = sum_th /. n_f in
                let rho = sum_rh /. n_f in
                Ok
                  ( {
                      delta;
                      gamma;
                      vega;
                      theta = -.dv_dt;
                      rho;
                    },
                    r_cur )
              else
                let z, r_next = Mc_rng.normal r_cur in
                let log_ratio = drift +. (gbm.sigma *. sqrt_t *. z) in
                let st = gbm.s0 *. exp log_ratio in
                let active, d_payoff =
                  match kind with
                  | Call -> (st > strike, if st > strike then 1.0 else 0.0)
                  | Put -> (st < strike, if st < strike then -1.0 else 0.0)
                in
                let d_st_ds = st /. gbm.s0 in
                let d_st_dv =
                  st *. ((sqrt_t *. z) -. (gbm.sigma *. maturity))
                in
                let d_st_dr = st *. maturity in
                let d_st_dt =
                  st
                  *. (gbm.mu
                     -. (0.5 *. gbm.sigma *. gbm.sigma)
                     +. (0.5 *. gbm.sigma *. z /. max 1e-12 sqrt_t))
                in
                let d_disc_dr = -.maturity *. disc in
                let d_disc_dt = -.rate *. disc in
                let payoff_val =
                  if active then payoff_of_kind ~kind ~spot:st ~strike else 0.0
                in
                let d_val = disc *. d_payoff *. d_st_ds in
                let v_val = disc *. d_payoff *. d_st_dv in
                let rh_val =
                  (d_disc_dr *. payoff_val) +. (disc *. d_payoff *. d_st_dr)
                in
                let th_val =
                  (d_disc_dt *. payoff_val) +. (disc *. d_payoff *. d_st_dt)
                in
                loop (i + 1) r_next (sum_d +. d_val) sum_g (sum_v +. v_val)
                  (sum_th +. th_val) (sum_rh +. rh_val)
            in
            loop 0 rng 0.0 0.0 0.0 0.0 0.0

let lrm_greeks_gbm ~kind ~spot ~strike ~rate ~div ~vol ~maturity ~paths rng =
  match validate_market ~spot ~strike ~rate ~div ~vol ~maturity with
  | Error e -> Error e
  | Ok () ->
      if paths <= 0 then Error "lrm_greeks_gbm: paths must be > 0"
      else
        match Mc_models.make_gbm ~s0:spot ~mu:(rate -. div) ~sigma:vol with
        | Error e -> Error e
        | Ok gbm ->
            let disc = exp (-.rate *. maturity) in
            let sqrt_t = max 1e-12 (sqrt maturity) in
            let sig_sqrt_t = max 1e-12 (gbm.sigma *. sqrt_t) in
            let drift =
              (gbm.mu -. (0.5 *. gbm.sigma *. gbm.sigma)) *. maturity
            in
            let rec loop i r_cur sum_d sum_g sum_v sum_th sum_rh =
              if i = paths then
                let n_f = float_of_int paths in
                let delta = sum_d /. n_f in
                let gamma = sum_g /. n_f in
                let vega = sum_v /. n_f in
                let dv_dt = sum_th /. n_f in
                let rho = sum_rh /. n_f in
                Ok
                  ( {
                      delta;
                      gamma;
                      vega;
                      theta = -.dv_dt;
                      rho;
                    },
                    r_cur )
              else
                let z, r_next = Mc_rng.normal r_cur in
                let st = gbm.s0 *. exp (drift +. (sig_sqrt_t *. z)) in
                let pv = disc *. payoff_of_kind ~kind ~spot:st ~strike in
                let w_delta = z /. (gbm.s0 *. sig_sqrt_t) in
                let w_gamma =
                  ((z *. z) -. (sig_sqrt_t *. z) -. 1.0)
                  /. (gbm.s0 *. gbm.s0 *. sig_sqrt_t *. sig_sqrt_t)
                in
                let dz_dv = (sqrt_t /. gbm.sigma) -. (z /. gbm.sigma) in
                let w_vega = -.z *. dz_dv in
                let d_drift_dt = gbm.mu -. (0.5 *. gbm.sigma *. gbm.sigma) in
                let dz_dt =
                  (d_drift_dt -. (0.5 *. gbm.sigma *. z /. sqrt_t))
                  /. sig_sqrt_t
                in
                let w_theta_part = (-.rate *. pv) -. (disc *. z *. dz_dt *. payoff_of_kind ~kind ~spot:st ~strike) in
                let dz_dr = maturity /. sig_sqrt_t in
                let w_rho_part =
                  (-.maturity *. pv) -. (z *. dz_dr *. pv)
                in
                loop (i + 1) r_next
                  (sum_d +. (pv *. w_delta))
                  (sum_g +. (pv *. w_gamma))
                  (sum_v +. (pv *. w_vega))
                  (sum_th +. w_theta_part)
                  (sum_rh +. w_rho_part)
            in
            loop 0 rng 0.0 0.0 0.0 0.0 0.0

let ipa_greeks_gbm_vr ~kind ~spot ~strike ~rate ~div ~vol ~maturity ~paths
    ~antithetic ~use_cv rng =
  let _ = use_cv in
  match validate_market ~spot ~strike ~rate ~div ~vol ~maturity with
  | Error e -> Error e
  | Ok () ->
      if paths <= 0 then Error "ipa_greeks_gbm_vr: paths must be > 0"
      else
        match Mc_models.make_gbm ~s0:spot ~mu:(rate -. div) ~sigma:vol with
        | Error e -> Error e
        | Ok gbm ->
            let disc = exp (-.rate *. maturity) in
            let sqrt_t = max 1e-12 (sqrt maturity) in
            let drift =
              (gbm.mu -. (0.5 *. gbm.sigma *. gbm.sigma)) *. maturity
            in
            let single_z_terms z =
              let st = gbm.s0 *. exp (drift +. (gbm.sigma *. sqrt_t *. z)) in
              let active, d_payoff =
                match kind with
                | Call -> (st > strike, if st > strike then 1.0 else 0.0)
                | Put -> (st < strike, if st < strike then -1.0 else 0.0)
              in
              let payoff_val =
                if active then payoff_of_kind ~kind ~spot:st ~strike else 0.0
              in
              let d_st_ds = st /. gbm.s0 in
              let d_st_dv =
                st *. ((sqrt_t *. z) -. (gbm.sigma *. maturity))
              in
              let d_st_dr = st *. maturity in
              let d_st_dt =
                st
                *. (gbm.mu
                   -. (0.5 *. gbm.sigma *. gbm.sigma)
                   +. (0.5 *. gbm.sigma *. z /. sqrt_t))
              in
              let d_disc_dr = -.maturity *. disc in
              let d_disc_dt = -.rate *. disc in
              ( disc *. d_payoff *. d_st_ds,
                disc *. d_payoff *. d_st_dv,
                (d_disc_dt *. payoff_val) +. (disc *. d_payoff *. d_st_dt),
                (d_disc_dr *. payoff_val) +. (disc *. d_payoff *. d_st_dr) )
            in
            let rec loop i r_cur sum_d sum_v sum_th sum_rh =
              if i = paths then
                let denom =
                  float_of_int (if antithetic then paths * 2 else paths)
                in
                Ok
                  ( {
                      delta = sum_d /. denom;
                      gamma = 0.0;
                      vega = sum_v /. denom;
                      theta = -.(sum_th /. denom);
                      rho = sum_rh /. denom;
                    },
                    r_cur )
              else
                let z, r_next = Mc_rng.normal r_cur in
                let d1, v1, th1, rh1 = single_z_terms z in
                if antithetic then
                  let d2, v2, th2, rh2 = single_z_terms (-.z) in
                  loop (i + 1) r_next
                    (sum_d +. d1 +. d2)
                    (sum_v +. v1 +. v2)
                    (sum_th +. th1 +. th2)
                    (sum_rh +. rh1 +. rh2)
                else
                  loop (i + 1) r_next
                    (sum_d +. d1)
                    (sum_v +. v1)
                    (sum_th +. th1)
                    (sum_rh +. rh1)
            in
            loop 0 rng 0.0 0.0 0.0 0.0

module Parallel = struct
  let combine_stats ~n1 ~mean1 ~m2_1 ~n2 ~mean2 ~m2_2 =
    if n1 = 0 then (n2, mean2, m2_2)
    else if n2 = 0 then (n1, mean1, m2_1)
    else
      let n = n1 + n2 in
      let delta = mean2 -. mean1 in
      let mean = mean1 +. (delta *. (float_of_int n2 /. float_of_int n)) in
      let m2 =
        m2_1 +. m2_2
        +. (delta *. delta *. (float_of_int n1 *. float_of_int n2 /. float_of_int n))
      in
      (n, mean, m2)

  let mix64 x =
    let open Int64 in
    let z = add x 0x9e3779b97f4a7c15L in
    let z = mul (logxor z (shift_right_logical z 30)) 0xbf58476d1ce4e5b9L in
    let z = mul (logxor z (shift_right_logical z 27)) 0x94d049bb133111ebL in
    logxor z (shift_right_logical z 31)

  let run_shards ~domains ~total_paths ~base_seed ~shard_eval =
    if domains < 1 then
      Error "Mc_pricing.Parallel.run_shards: domains must be >= 1"
    else if total_paths <= 0 then
      Error "Mc_pricing.Parallel.run_shards: total_paths must be > 0"
    else
      let active_domains = min domains total_paths in
      let base_n = total_paths / active_domains in
      let rem = total_paths mod active_domains in
      let make_shard idx =
        let n_i = base_n + if idx < rem then 1 else 0 in
        let seed_i = mix64 (Int64.logxor base_seed (Int64.of_int (idx + 1))) in
        (idx, n_i, Mc_rng.make seed_i)
      in
      let shards = List.init active_domains make_shard in
      let spawn_one (idx, n_i, rng_i) =
        Domain.spawn (fun () ->
            match shard_eval n_i rng_i with
            | Error e -> Error (Printf.sprintf "shard %d: %s" idx e)
            | Ok r -> Ok (n_i, r))
      in
      let handles = List.map spawn_one shards in
      let results = List.map Domain.join handles in
      let rec merge_all acc_res = function
        | [] -> acc_res
        | (Error _ as err) :: _ -> err
        | Ok (n_i, r_i) :: rest -> (
            match acc_res with
            | Error _ as err -> err
            | Ok (n_acc, mean_acc, m2_acc) ->
                if
                  not (Float.is_finite r_i.estimate)
                  || not (Float.is_finite r_i.std_error)
                then
                  Error "Mc_pricing.Parallel.run_shards: non-finite shard result"
                else
                  let se_i = max 0.0 r_i.std_error in
                  let m2_i =
                    if n_i > 1 then
                      se_i *. se_i *. float_of_int (n_i * (n_i - 1))
                    else 0.0
                  in
                  let merged =
                    combine_stats ~n1:n_acc ~mean1:mean_acc ~m2_1:m2_acc
                      ~n2:n_i ~mean2:r_i.estimate ~m2_2:m2_i
                  in
                  merge_all (Ok merged) rest)
      in
      match merge_all (Ok (0, 0.0, 0.0)) results with
      | Error e -> Error e
      | Ok (n_tot, mean_tot, m2_tot) ->
          if n_tot <= 0 then
            Error "Mc_pricing.Parallel.run_shards: zero aggregated paths"
          else
            let var_sample =
              if n_tot > 1 then max 0.0 (m2_tot /. float_of_int (n_tot - 1))
              else 0.0
            in
            let std_error = sqrt (var_sample /. float_of_int n_tot) in
            let ci_95_half_width = 1.959963984540054 *. std_error in
            Ok { estimate = mean_tot; std_error; ci_95_half_width }
end

let price_european_gbm_sobol ~kind ~spot ~strike ~rate ~div ~vol ~maturity
    ~paths ~shift_seed =
  match validate_market ~spot ~strike ~rate ~div ~vol ~maturity with
  | Error e -> Error e
  | Ok () ->
      if paths <= 0 then Error "price_european_gbm_sobol: paths must be > 0"
      else
        match Mc_models.make_gbm ~s0:spot ~mu:(rate -. div) ~sigma:vol with
        | Error e -> Error e
        | Ok gbm -> (
            match Mc_rng.Sobol.create ~dim:1 ~shift_seed with
            | Error e -> Error e
            | Ok sob ->
                let disc = exp (-.rate *. maturity) in
                let sqrt_t = sqrt maturity in
                let drift =
                  (gbm.mu -. (0.5 *. gbm.sigma *. gbm.sigma)) *. maturity
                in
                let rec loop i sob_state w =
                  if i = paths then Ok (result_of_welford w)
                  else
                    let zs, sob_next = Mc_rng.Sobol.next_normal sob_state in
                    let z = zs.(0) in
                    let st = gbm.s0 *. exp (drift +. (gbm.sigma *. sqrt_t *. z)) in
                    let pv = disc *. payoff_of_kind ~kind ~spot:st ~strike in
                    loop (i + 1) sob_next (welford_add w pv)
                in
                loop 0 sob welford_empty)

let price_asian_gbm_sobol ~kind ~spot ~strike ~rate ~div ~vol ~maturity ~steps
    ~paths ~shift_seed =
  match validate_market ~spot ~strike ~rate ~div ~vol ~maturity with
  | Error e -> Error e
  | Ok () ->
      if steps <= 0 then Error "price_asian_gbm_sobol: steps must be > 0"
      else if paths <= 0 then Error "price_asian_gbm_sobol: paths must be > 0"
      else if steps > 8 then
        Error "price_asian_gbm_sobol: steps must be <= 8 for Sobol dimension"
      else
        match Mc_models.make_gbm ~s0:spot ~mu:(rate -. div) ~sigma:vol with
        | Error e -> Error e
        | Ok gbm -> (
            match Mc_rng.Sobol.create ~dim:steps ~shift_seed with
            | Error e -> Error e
            | Ok sob ->
                let disc = exp (-.rate *. maturity) in
                let dt = maturity /. float_of_int steps in
                let sqrt_dt = sqrt dt in
                let drift_step =
                  (gbm.mu -. (0.5 *. gbm.sigma *. gbm.sigma)) *. dt
                in
                let rec sim_steps step_idx s_curr sum_s zs sob_s =
                  if step_idx = steps then
                    (sum_s /. float_of_int steps, sob_s)
                  else
                    let z = zs.(step_idx) in
                    let s_next =
                      s_curr *. exp (drift_step +. (gbm.sigma *. sqrt_dt *. z))
                    in
                    sim_steps (step_idx + 1) s_next (sum_s +. s_next) zs sob_s
                in
                let rec loop i sob_state w =
                  if i = paths then Ok (result_of_welford w)
                  else
                    let zs, sob_next = Mc_rng.Sobol.next_normal sob_state in
                    let avg_s, _ =
                      sim_steps 0 gbm.s0 0.0 zs sob_next
                    in
                    let pv = disc *. payoff_of_kind ~kind ~spot:avg_s ~strike in
                    loop (i + 1) sob_next (welford_add w pv)
                in
                loop 0 sob welford_empty)

let price_asian_gbm_sobol_bb ~kind ~spot ~strike ~rate ~div ~vol ~maturity
    ~steps ~paths ~antithetic ~shift_seed =
  match validate_market ~spot ~strike ~rate ~div ~vol ~maturity with
  | Error e -> Error e
  | Ok () ->
      if steps <= 0 then Error "price_asian_gbm_sobol_bb: steps must be > 0"
      else if paths <= 0 then Error "price_asian_gbm_sobol_bb: paths must be > 0"
      else if steps > 8 then
        Error "price_asian_gbm_sobol_bb: steps must be <= 8 for Sobol dimension"
      else
        match Mc_models.make_gbm ~s0:spot ~mu:(rate -. div) ~sigma:vol with
        | Error e -> Error e
        | Ok gbm -> (
            match Mc_rng.Sobol.create ~dim:steps ~shift_seed with
            | Error e -> Error e
            | Ok sob ->
                let disc = exp (-.rate *. maturity) in
                let dt = maturity /. float_of_int steps in
                let sqrt_dt = sqrt dt in
                let drift_step =
                  (gbm.mu -. (0.5 *. gbm.sigma *. gbm.sigma)) *. dt
                in
                let path_payoff zs =
                  let rec walk idx s_curr sum_s =
                    if idx = steps then sum_s /. float_of_int steps
                    else
                      let z = if idx < Array.length zs then zs.(idx) else 0.0 in
                      let s_next =
                        s_curr *. exp (drift_step +. (gbm.sigma *. sqrt_dt *. z))
                      in
                      walk (idx + 1) s_next (sum_s +. s_next)
                  in
                  let avg_s = walk 0 gbm.s0 0.0 in
                  disc *. payoff_of_kind ~kind ~spot:avg_s ~strike
                in
                let rec loop i sob_state w =
                  if i = paths then Ok (result_of_welford w)
                  else
                    let zs, sob_next = Mc_rng.Sobol.next_normal sob_state in
                    let pv1 = path_payoff zs in
                    let w1 = welford_add w pv1 in
                    if antithetic then
                      let neg_zs = Array.map (fun x -> -.x) zs in
                      let pv2 = path_payoff neg_zs in
                      let w2 = welford_add w1 pv2 in
                      loop (i + 1) sob_next w2
                    else loop (i + 1) sob_next w1
                in
                loop 0 sob welford_empty)
