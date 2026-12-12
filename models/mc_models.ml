type gbm_params = {
  s0 : float;
  mu : float;
  sigma : float;
}

type heston_params = {
  s0 : float;
  v0 : float;
  mu : float;
  kappa : float;
  theta : float;
  xi : float;
  rho : float;
}

type merton_params = {
  s0 : float;
  mu : float;
  sigma : float;
  lambda : float;
  mu_j : float;
  sigma_j : float;
}

type heston_point = {
  spot : float;
  var_ : float;
}

let is_finite x =
  match classify_float x with
  | FP_normal | FP_subnormal | FP_zero -> true
  | FP_infinite | FP_nan -> false

let make_gbm ~s0 ~mu ~sigma =
  if not (is_finite s0 && s0 > 0.0) then Error "GBM s0 must be finite and > 0"
  else if not (is_finite mu) then Error "GBM mu must be finite"
  else if not (is_finite sigma && sigma >= 0.0) then
    Error "GBM sigma must be finite and >= 0"
  else Ok { s0; mu; sigma }

let make_heston ~s0 ~v0 ~mu ~kappa ~theta ~xi ~rho =
  if not (is_finite s0 && s0 > 0.0) then Error "Heston s0 must be finite and > 0"
  else if not (is_finite v0 && v0 >= 0.0) then
    Error "Heston v0 must be finite and >= 0"
  else if not (is_finite mu) then Error "Heston mu must be finite"
  else if not (is_finite kappa && kappa > 0.0) then
    Error "Heston kappa must be finite and > 0"
  else if not (is_finite theta && theta >= 0.0) then
    Error "Heston theta must be finite and >= 0"
  else if not (is_finite xi && xi >= 0.0) then
    Error "Heston xi must be finite and >= 0"
  else if not (is_finite rho && rho >= -1.0 && rho <= 1.0) then
    Error "Heston rho must be finite and in [-1.0, 1.0]"
  else Ok { s0; v0; mu; kappa; theta; xi; rho }

let make_merton ~s0 ~mu ~sigma ~lambda ~mu_j ~sigma_j =
  if not (is_finite s0 && s0 > 0.0) then Error "Merton s0 must be finite and > 0"
  else if not (is_finite mu) then Error "Merton mu must be finite"
  else if not (is_finite sigma && sigma >= 0.0) then
    Error "Merton sigma must be finite and >= 0"
  else if not (is_finite lambda && lambda >= 0.0) then
    Error "Merton lambda must be finite and >= 0"
  else if not (is_finite mu_j) then Error "Merton mu_j must be finite"
  else if not (is_finite sigma_j && sigma_j >= 0.0) then
    Error "Merton sigma_j must be finite and >= 0"
  else Ok { s0; mu; sigma; lambda; mu_j; sigma_j }

module type PROCESS = sig
  type params
  type state
  type point

  val initial_state : params -> state
  val point_of_state : state -> point

  val step :
    params -> dt:float -> state -> Mc_rng.t -> state * point * Mc_rng.t

  val fold_path :
    params ->
    t_end:float ->
    steps:int ->
    init_acc:'acc ->
    f:('acc -> step_idx:int -> t:float -> point -> 'acc) ->
    Mc_rng.t ->
    'acc * Mc_rng.t

  val simulate_path :
    params -> t_end:float -> steps:int -> Mc_rng.t -> point array * Mc_rng.t
end

module type STEP_SPEC = sig
  type params
  type state
  type point

  val initial_state : params -> state
  val point_of_state : state -> point
  val step : params -> dt:float -> state -> Mc_rng.t -> state * point * Mc_rng.t
end

module Make_process (Spec : STEP_SPEC) :
  PROCESS
    with type params = Spec.params
     and type state = Spec.state
     and type point = Spec.point = struct
  type params = Spec.params
  type state = Spec.state
  type point = Spec.point

  let initial_state = Spec.initial_state
  let point_of_state = Spec.point_of_state
  let step = Spec.step

  let validate_horizon ~t_end ~steps =
    if not (is_finite t_end && t_end > 0.0) then
      invalid_arg "Mc_models.fold_path/simulate_path: t_end must be finite and > 0";
    if steps <= 0 then
      invalid_arg "Mc_models.fold_path/simulate_path: steps must be > 0"

  let fold_path params ~t_end ~steps ~init_acc ~f rng =
    validate_horizon ~t_end ~steps;
    let dt = t_end /. float_of_int steps in
    let rec loop idx t st acc rng =
      if idx > steps then (acc, rng)
      else
        let st', pt, rng' = Spec.step params ~dt st rng in
        let acc' = f acc ~step_idx:idx ~t pt in
        loop (idx + 1) (t +. dt) st' acc' rng'
    in
    let st0 = Spec.initial_state params in
    loop 1 dt st0 init_acc rng

  let simulate_path params ~t_end ~steps rng =
    validate_horizon ~t_end ~steps;
    let dt = t_end /. float_of_int steps in
    let st0 = Spec.initial_state params in
    let arr = Array.make (steps + 1) (Spec.point_of_state st0) in
    let rec loop idx t st rng =
      if idx > steps then (arr, rng)
      else
        let st', pt, rng' = Spec.step params ~dt st rng in
        arr.(idx) <- pt;
        loop (idx + 1) (t +. dt) st' rng'
    in
    loop 1 dt st0 rng
end

module Gbm = Make_process (struct
  type params = gbm_params
  type state = float
  type point = float

  let initial_state (p : params) = p.s0
  let point_of_state s = s

  let step (p : params) ~dt s rng =
    let z, rng' = Mc_rng.normal rng in
    let sqrt_dt = sqrt dt in
    let drift = (p.mu -. (0.5 *. p.sigma *. p.sigma)) *. dt in
    let diff = p.sigma *. sqrt_dt *. z in
    let s' = s *. exp (drift +. diff) in
    (s', s', rng')
end)

module Heston = Make_process (struct
  type params = heston_params
  type state = heston_point
  type point = heston_point

  let initial_state (p : params) = { spot = p.s0; var_ = p.v0 }
  let point_of_state st = st

  let step (p : params) ~dt st rng =
    let z1, rng1 = Mc_rng.normal rng in
    let z2, rng2 = Mc_rng.normal rng1 in
    let rho_comp = sqrt (max 0.0 (1.0 -. (p.rho *. p.rho))) in
    let zv = (p.rho *. z1) +. (rho_comp *. z2) in
    let v_pos = max 0.0 st.var_ in
    let sqrt_v_dt = sqrt (v_pos *. dt) in
    let v_next =
      st.var_
      +. (p.kappa *. (p.theta -. v_pos) *. dt)
      +. (p.xi *. sqrt_v_dt *. zv)
    in
    let s_next =
      st.spot
      *. exp (((p.mu -. (0.5 *. v_pos)) *. dt) +. (sqrt_v_dt *. z1))
    in
    let next_pt = { spot = s_next; var_ = v_next } in
    (next_pt, next_pt, rng2)
end)

module Merton = Make_process (struct
  type params = merton_params
  type state = float
  type point = float

  let initial_state (p : params) = p.s0
  let point_of_state s = s

  let sample_poisson ~mean rng =
    if mean <= 0.0 then (0, rng)
    else
      let l = exp (-.mean) in
      let rec loop k prod rng =
        let u, rng' = Mc_rng.uniform_01 rng in
        let prod' = prod *. u in
        if prod' <= l then (k, rng') else loop (k + 1) prod' rng'
      in
      loop 0 1.0 rng

  let rec sum_normal_jumps ~k ~mu_j ~sigma_j acc rng =
    if k <= 0 then (acc, rng)
    else
      let z, rng' = Mc_rng.normal rng in
      let j = mu_j +. (sigma_j *. z) in
      sum_normal_jumps ~k:(k - 1) ~mu_j ~sigma_j (acc +. j) rng'

  let step (p : params) ~dt s rng =
    let z, rng1 = Mc_rng.normal rng in
    let k_jumps, rng2 = sample_poisson ~mean:(p.lambda *. dt) rng1 in
    let total_log_jump, rng3 =
      sum_normal_jumps ~k:k_jumps ~mu_j:p.mu_j ~sigma_j:p.sigma_j 0.0 rng2
    in
    let k_bar = exp (p.mu_j +. (0.5 *. p.sigma_j *. p.sigma_j)) -. 1.0 in
    let sqrt_dt = sqrt dt in
    let drift =
      (p.mu -. (0.5 *. p.sigma *. p.sigma) -. (p.lambda *. k_bar)) *. dt
    in
    let diff = p.sigma *. sqrt_dt *. z in
    let s' = s *. exp (drift +. diff +. total_log_jump) in
    (s', s', rng3)
end)
