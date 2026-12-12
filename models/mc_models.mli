(** Stochastic process models and zero-allocation path runners for Monte Carlo pricing. *)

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

val make_gbm : s0:float -> mu:float -> sigma:float -> (gbm_params, string) result

val make_heston :
  s0:float ->
  v0:float ->
  mu:float ->
  kappa:float ->
  theta:float ->
  xi:float ->
  rho:float ->
  (heston_params, string) result

val make_merton :
  s0:float ->
  mu:float ->
  sigma:float ->
  lambda:float ->
  mu_j:float ->
  sigma_j:float ->
  (merton_params, string) result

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

module Gbm : PROCESS with type params = gbm_params and type state = float and type point = float

module Heston :
  PROCESS
    with type params = heston_params
     and type state = heston_point
     and type point = heston_point

module Merton :
  PROCESS with type params = merton_params and type state = float and type point = float
