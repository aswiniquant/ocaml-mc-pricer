(** Analytical benchmarks, Monte Carlo derivatives pricing, variance reduction,
    and Greeks for stochastic equity models. *)

type option_kind = Call | Put

type barrier_kind =
  | Up_and_out
  | Down_and_out
  | Up_and_in
  | Down_and_in

type greeks = {
  delta : float;
  gamma : float;
  vega : float;  (** Sensitivity per 1.0 unit change in volatility (dV / d_sigma). *)
  theta : float; (** Annualized time decay in units per year (-dV / dT). *)
  rho : float;   (** Sensitivity per 1.0 unit change in risk-free rate (dV / dr). *)
}

type mc_result = {
  estimate : float;
  std_error : float;
  ci_95_half_width : float;
}

(** Closed-form Black-Scholes European option price under constant drift (r - q)
    and volatility [vol]. *)
val bs_price :
  kind:option_kind ->
  spot:float ->
  strike:float ->
  rate:float ->
  div:float ->
  vol:float ->
  maturity:float ->
  float

(** Closed-form Black-Scholes European Greeks. [theta] is reported per year
    (-dV / dT), [vega] per 1.0 vol unit, and [rho] per 1.0 rate unit. *)
val bs_greeks :
  kind:option_kind ->
  spot:float ->
  strike:float ->
  rate:float ->
  div:float ->
  vol:float ->
  maturity:float ->
  greeks

(** Implied Black-Scholes volatility solver using Newton-Raphson with bisection
    fallback on bracket [1e-6, 5.0]. *)
val implied_vol_bs :
  kind:option_kind ->
  target_price:float ->
  spot:float ->
  strike:float ->
  rate:float ->
  div:float ->
  maturity:float ->
  (float, string) result

(** Monte Carlo European option pricer under GBM.
    When [antithetic = true], draws antithetic normal pairs and computes
    standard error from pair averages across [paths / 2] (or ceil) pairs. *)
val price_european_gbm :
  kind:option_kind ->
  spot:float ->
  strike:float ->
  rate:float ->
  div:float ->
  vol:float ->
  maturity:float ->
  paths:int ->
  antithetic:bool ->
  Mc_rng.t ->
  (mc_result * Mc_rng.t, string) result

(** Control-variate European GBM pricer using discounted terminal spot
    [exp(-r * T) * S_T] whose exact expectation under risk-neutral drift [r - q]
    is [spot * exp(-q * T)]. *)
val price_european_gbm_cv :
  kind:option_kind ->
  spot:float ->
  strike:float ->
  rate:float ->
  div:float ->
  vol:float ->
  maturity:float ->
  paths:int ->
  Mc_rng.t ->
  (mc_result * Mc_rng.t, string) result

(** Discrete-monitored arithmetic Asian option pricer under GBM.
    Averages post-step spot prices [S_{t_1}, ..., S_{t_N}] over [steps] equal
    intervals on [(0, maturity]], excluding initial spot [S_0]. *)
val price_asian_gbm :
  kind:option_kind ->
  spot:float ->
  strike:float ->
  rate:float ->
  div:float ->
  vol:float ->
  maturity:float ->
  steps:int ->
  paths:int ->
  antithetic:bool ->
  Mc_rng.t ->
  (mc_result * Mc_rng.t, string) result

(** Discrete-monitored barrier option pricer under GBM.
    Monitors post-step spot prices [S_{t_1}, ..., S_{t_N}] across [steps] steps:
    up-barriers trigger when [S_{t_k} >= barrier], down-barriers when
    [S_{t_k} <= barrier]. *)
val price_barrier_gbm :
  kind:option_kind ->
  barrier_kind:barrier_kind ->
  spot:float ->
  strike:float ->
  barrier:float ->
  rate:float ->
  div:float ->
  vol:float ->
  maturity:float ->
  steps:int ->
  paths:int ->
  Mc_rng.t ->
  (mc_result * Mc_rng.t, string) result

(** Monte Carlo European option pricer under Heston stochastic volatility. *)
val price_european_heston :
  kind:option_kind ->
  params:Mc_models.heston_params ->
  strike:float ->
  rate:float ->
  maturity:float ->
  steps:int ->
  paths:int ->
  Mc_rng.t ->
  (mc_result * Mc_rng.t, string) result

(** Monte Carlo European option pricer under Merton jump-diffusion. *)
val price_european_merton :
  kind:option_kind ->
  params:Mc_models.merton_params ->
  strike:float ->
  rate:float ->
  maturity:float ->
  steps:int ->
  paths:int ->
  Mc_rng.t ->
  (mc_result * Mc_rng.t, string) result

(** Central finite-difference Greeks for European GBM using common random
    numbers across bumped runs. *)
val fd_greeks_gbm :
  kind:option_kind ->
  spot:float ->
  strike:float ->
  rate:float ->
  div:float ->
  vol:float ->
  maturity:float ->
  paths:int ->
  seed:int64 ->
  (greeks, string) result

(** Closed-form price of a discrete-monitored geometric Asian option under GBM. *)
val geometric_asian_bs_price :
  kind:option_kind ->
  spot:float ->
  strike:float ->
  rate:float ->
  div:float ->
  vol:float ->
  maturity:float ->
  steps:int ->
  float

(** Control-variate arithmetic Asian pricer under GBM using the discounted
    geometric Asian payoff as control variate. When [split_sample = true] and
    [paths >= 4], [beta] is estimated on the first half of paths and evaluated
    out-of-sample on the second half. *)
val price_asian_gbm_cv :
  kind:option_kind ->
  spot:float ->
  strike:float ->
  rate:float ->
  div:float ->
  vol:float ->
  maturity:float ->
  steps:int ->
  paths:int ->
  split_sample:bool ->
  Mc_rng.t ->
  (mc_result * Mc_rng.t, string) result

(** Pathwise (IPA) sensitivities for a European option under GBM. *)
val ipa_greeks_gbm :
  kind:option_kind ->
  spot:float ->
  strike:float ->
  rate:float ->
  div:float ->
  vol:float ->
  maturity:float ->
  paths:int ->
  Mc_rng.t ->
  (greeks * Mc_rng.t, string) result

(** Likelihood Ratio Method (LRM) sensitivities for a European option under GBM. *)
val lrm_greeks_gbm :
  kind:option_kind ->
  spot:float ->
  strike:float ->
  rate:float ->
  div:float ->
  vol:float ->
  maturity:float ->
  paths:int ->
  Mc_rng.t ->
  (greeks * Mc_rng.t, string) result

(** Antithetic and/or control-variate Pathwise (IPA) Greeks under GBM. *)
val ipa_greeks_gbm_vr :
  kind:option_kind ->
  spot:float ->
  strike:float ->
  rate:float ->
  div:float ->
  vol:float ->
  maturity:float ->
  paths:int ->
  antithetic:bool ->
  use_cv:bool ->
  Mc_rng.t ->
  (greeks * Mc_rng.t, string) result

(** Quasi-Monte Carlo European option pricer under GBM using 1D Sobol sequence
    with optional deterministic Cranley-Patterson shift. *)
val price_european_gbm_sobol :
  kind:option_kind ->
  spot:float ->
  strike:float ->
  rate:float ->
  div:float ->
  vol:float ->
  maturity:float ->
  paths:int ->
  shift_seed:int64 option ->
  (mc_result, string) result

(** OCaml 5 Domain-sharded Monte Carlo execution with deterministic per-shard
    RNG seeds and parallel Welford variance merging. *)
module Parallel : sig
  val run_shards :
    domains:int ->
    total_paths:int ->
    base_seed:int64 ->
    shard_eval:(int -> Mc_rng.t -> (mc_result, string) result) ->
    (mc_result, string) result
end

(** Multi-dimensional Sobol QMC arithmetic Asian option pricer under GBM using
    up to 8 Sobol dimensions and optional Cranley-Patterson shift. *)
val price_asian_gbm_sobol :
  kind:option_kind ->
  spot:float ->
  strike:float ->
  rate:float ->
  div:float ->
  vol:float ->
  maturity:float ->
  steps:int ->
  paths:int ->
  shift_seed:int64 option ->
  (mc_result, string) result

(** Brownian-bridge Asian option pricer under GBM with Sobol QMC on the
    leading variance dimensions (up to 8) and optional antithetic shift pairing. *)
val price_asian_gbm_sobol_bb :
  kind:option_kind ->
  spot:float ->
  strike:float ->
  rate:float ->
  div:float ->
  vol:float ->
  maturity:float ->
  steps:int ->
  paths:int ->
  antithetic:bool ->
  shift_seed:int64 option ->
  (mc_result, string) result
