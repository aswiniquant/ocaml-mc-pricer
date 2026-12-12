# `ocaml-mc-pricer`

Deterministic stochastic process simulation, variance-reduced Monte Carlo derivatives pricing, and analytical benchmarks in OCaml (`>= 5.1.0`, `dune >= 3.16`).

## Architecture

* **`rng/` (`Mc_rng`):** Seeded SplitMix64 generator, deterministic stream splitting (`Mc_rng.split` / `Mc_rng.combine`), and inverse-CDF normal variate generation.
* **`models/` (`Mc_models`):** Factorized `PROCESS` signatures, explicit validated model parameter records, and zero-allocation `fold_path` trajectory runners for GBM, Heston stochastic volatility, and Merton jump-diffusion.
* **`pricing/` (`Mc_pricing`):** Closed-form Black-Scholes valuation and Greeks (`bs_price`, `bs_greeks`), Newton-Raphson implied volatility with bisection fallback (`implied_vol_bs`), crude/antithetic/control-variate European pricers, discrete Asian and barrier pricers, Heston/Merton pricers, and common-random-number (CRN) finite-difference Greeks (`fd_greeks_gbm`).
* **`bin/` (`ocaml-mc-pricer`):** Seeded CLI benchmark comparing analytical Black-Scholes, implied volatility, variance-reduced Monte Carlo estimators, path-dependent payoffs, and CRN finite-difference Greeks.

## Engineering Standards

* **Strict warning profile:** Compiled under `--profile=dev` with `(:standard -w @a-4-40-41-42-44-48-70)` and zero compiler warnings.
* **Explicit validation & `Result` errors:** Invalid parameters or non-convergent numerical solvers return `Error msg` rather than panicking silently.
* **Deterministic reproducibility:** All random simulations thread explicit `Mc_rng.t` states or seeds.

## Build, Test, and Run

```bash
dune build --profile=dev
dune runtest
dune exec -- ocaml-mc-pricer
