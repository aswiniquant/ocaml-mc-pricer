# `ocaml-mc-pricer`

Institutional-grade stochastic simulation, derivatives pricing, portfolio tail-risk analytics, and deterministic reporting in OCaml.

## Quantitative Scope & Domain Capabilities

* **Stochastic Models (`Mc_models`)**: Factorized `PROCESS` signatures, validated parameter records, and allocation-light path folding across Geometric Brownian Motion (GBM), Heston stochastic volatility, and Merton jump-diffusion dynamics.
* **Analytical & Monte Carlo Pricing (`Mc_pricing`)**:
  * Closed-form Black-Scholes valuation and unified Greeks ($\Theta = -\partial V / \partial T$), plus Newton-Raphson implied volatility with bisection fallback.
  * Variance-reduced Monte Carlo estimators including antithetic variates, control variates, Sobol quasi-Monte Carlo (QMC), and discrete Asian and barrier option pricers.
  * Common-random-number (CRN) finite-difference Greeks (`fd_greeks_gbm`) for low-variance sensitivity estimation.
* **Deterministic RNG & Quasi-Monte Carlo (`Mc_rng`)**: Seeded SplitMix64 generator, deterministic stream splitting (`split`) and combining (`combine`), normal variate generation (`normal`, `normal_antithetic`), and Sobol sequences.
* **Portfolio Tail Risk (`Mc_risk`)**: Multi-leg P&L aggregation (`combine_pnl`), loss-magnitude conversion, and empirical quantile Value-at-Risk (VaR) and Expected Shortfall (Tail CVaR).
* **Structured Reporting & CLI (`Mc_report` & `bin/main.ml`)**: Deterministic JSON (`to_json`), CSV (`to_csv`), and terminal summary (`format_summary`) outputs with strict validation and CLI flags (`--format text|json|csv`, `--confidence FLOAT`, `--out FILE`).

## Engineering Architecture

```text
ocaml-mc-pricer/
├── rng/      # Mc_rng: SplitMix64, stream split/combine, normal & Sobol QMC
├── models/   # Mc_models: PROCESS signatures, validated params, trajectory folding
├── pricing/  # Mc_pricing: Black-Scholes, implied vol, variance reduction, CRN Greeks
├── risk/     # Mc_risk: portfolio P&L combination, empirical VaR & Expected Shortfall
├── report/   # Mc_report: validated text, JSON, and CSV report formatters
├── bin/      # ocaml-mc-pricer CLI: pricing benchmarks, risk metrics & report export
└── test/     # Automated unit and CLI integration test suites (dune runtest)

## Systems & Quality Standards

* Strict .mli Boundaries & Result Errors: Explicit module interfaces and Result error propagation on invalid inputs or non-convergent solvers instead of silent panics.

* Zero-Warning Profiles (dev & release): Built cleanly with strict warning flags in dev and -O3 native optimizations ((ocamlopt_flags (:standard -O3))) in release.

* Deterministic Reproducibility & Testing: Explicit RNG state threading and automated unit + CLI integration checks verified via dune runtest.

### Build, Test & CLI Verification Flow

```mermaid
flowchart TD
    DEV["dune build --profile=dev<br/>(strict warnings)"] --> REL["dune build --profile=release<br/>(ocamlopt -O3)"]
    REL --> TST["dune runtest<br/>(unit + CLI integration tests)"]
    TST --> CLI["ocaml-mc-pricer CLI<br/>--format text|json|csv, --confidence, --out"]
```

### Sample JSON Output

```json
{
  "label": "gbm_call_basket_5beef33",
  "price": 8.943649458,
  "std_err": 0.02339324109,
  "risk": {
    "confidence": 0.95,
    "var_loss": 11,
    "es_loss": 11,
    "sample_count": 10000
  }
}
```

## Build, Test, and CLI Usage

# Build both development (strict warnings) and release (-O3) profiles
dune build --profile=dev
dune build --profile=release

# Run unit and CLI integration tests
dune runtest

# Run CLI in text (default), JSON, or CSV export modes
dune exec ocaml-mc-pricer -- --format text
dune exec ocaml-mc-pricer -- --format json
dune exec ocaml-mc-pricer -- --format csv --confidence 0.99 --out risk_report.csv

