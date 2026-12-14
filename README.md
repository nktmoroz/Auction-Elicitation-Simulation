# Auction-Elicitation-Simulation
R Monte Carlo simulation and econometric analysis examining willingness-to-pay (WTP) elicitation across **English**, **Dutch**, **Vickrey**, and **First-Price Sealed-Bid (FPSB)** auction mechanisms relative to a truthful bidding benchmark ($B^* = W^*$).

## Repository Contents

- **R simulation script** — Generates $1{,}000$ cohorts of $25$ bidders (`set.seed(3860)`), evaluates English, Dutch, Vickrey, and FPSB formats using a shared `bid_max` rule and `init_params()` zeroing of inactive parameters, and saves `data/sim_results.rds` ($N = 4{,}000$ auction winners).
- **R econometric & plotting script** — Estimates the pooled specification with cluster-robust standard errors and Wald tests, compares error metrics, and generates plots (`regression.png`, `residual.png`) displaying each mechanism alongside the dashed $B^* = W^*$ benchmark.
- `data/sim_results.rds` — Simulated winner-level auction output.
- `regression.png` — Winning bid ($B^*$) against winner willingness to pay ($W^*$) across auction formats and the $B^* = W^*$ benchmark.
- `residual.png` — Residual diagnostics across auction formats.
- **LaTeX manuscript (`.tex`)** — Paper covering mechanism theory, simulation setup, econometric specification, results, and conclusions.
- `.gitignore` — Ignores R/RStudio temporary files, LaTeX build artifacts, and OS/editor clutter.

## Reproduction Workflow

1. Run the R simulation script to produce `data/sim_results.rds`:
