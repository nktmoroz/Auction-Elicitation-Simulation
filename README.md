# Auction Elicitation Simulation

Monte Carlo simulation and econometric analysis of willingness-to-pay (WTP) elicitation across four auction formats.
## Requirements
- Install the required R packages:

```r
install.packages(c("car", "sandwich", "lmtest", "ggplot2"))
```

## Reproduction Workflow
- Full workflow can be executed by running [run_all.R](run_all.R).

- Individual scripts can be found in [R](R/). Project was created in RStudio IDE.

## Research Question
To what extent can differing auction mechanisms elicit bidders' true willingness to pay?

## Methods
- Data simulated by R Monte Carlo simulation drawing WTP and behavioral parameters from given distributions. 1,000 cohorts of 25 bidders participate in each auction format: English, Dutch, Vickrey and first-price sealed-bid (FPSB).

- Joint Wald tests compare formats against a perfect elicitation model where winner WTP and bid are equivalent (W\* \= B\*). 

## Conclusions
- Vickrey auctions are the preferred method for WTP elicitation. Second-price payout rules eliminate incentives to bid shade while sealed-bid rules prevent behavioral distortions.

- English auctions provide moderate elicitation with high error dispersion as sequential public bidding removes bid shading through a pseudo-second-price payout mechanism while creating several behavioral bidding distortions. 

- Dutch auctions provide moderate elicitation with low error dispersion as first-price payout rule induced bid shading is offset by bidding anxiety caused by clock pressure.

- First-price sealed-bid auctions are a poor choice as bid shading is unchecked by any behavioral distortions due to sealed-bid rules.
