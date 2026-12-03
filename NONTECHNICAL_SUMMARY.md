# Greek bank capital and the economy: what the data can tell us

Independent policy-research summary. Inspired by the accessible style of the ECB Research Bulletin; not an ECB publication or endorsement.

## Why does bank capital matter?

Capital helps banks absorb losses and continue supporting the economy. But a capital ratio can rise because banks raise capital or because the measured risks on their balance sheets fall. These changes can have different implications for lending and growth.

## What did we study?

We assembled official Greek banking and economic data for 2015-Q2 to 2026-Q1. The capital series contains 44 quarters; the main same-quarter GDP model uses 40 observations after accounting for missing data and past conditions. We used machine learning to adjust for earlier economic conditions, then examined how capital-ratio changes were associated with GDP, corporate loans and borrowing costs.

## What did the data show?

The Tier 1 capital ratio rose from 10.19% to 17.16%. Reported capital rose by 32.81% while risk-weighted exposures fell by 21.09%. Both sides of the ratio matter. In the main model, a half-percentage-point rise in the ratio is associated with a -0.20% same-quarter GDP change. At two quarters, the estimate is 0.05%, with an approximate interval from -0.10% to 0.20%.

## How much confidence should we place in this?

The results change substantially across reasonable choices. A simpler regression gives a same-quarter estimate of 0.22%. Starting the sample in 2017 produces an extreme two-quarter estimate of -9.78%, accompanied by unstable predictions. A placebo also finds an association of -0.35% with GDP changes that occurred before the capital-ratio change. These are warning signs for a causal interpretation.

## What did the simulations add?

We tested the methods on 500 simulated datasets at each of two sample sizes, where the true effect is known. The main method's nominal 95% intervals included the truth only 83.00% of the time with 40 observations and 85.80% with 200. This suggests that the reported intervals can overstate precision in this diagnostic setting. The simulations do not reproduce Greek crises or validate the Greek causal interpretation.

## What follows for policy?

The study does not establish that higher Greek capital requirements cause a particular increase or decline in GDP or lending. Capital ratios respond to profits, loan sales, risk weights and economic conditions as well as regulation. Better policy evidence would require more consistent observations and a credible way to isolate regulatory decisions from these other forces. The contribution here is a reproducible evidence base with its weaknesses made visible. Several longer-horizon and crisis-exclusion specifications have too little training data and are reported as infeasible.

Sources: ECB supervisory, monetary and interest-rate statistics; Eurostat quarterly national accounts. Method adapted from Ciganovic, D’Amario and Tancioni (2026). See report.html and README.md for methods, numerical results and source links.
