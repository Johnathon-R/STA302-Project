# STA302 Project

## Objective

We are studying ETF and mutual fund performance. Our aim is to use multiple linear regression to examine which fund characteristics are associated with performance.

- **Research question:** Does the relationship between expense ratios and returns differ between ETFs and mutual funds?
- **Performance measure and time period:** We use the reported year-to-date return (`fund_return_ytd`). Fund age is measured as of January 1, 2021. The model does not require all reported returns to have the same end date.
- **Predictors:** Expense ratio, fund type, their interaction, total net assets, fund age, stock and bond allocations, annual holdings turnover, technology sector exposure, and two terms for whether P/E is reported and its value when available.

## Data

We are using [US Funds dataset from Yahoo Finance](https://www.kaggle.com/datasets/stefanoleone992/mutual-funds-and-etfs), published on Kaggle by Stefano Leone. The data comes from Yahoo Finance and includes ETF and mutual fund information. Our project compares both fund types.

**Files used:** `data/ETFs.csv` and `data/MutualFunds.csv`.

## Analysis

The analysis is done in R in `final-model.Rmd`, with helper functions in `tools.Rmd`. We kept only funds that started before 2021, create fund age, and use complete observations for the model variables. Two P/E terms let us keep funds whose P/E is missing: one records whether it was reported, and the other uses its value when available.

We fit a basic model with an expense-ratio-by-fund-type interaction. We then checked influential observations, residual plots, transformations, allocation VIFs, and five-fold cross-validation. We compared models on the original return scale and use the log-assets model with P/E terms as our preferred descriptive model.

## Results

For mutual funds, a one percentage point higher expense ratio is associated with about 0.62 percentage points lower return after adjusting for the other variables. The estimated ETF fee slope is about 0.32 percentage points lower for the same fee increase, but the interval for this difference includes zero. We cannot conclude that the fee-return relationship differs between ETFs and mutual funds.

The residual spread and tails still depart from the model assumptions. The ETF sample loses more observations during cleaning, and one influential fund changes the interaction estimate substantially. The five-fold check does not establish a stable fee difference. We treat these results as associations, not causal effects.

## Group members

Alexandros, Nikolas, Johnathon.
