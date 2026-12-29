# Double Machine Learning for Panel Data: Application to R&D Investment

Code and results of my Master's thesis in Economics at LMU Munich (August 2025). It estimates how profitability (ROA), leverage and the market-to-book ratio affect R&D intensity (R&D spending divided by total assets), using a balanced panel of 331 listed U.S. and Canadian firms from 1980 to 2019.

## Main findings

![Estimated effect of leverage on R&D intensity, by method](results/leverage_effect.png)

- **Leverage** has the most consistent effect: small and negative. It is significant in most XGBoost specifications. With LASSO, it is significant with a theoretical penalty but not when the penalty is chosen by cross-validation.
- **ROA** tends to have a negative effect, but it is mostly not significant once the three ratios are estimated jointly.
- **Market-to-book** has a positive effect close to zero that depends on the specification.
- With a **five-year lag**, most effects are no longer significant when XGBoost is used.

## Structure

Each results table has the same name as the script that creates it. For example, `code/02_individual_effects/lasso_dml.R` creates `results/02_individual_effects/lasso_dml.csv`.

| Folder | Content |
| --- | --- |
| `code/01_data` | Sample selection, variables, lags and interactions |
| `02_individual_effects` | Effect of each ratio on its own |
| `03_joint_effects` | The three ratios together, with and without interactions |
| `04_lagged_effects` | Effects with a five-year lag |
| `extra` | Additional checks, such as models without industry effects |

File names combine the learner (`lasso` or `xgb`) and the method:

- **dml:** standard Double Machine Learning, used as the benchmark
- **cre:** correlated random effects
- **fd:** first differences
- **nlo:** neighbours-leave-out cross-fitting

`theoretical` and `cv` refer to the LASSO penalty (theoretical or cross-validated), and `100`, `300` and `500` to the number of XGBoost trees.

## Data and replication

The firm data come from Compustat Fundamentals Annual, which requires a licence, so they are **not included** here. The results contain only aggregate estimates.

The figure can be reproduced without the data, by running `code/05_leverage_figure.R`. To run the full analysis with your own Compustat access:

1. Create the folders `data/` and `data/temp/`, and save the raw data as `data/Compustat_AF.csv`.
2. Set this folder (`master-thesis`) as the working directory in R.
3. Run `code/00_libraries.R`, then the scripts in `code/01_data` in numerical order.
4. Run any estimation script.

## Methods and credits

- Chernozhukov et al. (2018): Double Machine Learning, through the `DoubleML` package (Bach et al., 2024)
- Clarke and Polselli (2023): static panels (CRE and FD), through the `XTDML` package
- Semenova et al. (2023): NLO cross-fitting. The NLO scripts adapt the authors' replication code; the XGBoost version was developed for this thesis.
- Movaghari et al. (2024): sample selection and variable definitions

## Use of AI

I used Claude (Anthropic) to organize this folder, write this README and prepare the figure from my results tables. The research, estimates and interpretation are my own work.
