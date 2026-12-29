# Double Machine Learning for Panel Data: Application to R&D Investment

Code and results of my Master's thesis in Economics at LMU Munich (August 2025). It estimates how profitability (ROA), leverage and the market-to-book ratio affect R&D intensity (R&D spending divided by total assets), using a balanced panel of 331 listed U.S. and Canadian firms from 1980 to 2019.

## Main findings

- **Leverage** has the most consistent effect: small and negative. It is significant in most XGBoost specifications. With LASSO, it is significant with a theoretical penalty but not when the penalty is chosen by cross-validation.
- **ROA** tends to have a negative effect, but it is mostly not significant once the three ratios are estimated jointly.
- **Market-to-book** has a positive effect close to zero that depends on the specification.
- With a **five-year lag**, most effects are no longer significant when XGBoost is used.

## Structure

| Folder | Content |
| --- | --- |
| `1_Codes/0_Libraries.R` | R packages used by all scripts |
| `1_Codes/1_Data_Cleaning` | Sample selection, variables, lags and interactions |
| `1_Codes/2_Individual_LASSO`, `3_Individual_XGBoost` | Effect of each ratio on its own |
| `1_Codes/4_Joint_LASSO`, `5_Joint_XGBoost` | The three ratios together, with and without interactions |
| `1_Codes/6_Lag_LASSO`, `7_Lag_XGBoost` | Effects with a five-year lag |
| `2_Results` | Estimates, standard errors and prediction errors (CSV) |

File names show the method:

- **DML:** standard Double Machine Learning, used as the benchmark
- **CRE:** correlated random effects
- **FD:** first differences
- **NLO:** neighbours-leave-out cross-fitting

`Theo` and `CV` refer to the LASSO penalty (theoretical or cross-validated), and `100`, `300` and `500` to the number of XGBoost trees.

## Data and replication

The firm data come from Compustat Fundamentals Annual, which requires a licence, so they are **not included** here. The results contain only aggregate estimates.

To run the code with your own Compustat access, use a project folder with this layout:

- `a_microdata/Compustat_AF.csv`: the raw data (also create `a_microdata/temp/`)
- `c_code/`: the content of `1_Codes`
- `e_drafts/results/`: with the subfolders `LASSO`, `XGB`, `Lag5/LASSO` and `Lag5/XGB`

Run `0_Libraries.R` first, then the scripts in `1_Data_Cleaning` in numerical order, and then any estimation script.

## Methods and credits

- Chernozhukov et al. (2018): Double Machine Learning, through the `DoubleML` package (Bach et al., 2024)
- Clarke and Polselli (2023): static panels (CRE and FD), through the `XTDML` package
- Semenova et al. (2023): NLO cross-fitting. The NLO scripts adapt the authors' replication code; the XGBoost version was developed for this thesis.
- Movaghari et al. (2024): sample selection and variable definitions
