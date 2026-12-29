# Economist & Data Scientist

I combine machine learning, econometrics and market intelligence to turn complex data into better commercial decisions. I currently work as a Data Scientist at ZopaAI, where I contribute to data-driven solutions for smarter B2B negotiations, with a focus on price effects.

[LinkedIn](https://www.linkedin.com/in/franklinlopezc) | [Certifications](https://www.credly.com/users/franklinlopezc)

## Technical skills
- **Modeling:** Machine learning, applied econometrics, time-series forecasting
- **Data Analysis:** R, Python, STATA
- **Visualization:** Power BI, DAX, Tableau
- **Database Management:** SQL, SAP-AfO
- **Automation:** MS Excel VBA, Power Apps, Microsoft Office Suite™

# Education
**Master of Science in Economics (_Oct 2023-September 2025_)**

Ludwig-Maximilians-Universität (LMU)| *Munich, Germany*

- Graduated with distinction.

**Bachelor in Economics and Business (_Jan 2015-Jan2020_)**

Escuela Superior de Economia y Negocios (ESEN)| *La Libertad, El Salvador*

# Professional experience

**Data Scientist at Product Development Team (_Jan 2026- Present_)**

ZopaAI| *Saarbrücken, Germany*

Contributing to data-driven solutions that combine machine learning, market intelligence and economic analysis to support smarter B2B negotiations.

- **AI-powered buyer intelligence:** Analyze demand patterns and buyer behavior to develop buyer profiles, with a focus on price sensitivity and negotiation-relevant insights.

- **Financial and market intelligence:** Integrate financial market indicators and macroeconomic intelligence, including country risk, logistics and trade profiles, into the analytical inputs that support negotiation processes.

- **Data infrastructure and software performance:** Maintain and optimize data structures, storage workflows and computational processes to improve software efficiency and performance, and automate data extraction from multiple sources.

- **Dashboards:** Design and implement dashboards, covering both backend and frontend components.

**Intern at Performance and Financial Management (_Mar 2025- Sep 2025_ )**

MINI – BMW Group| *Munich, Germany*

- Automated KPI reporting and financial dashboards, reducing 80% of the monthly time previously dedicated to manual reporting.

- Designed and implemented interactive dashboards using SAP Analytics for Office to track sales, market performance, and competitor activity, enabling weekly and monthly management meetings to access real-time insights within 30 minutes.

- Conducted cross-price elasticity analyses across markets to quantify competitive pressure and identify key competitors, supporting strategic decision-making.

- Applied SARIMA time series models for sales forecasting and market risk assessment, providing actionable insights to anticipate trends and potential market opportunities.

- Developed data pipelines and manipulated large datasets, integrating structured and unstructured data to streamline reporting and improve data quality.

**Associate economist at Antitrust division (_Jul 2022- Sep 2023_ )**

Superintendencia de Competencia (Competition Agency)| *La Libertad, El Salvador*

- Developed dynamic Power BI dashboards to monitor market behavior and alert regulators to potential collusion or market failures, improving market monitoring efficiency.

- Conducted time series and cointegration analyses on sales data to identify unjustified price increases and participation levels among market agents, providing evidence for regulatory action.

- Automated reporting processes using VBA, increasing efficiency and accessibility for team members with varying technical backgrounds.

- Led data-driven monitoring of associations and public bidding activities, informing regulatory recommendations and interventions.

**Junior economist at Mergers and Acquisitions division (*Oct 2020- Jul 2022*)**

Superintendencia de Competencia (Competition Agency)| *La Libertad, El Salvador*

- Evaluated merger impacts using the Almost Ideal Demand System model to estimate cross-price elasticities, quantifying the effects of pricing and advertising on market competition.

- Forecasted sales and investment perspectives post-merger using time series analysis (SARIMA) in R, supporting regulatory recommendations.

- Structured datasets from multiple market participants through SQL, enabling real-time data analysis and improved efficiency in merger assessments.

- Performed cash-flow and CAPEX analyses to assess the validity of divestment strategies, informing regulatory oversight decisions.

- Facilitated faster and more accurate M&A assessments by automating data collection and processing workflows.

# Projects

## Research and academic projects

**What Drives Corporate R&D Investment? Double Machine Learning for Panel Data (Master Thesis, grade 1.0)**

Do profitability, debt and market valuation really change how much a company invests in R&D? I estimated these effects with Double Machine Learning, a method that uses machine learning to control for many firm characteristics at once.

- **Data:** 331 listed U.S. and Canadian firms, observed every year from 1980 to 2019 (Compustat).
- **Methods:** LASSO and XGBoost, combined with three panel-data approaches (correlated random effects, first differences and neighbours-leave-out cross-fitting), in R.
- **Results:** Debt (leverage) shows the most consistent link: more indebted firms tend to invest slightly less in R&D. The effects of profitability and market valuation are weaker and depend on the model.
- **Takeaway:** All estimated effects are small, and most are no longer significant after five years.

[Code and results](https://github.com/fclopezc/portfolio/tree/main/codes/master-thesis)

**Does Tourism Growth Benefit Young People? Evidence from El Salvador**

El Salvador has seen a strong increase in tourism in recent years. This project asks whether it raised the income and years of schooling of people aged 18 to 24 in the departments designated as key for tourism.

- **Data:** El Salvador's national [household survey](https://onec.bcr.gob.sv/metadatos/index.php/catalog#_r=&collection=&country=&dtype=7&from=2007&page=1&ps=&sid=&sk=&sort_by=title&sort_order=&to=2020&topic=&view=s&vk=), with the main regressions covering 2015 to 2023.
- **Methods:** Difference-in-differences after propensity score matching (logit and LASSO), with a placebo test on the years before the change, in R.
- **Results:** The estimates suggest a positive effect on per capita income, but no effect on education.

[Code](https://github.com/fclopezc/portfolio/tree/main/codes/tourism-el-salvador)

**Can Neural Networks Predict Stock Returns? (*Aug 2024*)**

Seminar project at LMU, based on [Gu et al. (2020)](https://academic.oup.com/rfs/article/33/5/2223/5758276) and the "dropout" approach of [Drobetz and Otto (2021)](https://papers.ssrn.com/sol3/papers.cfm?abstract_id=3640631). It tests whether machine learning still beats linear regression with a smaller sample.

- **Data:** The 1,000 largest U.S. stocks each month, with firm characteristics and macroeconomic variables. Models are trained on 2001-2008, validated on 2009-2012 and tested on 2013-2019.
- **Methods:** Linear regression, dimension reduction (PLS and PCR) and neural networks with one to five hidden layers, in Python (scikit-learn and TensorFlow).
- **Results:** Neural networks predict better than linear regression (out-of-sample R² of up to 4.1%, against 0.8%). The simpler PLS and PCR models do slightly better still (4.8%).

[Code](https://github.com/fclopezc/portfolio/tree/main/codes/neural-networks-asset-pricing)

**Postgraduate Diploma in Data Science (*Jul 2022-Jun 2023*)**

Here you will find some assignments related to the courses of this certification issued by the Statistic Institute (accredited by the American Council on Education). These include topics of: *Data mining, predictive modeling, financial-risk modeling, Artificial Neural Networks and social engineering*. [Link](https://github.com/fclopezc/portfolio/tree/main/codes/predictive-analytics)

## Quantitative finance and forecasting

**Portfolio Optimization**

Builds a portfolio optimizer step by step in Python, using five years of daily data for five ETFs (US equities, Treasury bonds and gold). It covers the efficient frontier with and without short selling, the global minimum variance and tangency portfolios, the Capital Allocation Line and an introduction to the CAPM. [Folder](https://github.com/fclopezc/portfolio/tree/main/codes/portfolio-optimization)

- **Results:** In the 2021-2026 sample, the long-only tangency portfolio holds about 55% gold and 45% S&P 500, with a Sharpe ratio of 0.79 (3% risk-free rate). These are in-sample estimates, not a forecast.

**Macroeconomic Forecasting**

Five notebooks that go from preparing a time series to comparing four forecasting models: AR(p), dynamic linear regression, bridge equations (monthly indicators for quarterly GDP) and random forest. The models are compared with recursive out-of-sample forecasts, using RMSE and MAE. [Folder](https://github.com/fclopezc/portfolio/tree/main/codes/macroeconomic-forecasting)

**Financial Markets**

Four notebooks on returns, asset classes, volatility and tail risk, using market data. Topics include the Sharpe ratio, drawdowns, expected shortfall (CVaR), Monte Carlo simulation and stress testing. [Folder](https://github.com/fclopezc/portfolio/tree/main/codes/financial-markets)

**Time Series Analysis**

Two notebooks that connect theory with market and macroeconomic data: decomposition, filters, random walks and benchmark forecasts, followed by stationarity, ARMA processes, ACF/PACF and the Wold decomposition. [Folder](https://github.com/fclopezc/portfolio/tree/main/codes/time-series)

## Data analysis practice

**Used Cars: What Drives the Price?**

A guided exercise on a public automobile dataset, covering the full workflow: data cleaning, exploratory analysis (correlation and ANOVA), and linear, multiple and polynomial regression with `scikit-learn` and `statsmodels`. [Folder](https://github.com/fclopezc/portfolio/tree/main/codes/used-cars)

# Use of AI

I used Claude (Anthropic) to organize this repository, edit its texts and prepare some of the figures. The research, results and interpretation are my own work.
