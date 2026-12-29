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

**Double Machine Learning for Panel Data: Application to R&D Investment (Master Thesis)**

_Abstract:_ Research and development (R&D) is a crucial element for boosting firm innovation, productivity, and long-run competitiveness, but its level often depends on firm characteristics. This thesis estimates the causal effect of three financial ratios- Return-on-Assets (ROA), leverage, and the Market-to-Book (M/B) ratio- on R&D intensity. To do so, the analysis uses a balanced panel of 331 firms from Compustat Fundamental Annuals database (1980–2019), and applies Double Machine Learning (DML) method -via LASSO and XGBoost- adapted for panels: Correlated Random Effects (CRE), First-Difference (FD), and Neighbours-Leave-Out (NLO) cross-fitting. The results show a modest impact of these ratios: ROA tends to have a negative effect that is more stable under XGBoost but becomes statistically insignificant in joint models; leverage has a negative impact that is stable across learners; and the M/B ratio shows a small positive effect that fades once interactions of order greater than two are allowed. In sum, the findings indicate that leverage is the most stable factor among the different DML variants. However, its magnitude is weak and, like the other proposed drivers, its statistical significance disappears over time. This confirms a weak dependence in the sample and, therefore, the separation of temporal blocks is viable in firm-level studies.

[Folder](https://github.com/fclopezc/portfolio/tree/main/codes/Master%20Thesis).

**Effects of tourism on income and education in the youth population: the case of El Salvador**

In recent years, El Salvador has experienced an increase in its tourism activity. This project seeks to quantify the impacts of this shock on per capita income and years of schooling in the youth population of the departments designated as key for tourism. The databases of the El Salvador [household survey](https://onec.bcr.gob.sv/metadatos/index.php/catalog#_r=&collection=&country=&dtype=7&from=2007&page=1&ps=&sid=&sk=&sort_by=title&sort_order=&to=2020&topic=&view=s&vk=) between 2010 and 2023 were used. 

[Folder](https://github.com/fclopezc/portfolio/tree/main/codes/Tourism-Education).

- **Results:** The results after applying a LASSO regression suggest a positive effect on the per capita income of young people, however no impact was found at the educational level.

**Neural Networks in Asset Pricing (*Aug 2024*)**

As part of my master program at LMU, I took the seminar Machine Learning in Econometrics, where I implemented an Asset Pricing analysis using neural networks, based mainly on the work of [Gu et al. (2020)](https://academic.oup.com/rfs/article/33/5/2223/5758276) adding the "dropout" approach suggested by [Drobetz and Otto (2021)](https://papers.ssrn.com/sol3/papers.cfm?abstract_id=3640631).

[Folder](https://github.com/fclopezc/portfolio/tree/main/codes/NN-Pricing)

- **Results:** Under certain modifications, the superiority of the state-of-the-art ML models is maintained, even when the subsample size is reduced. 

**Postgraduate Diploma in Data Science (*Jul 2022-Jun 2023*)**

Here you will find some assignments related to the courses of this certification issued by the Statistic Institute (accredited by the American Council on Education). These include topics of: *Data mining, predictive modeling, financial-risk modeling, Artificial Neural Networks and social engineering*. [Link](https://github.com/fclopezc/portfolio/tree/main/codes/predictive-analytics)

## Quantitative finance and forecasting

**Portfolio Optimization**

Builds a portfolio optimizer step by step in Python, using five years of daily data for five ETFs (US equities, Treasury bonds and gold). It covers the efficient frontier with and without short selling, the global minimum variance and tangency portfolios, the Capital Allocation Line and an introduction to the CAPM. [Folder](https://github.com/fclopezc/portfolio/tree/main/codes/Portfolio%20Optimization)

- **Results:** In the 2021-2026 sample, the long-only tangency portfolio holds about 55% gold and 45% S&P 500, with a Sharpe ratio of 0.79 (3% risk-free rate). These are in-sample estimates, not a forecast.

**Macroeconomic Forecasting**

Five notebooks that go from preparing a time series to comparing four forecasting models: AR(p), dynamic linear regression, bridge equations (monthly indicators for quarterly GDP) and random forest. The models are compared with recursive out-of-sample forecasts, using RMSE and MAE. [Folder](https://github.com/fclopezc/portfolio/tree/main/codes/Macroeconomic_forecasting)

**Financial Markets**

Four notebooks on returns, asset classes, volatility and tail risk, using market data. Topics include the Sharpe ratio, drawdowns, expected shortfall (CVaR), Monte Carlo simulation and stress testing. [Folder](https://github.com/fclopezc/portfolio/tree/main/codes/Financial%20Markets)

**Time Series Analysis**

Two notebooks that connect theory with market and macroeconomic data: decomposition, filters, random walks and benchmark forecasts, followed by stationarity, ARMA processes, ACF/PACF and the Wold decomposition. [Folder](https://github.com/fclopezc/portfolio/tree/main/codes/Time%20Series)

## Data analysis practice

**Used Cars: What Drives the Price?**

A guided exercise on a public automobile dataset, covering the full workflow: data cleaning, exploratory analysis (correlation and ANOVA), and linear, multiple and polynomial regression with `scikit-learn` and `statsmodels`. [Folder](https://github.com/fclopezc/portfolio/tree/main/codes/Used%20Cars)
