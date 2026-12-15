# What drives the growth of Ivorian firms?

Econometrics project, University of Neuchâtel, December 2026.

**Question:** which levers, that a manager or the government can act on, go with faster sales growth of Ivorian firms in 2019-2022?

**Data:** World Bank Enterprise Survey, Côte d'Ivoire 2023 (649 firms, 402 in the regression sample). The data is not included in this repository. It is available from the World Bank at enterprisesurveys.org. To run the script, place the .dta file in a `data/` folder next to `analysis.R`.

**Method:** OLS in R, built in three steps (bank loan only, all levers, levers plus controls for size, age, experience, sector and region), with robust standard errors (HC1), joint F tests by family of levers, assumption checks (Breusch-Pagan, VIF, RESET, Shapiro-Wilk) and six robustness checks.

**Main results (model M3, significant at 5%):**
- Bank loan: +6.3 points of annual sales growth
- Credit constrained: −3.6 points
- E-payments: +6.1 points (mobile money alone: +5.0)
- Water shortages: −4.3 points

**Limit:** cross-sectional data, so these results are associations, not causal effects.

**Slides:** the presentation is in [slides.pdf](slides.pdf).

Source: Enterprise Surveys (http://www.enterprisesurveys.org), The World Bank.
