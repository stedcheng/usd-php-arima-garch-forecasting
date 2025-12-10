<h1>Volatility Modeling on the USD-PHP Exchange Rate using ARIMA-GARCH Models</h1>

<h2>Introduction</h2>

Amid global market volatility and local macroeconomic pressures, the Philippine peso has fluctuated significantly against the US dollar, reaching a historic low of PHP 59.00/USD in November 2024, its weakest level in over two and a half years. These swings are not mere statistical artifacts; instead, they influence inflation, import costs, and purchasing power. In light of these, this study models daily PHP/USD exchange rates from July 2024 to July 2025 using a joint ARIMA-GARCH approach to capture short-term trends and forecast near-term movements. After transforming the data and conducting statistical tests, an ARIMA(1, 2, 2) model was fitted to capture the series’ mean dynamics. Residual diagnostics revealed ARCH effects, which prompted the use of GARCH-type models to account for time-varying volatility. GARCH(1, 1) emerged as the best fit based on information criteria and diagnostic checks. Forecasts from this model suggest a mild upward drift in the exchange rate, indicating continued depreciation, alongside widening volatility bands that reflect rising short-term uncertainty. While the results highlight the usefulness of ARIMA-GARCH modeling, they also underscore the limitations of relying solely on historical data amid global uncertainty. These insights may support policymakers, investors, and financial analysts in navigating currency risks and making more informed decisions.

<h2>Files</h2>
<ul>
    <li>PDF with the title: Research paper</li>
    <li>Presentation: Presentation for the research paper</li>
    <li>R File: Codes for the time series analysis and forecasting</li>
    <li><code>orig_usd_php.csv</code> and <code>usd_php.csv</code>: Datasets used in the study</li>
</ul>

<h2>Credits</h2>
This project was created by Sted Cheng, Ivan De Leon, and Annika Montemayor and submitted as a requirement for the course <b>MATH 271.2: Advanced Time Series and Forecasting</b> taken in the intersession (midyear) term of AY 2025-2026 in Ateneo de Manila University.



