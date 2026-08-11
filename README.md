# Electricity Demand Forecasting

## Overview

This project analyzes and forecasts daily electricity demand in Australia using **time series forecasting techniques in R**.

## Dataset

* **Period:** 2015–2020
* **Frequency:** Daily
* **Target:** Electricity demand (MWh)
* **Training:** 2015–2018
* **Testing:** 2019

## Methods

* Time Series Analysis
* ACF/PACF
* ARIMA / SARIMA
* SARIMAX
* Fourier Analysis
* Forecast Evaluation

The final model combines **SARIMA(1,1,1)(0,1,1)[7]** with **Fourier terms (K = 4)** to capture weekly and yearly seasonality.

## Results

The model was used to forecast electricity demand for 365 days.

| Metric    |     Value |
| --------- | --------: |
| MAE       |  7,017.35 |
| RMSE      | 10,111.05 |
| MAPE      |     5.75% |
| Theil's U |     0.866 |

The model successfully captured the main weekly and yearly seasonal patterns, although extreme short-term fluctuations were not fully captured.

## Tools

* **R**
* `forecast`
* `astsa`
* `zoo`

## Files

```text
├── README.md
├── report/
│   └── BaiTap2_PhanTichDuLieu_final2.pdf
├── code/
│   └── forecasting.R
└── results/
    └── forecast_results.csv
```

## Author

**Nguyen My Huyen**
