# Electricity Demand Forecasting

## Overview

This project focuses on forecasting daily electricity demand
using time series forecasting techniques.

## Methods

- ARIMA
- SARIMA
- SARIMAX
- Fourier terms
- ACF/PACF analysis
- Forecast evaluation

## Dataset

Daily electricity demand data from an Australian state,
covering 2015–2020.

Training period:
2015-01-01 to 2018-12-31

Testing period:
2019-01-01 to 2019-12-31

## Model

SARIMA combined with Fourier terms was used to capture
weekly and yearly seasonality.

## Results

The model was used to forecast electricity demand for
365 days and evaluated against the actual 2019 data.

## Files

- `report/` - Project report
- `code/` - R source code
- `data/` - Dataset
- `results/` - Forecast results
