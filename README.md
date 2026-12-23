# COVID-19-Bangladesh-EDA-and-Daily-Cases-Prediction

**Live dashboard:** https://covid-19-bangladesh-eda-and-daily-cases-prediction.streamlit.app

- Engineered a robust COVID-19 data pipeline in Python and R, automating the scraping and cleaning of real-time Wikipedia datasets to produce high-integrity inputs for predictive modelling.
- Conducted exploratory data analysis (EDA) on COVID-19 time-series data, visualising daily case trends, 12-day moving averages, and train/validation/test splits to identify seasonality and outbreak patterns.
- Benchmarked four forecasting models — ARIMA (statistical baseline, RMSE: 514), Prophet (RMSE: 189, +63.3%), H2O AutoML (RMSE: 193, +62.4%), and LSTM (RMSE: 176, +65.6%) — with LSTM delivering the best performance using recursive one-step-ahead forecasting on a 20-day prediction window.
