# Impact of Macroeconomic Indicators on Bitcoin Price Returns  

## 📌 Overview  
This project investigates the relationship between Bitcoin returns and macroeconomic indicators from 2016–2023. Using **multivariate regression** and **Vector Error Correction Models (VECM)** in R and Python, the study examines the role of GDP growth, inflation, tech stocks, global economic activity, USD index, and gold in shaping Bitcoin’s price dynamics.  

## 🎯 Objectives  
- Collect and preprocess financial and macroeconomic data (CoinGecko, FRED).  
- Apply econometric models to test short- and long-term relationships.  
- Assess whether Bitcoin functions as a hedge, risk asset, or speculative instrument.  

## 📊 Methodology  
- **Data Transformation**: log returns, interpolation for quarterly GDP → monthly data.  
- **Econometric Models**:  
  - Multiple regression with heteroskedasticity tests (Breusch-Pagan, robust HC errors).  
  - Multicollinearity checks (Variance Inflation Factor).  
  - VECM with Johansen cointegration.  
  - Impulse Response Functions (IRF) to test shocks.  
- **Tools**: R (`lm`, `vars`, `urca`, `tsDyn`, `ggplot2`), Python (pandas, statsmodels).  

## 📈 Key Results  
- Bitcoin **tracks tech stocks (NASDAQ 100)** closely.  
- **Negative relationship** with GDP growth → thrives during weaker growth.  
- Bitcoin **benefits from global economic expansion (IGREA)**.  
- Bitcoin **loses value when USD strengthens**.  
- Short-term macroeconomic effects are minimal; speculative sentiment dominates.  

## 📂 Repository Structure  
```plaintext
├── data/                # Raw & processed data
├── scripts/             # R scripts
│   ├── regression.R     
│   ├── vecm_analysis.R  
│   └── visualisations.R 
├── results/             # Graphs, tables, model summaries
├── report/              # Final reports & presentation PDFs
└── README.md            # Documentation
