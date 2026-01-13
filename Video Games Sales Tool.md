# **🎮 Video Game Sales Intelligence Dashboard**

## **📌 Executive Summary**
This dashboard gives teams a simple, intuitive way to explore global video game sales. It brings scattered data together into one clean, interactive space where anyone—from product managers to analysts—can spot trends, compare performance, and make confident decisions.
Built in R Shiny with a calm, minimalist design. 

Source: https://www.kaggle.com/datasets/gregorut/videogamesales

## **🎯 Business Problem**
The global video game market is large, fast‑moving, and highly fragmented across:
- Platforms
- Genres
- Publishers
- Regions
- Release years
  
Stakeholders often struggle to answer foundational questions:
- Which genres and platforms are driving growth
- How regional performance shifts over time
- Which publishers consistently outperform
- How global sales are trending and what future demand may look like

## **💡 Solution Overview**
The Video Game Sales Intelligence Dashboard provides:

### 1. Forecasting Module

It’s important to note that this dataset does not support traditional multiple regression. Key assumptions such as independence, homoscedasticity, and absence of autocorrelation are violated because the data behaves as a time series and not independent observations. As a result, time‑series methods were used.

<img width="2000" height="1029" alt="image" src="https://github.com/user-attachments/assets/56ddb7ca-1237-4781-a3f7-b0d33baf77e9" /> <img width="612" height="1125" alt="image" src="https://github.com/user-attachments/assets/71f930f9-763c-4b6e-aa5c-56a26c6f4752" />

A dedicated forecasting tab provides:
- ARIMA‑based global sales projections. 
- Interactive Plotly visualization
- 95% confidence intervals
- Forecast table
- YoY growth table
This supports forward‑looking planning, budgeting, and scenario analysis.

### 2. Sales Analysis Module

<img width="1280" height="632" alt="Shiny#2" src="https://github.com/user-attachments/assets/1ec57667-9862-491e-8303-2432e26cd2b5" />

<img width="2000" height="1029" alt="image" src="https://github.com/user-attachments/assets/ee5d8f0b-4627-492b-bbc8-29e206e491c0" />

A suite of visualizations designed for business interpretation:
- Regional Sales Mix
- Genre Performance
- Platform Sales Distribution
- Top 5 Games
- Top 10 Publishers
  
*Key Business Questions Answered*
- Which genres and platforms dominate global sales?
- How regional preferences differ and evolve?
- Which publishers consistently lead the market?
- What the global sales trajectory looks like?
- How future demand may shift under different time window?

## *🌱 Future Improvement Opportunities:*
- Deeper Drill‑Down Capabilities
- Enhanced Forecasting Model


