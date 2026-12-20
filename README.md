 # Pakistan Crop Production Analysis & ML Prediction (2000–2024)

Exploratory data analysis, visualization, and machine learning regression modeling of Pakistan's crop production statistics (2000–2024) using **R** and **RStudio**.

## Project Overview
This project cleans historical crop data, explores production and yield trends across major crops in Pakistan, and builds regression models to predict crop production (`Production_t`) based on crop type, year, and harvested area (`Harvested_Area_ha`).

## Project Files
- `crop_production_analysis.R` — Complete R script covering data cleaning, EDA, plotting, and ML modeling
- `pakistan_crop_production_2000_2024.csv` — Dataset covering crop production statistics (2000–2024)
- `figure1_indexed_trends.png` — Relative crop production trends (indexed to first year = 100)
- `figure2_production_2024.png` — Reported crop production breakdown for 2024 (million tonnes)
- `figure3_yield_distribution.png` — Yield distribution by crop (tonnes per hectare, 2000–2024)

## Key Steps in the Analysis
1. **Data Cleaning & Feature Engineering**
   - Removed duplicate `Year`–`Crop` pairs, missing values, and negative measurements.
   - Converted yield to tonnes per hectare (`Yield_t_ha`), grouped years into decades, and computed an indexed production series (`Production_Index`).
2. **Descriptive Statistics**
   - Calculated Mean, Median, Mode, Min, Max, Range, Variance, and Standard Deviation of production per crop.
3. **Visualizations**
   - Generated indexed trend lines, a 2024 production bar chart, and yield distribution boxplots.
4. **Machine Learning (80/20 Train-Test Split)**
   - **Linear Regression (`lm`)** — Baseline model predicting `Production_t ~ Crop + Year + Harvested_Area_ha`.
   - **KNN Regression (`caret::train`)** — Centered and scaled K-Nearest Neighbors regression.
   - Evaluated both models using **MAE**, **MSE**, **RMSE**, and **R²**, along with Actual vs. Predicted plots, Residual plots, and an RMSE comparison chart.

## Visuals
![Indexed Trends](figure1_indexed_trends.png)
![Production 2024](figure2_production_2024.png)
![Yield Distribution](figure3_yield_distribution.png)

## How to Run
1. Clone this repository:
   ```bash
   git clone [https://github.com/AbubakarSiddiq-654/pakistan-crop-production-analysis.git](https://github.com/AbubakarSiddiq-654/pakistan-crop-production-analysis.git)
