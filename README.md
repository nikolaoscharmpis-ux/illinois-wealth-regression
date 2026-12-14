# Household Wealth Modelling – Illinois Survey Data (R)

University project for the course *Data Analysis*, Department of Statistics, Athens University of Economics and Business.

## Question

Which demographic characteristics explain differences in household wealth among residents of Illinois?

## Data

Survey data on 774 residents of Illinois (age, years of education, sex, health, marital status, zodiac sign, wealth), provided by the course as an SPSS `.sav` file. The data file is not included here.

## Methods

1. **Descriptive analysis**: summary statistics, skewness and kurtosis of wealth, histograms
2. **Bivariate tests**: normality checks (Shapiro-Wilk, Lilliefors), Levene's test for equal variances, group comparisons
3. **Multiple linear regression (OLS)**: full model with all predictors, variable selection with **stepwise AIC**, multicollinearity check with VIF, residual diagnostics
4. **Log-linear model**: `log(wealth)` to handle the strong right skew of wealth

## Results

| Model | Predictors kept | Adjusted R² |
| --- | --- | --- |
| Stepwise AIC (OLS) | age, education, marital status | 0.39 |
| Log-linear | age, education, marital status | 0.38 |

Age, education and marital status explain about 39% of the variation in wealth. Sex, health and zodiac sign were dropped by the stepwise procedure.

## Files

| File | Contents |
| --- | --- |
| `script_illlinois.R` | Full R code |
| `illinois_report.pdf` | 13-page report (in Greek) |

## Tools

R: `haven`, `car`, `nortest`, `e1071`, `sjPlot`
