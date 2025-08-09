# Frequency analysis of annual maximum instantaneous flood data from several hydrometric stations
## Introduction

Flood frequency analysis is one of the important tools in water resources engineering and natural hazard management.

Using statistical data on flood discharge or water level, it estimates the probability of hydrological events with different magnitudes.

The main goal of this analysis is to predict the magnitude of floods for various return periods and to assess the risk of their occurrence within specific time intervals. 

This information plays a key role in the safe design and operation of hydraulic structures such as dams, bridges, drainage systems, and flood protection networks.

In this project, using observed flood data and applying statistical methods, including fitting a normal distribution and calculating the probability of occurrence based on the Weibull formula, predicted flood values for different return periods have been calculated.

Moreover, by considering the survival time frame, the risk of flood occurrence has been estimated and classified into low, medium, and high categories. 

The output of this analysis can serve as a scientific decision-making tool in planning and managing flood-related hazards.

## Probability of occurrence for each flood magnitude

Calculation of empirical probability using the Weibull distribution.

```r
data = read.csv(file.choose(), header = T, na.strings = c(""))

value = na.omit(data$value)    # (Removing missing values)
value_sorted = sort(value, decreasing = TRUE)
n = length(value_sorted)

rank = 1:n    # (Rating)
P_weibull = rank / (n + 1)

df_weibull = data.frame(
  Rank = rank,
  value = value_sorted,
  Probability = P_weibull)

(df_weibull)
```
**OutPut**
```text
      Rank  NA_value  Probability
1     1     2053.0    0.02325581
2     2     1650.0    0.04651163
3     3     1430.0    0.06976744
4     4     1365.0    0.09302326
5     5     1315.0    0.11627907
.
.
.
```

---
## Relationship between flood intensity and return period
If the construction of a structure with a useful life of 25 years is considered, we calculate the risk for each of the above return periods.
- The values show a logical increasing trend with longer return periods, indicating the typical behavior of frequency distribution in flood data.
- Also, the chart correctly shows the increasing trend of the values as the probability of occurrence decreases (longer return periods).
  
```r
# Normal distribution fit
mean_normal <- mean(value)
sd_normal <- sd(value)

T_values <- c(10, 25, 50, 100, 200, 250)
P_values <- 1 - (1 / T_values)
Z_values <- qnorm(P_values)
Q_values <- mean_normal+(Z_values * sd_normal)

df_normal <- data.frame(
  Return_Period = T_values,
  Value = Q_values)

plot(df_normal$Return_Period, df_normal$Value,
     type = "b", pch = 16, col = "blue",
     xlab = "ReturnPeriod(year)",
     ylab = "value",
     main = "Flood frequency based on normal distribution")
grid()
```
**OutPut**
```text
          Return_Period  Value
1            10         1286.320
2            25         1476.776
3            50         1599.811
4           100         1710.479
5           200         1811.762
6           250         1842.713
```
![chart1](Picture1.jpg)

---

## Flood occurrence risk level

If the construction of a structure with a useful life of 25 years is considered, we calculate the risk for each of the above return periods.
- As the return period increases, the risk of flood occurrence over the structure’s lifespan decreases. However, even for long return periods such as 100 to 250 years, the risk remains significant.
```r
calculate_risk <- function(Survival_Time, return_period) {

    risk <- 1 - (1 - 1 / return_period)^Survival_Time
  
  category <- if (risk < 0.05) {
    "Down"
  } else if (risk <= 0.40) {
    "Average"
  } else {
    "Up"
  }
  
  result <- list(
    Risk = risk,
    Category = category)
  
  return(result)}

Survival_Time <- 25

risks <- numeric(length(T_values))
categories <- character(length(T_values))

for (i in seq_along(T_values)) {
  result <- calculate_risk(Survival_Time, T_values[i])
  risks[i] <- result$Risk
  categories[i] <- result$Category}

risk_results <- data.frame(
  ReturnPeriod = T_values,
  Risk = risks,
  Category = categories)

(risk_results)
```
**OutPut**
```text
        ReturnPeriod     Risk    Category
1           10       0.92821020    Up
2           25       0.63960328    UP
3           50       0.39653527    Average
4          100       0.22217864    Average
5          200       0.11777976    Average
6          250       0.09534402    Average
```
