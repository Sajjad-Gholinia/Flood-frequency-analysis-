data = read.csv(file.choose(), header = T, na.strings = c(""))
(data)

#---------------1-------------
value = na.omit(data$value)
value_sorted = sort(value, decreasing = TRUE)
n = length(value_sorted)

# (Rating)
rank = 1:n
P_weibull = rank / (n + 1)

df_weibull = data.frame(
  Rank = rank,
  value = value_sorted,
  Probability = P_weibull)

(df_weibull)

#-----------------2-------------

# Normal distribution fit
mean_normal <- mean(value)
sd_normal <- sd(value)

T_values <- c(10, 25, 50, 100, 200, 250)
P_values <- 1 - (1 / T_values)
Z_values <- qnorm(P_values)

# (Q = μ + Z * σ)
Q_values <- mean_normal+(Z_values * sd_normal)

df_normal <- data.frame(
  Return_Period = T_values,
  Value = Q_values)

(df_normal)

#---------3-------------------
plot(df_normal$Return_Period, df_normal$Value,
     type = "b", pch = 16, col = "blue",
     xlab = "ReturnPeriod(year)",
     ylab = "value",
     main = "Flood frequency based on normal distribution")
grid()

#---------4---------------
write.table(df_normal, file = "floods.txt", 
            row.names = FALSE, 
            sep = "\t", 
            quote = FALSE)


#-----------B--------------
calculate_risk <- function(Survival_Time, return_period) {

    risk <- 1 - (1 - 1 / return_period)^Survival_Time
  
  category <- if (risk < 0.05) {
    "پایین"
  } else if (risk <= 0.40) {
    "متوسط"
  } else {
    "بالا"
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
