data <- read.csv(
  "pakistan_crop_production_2000_2024.csv",
  stringsAsFactors = FALSE,
  na.strings = c("", "NA")
)

head(data)
str(data)
dim(data)
summary(data)

table(data$Crop)
table(data$Year)

colSums(is.na(data))
sum(duplicated(data[c("Year", "Crop")]))

sum(data$Harvested_Area_ha < 0, na.rm = TRUE)
sum(data$Yield_kg_ha < 0, na.rm = TRUE)
sum(data$Production_t < 0, na.rm = TRUE)

table(data$Production_Flag, useNA = "ifany")

clean <- data[!duplicated(data[c("Year", "Crop")]), ]

numeric_cols <- c("Year", "Crop", "Harvested_Area_ha", "Yield_kg_ha", "Production_t")
clean <- clean[complete.cases(clean[numeric_cols]), ]

clean <- clean[
  clean$Harvested_Area_ha >= 0 & 
    clean$Yield_kg_ha >= 0 & 
    clean$Production_t >= 0, 
]

clean$Year <- as.integer(clean$Year)
clean$Crop <- factor(clean$Crop, levels = unique(data$Crop))

clean$Yield_t_ha <- clean$Yield_kg_ha / 1000

clean$Decade <- cut(
  clean$Year, 
  breaks = c(1999, 2009, 2019, 2029),
  labels = c("2000-2009", "2010-2019", "2020-2024"), 
  include.lowest = TRUE
)

clean$Production_Index <- ave(
  clean$Production_t, 
  clean$Crop,
  FUN = function(x) 100 * x / x[1]
)

mode_value <- function(x) {
  t <- table(x)
  if (max(t) == 1) {
    return("No repeated mode")
  } else {
    return(paste(names(t)[t == max(t)], collapse = ", "))
  }
}

by_crop <- split(clean$Production_t, clean$Crop)

production_stats <- do.call(
  rbind, 
  lapply(names(by_crop), function(k) {
    x <- by_crop[[k]]
    data.frame(
      Crop = k,
      Mean = mean(x),
      Median = median(x),
      Mode = mode_value(x),
      Min = min(x),
      Max = max(x),
      Range = diff(range(x)),
      Variance = var(x),
      SD = sd(x)
    )
  })
)

print(production_stats, row.names = FALSE)

latest <- clean[clean$Year == max(clean$Year), ]
print(
  latest[order(-latest$Production_t), c("Crop", "Production_t", "Yield_t_ha")]
)

cols <- c(
  "#2C7896", "#168C85", "#D5A944", "#6F9A61", 
  "#8A74A5", "#D17B48", "#C85B55", "#71838C"
)

png("figure1_indexed_trends.png", width = 1400, height = 800, res = 150)
plot(
  range(clean$Year), 
  range(clean$Production_Index), 
  type = "n",
  xlab = "Year",
  ylab = "Production index (first year = 100)",
  main = "Relative crop production trends in Pakistan, 2000-2024"
)

for (i in seq_along(levels(clean$Crop))) {
  crop_data <- clean[clean$Crop == levels(clean$Crop)[i], ]
  lines(crop_data$Year, crop_data$Production_Index, col = cols[i], lwd = 2)
}

legend(
  "topleft", 
  legend = levels(clean$Crop), 
  col = cols, 
  lty = 1, 
  lwd = 2, 
  cex = 0.72, 
  bty = "n"
)
dev.off()

png("figure2_production_2024.png", width = 1400, height = 800, res = 150)
latest <- latest[order(latest$Production_t), ]
par(mar = c(5, 11, 4, 2))

barplot(
  latest$Production_t / 1e6,
  names.arg = latest$Crop,
  horiz = TRUE,
  las = 1,
  xlab = "Production (million tonnes)",
  main = "Reported production by crop, 2024",
  col = cols[match(latest$Crop, levels(clean$Crop))]
)
dev.off()

png("figure3_yield_distribution.png", width = 1400, height = 800, res = 150)
par(mar = c(9, 5, 4, 2))

boxplot(
  Yield_t_ha ~ Crop, 
  data = clean, 
  las = 2, 
  col = cols,
  ylab = "Yield (tonnes per hectare)",
  main = "Yield distribution by crop, 2000-2024"
)
dev.off()

cat("Rows:", nrow(clean), "Columns:", ncol(data), "\n")

post_clean_missing <- sum(is.na(clean[c('Harvested_Area_ha', 'Yield_kg_ha', 'Production_t')]))
cat("Post-clean missing numeric cells:", post_clean_missing, "\n")

post_clean_dupes <- sum(duplicated(clean[c('Year', 'Crop')]))
cat("Post-clean duplicate crop-years:", post_clean_dupes, "\n")

post_clean_negatives <- sum(
  clean$Harvested_Area_ha < 0 | 
    clean$Yield_kg_ha < 0 | 
    clean$Production_t < 0
)
cat("Post-clean negative measurements:", post_clean_negatives, "\n")


ml<-clean[, c("Crop", "Year", "Harvested_Area_ha", "Production_t")]
print(ml)


#ML part

set.seed(123)
idx<-sample(seq_len(nrow(ml)), size = 0.8 * nrow(ml))
print(idx)

training_data <-ml[idx,]
test_data <-ml[-idx, ]

getMet<- function(actual,pred,name){
  e<-actual-pred
  data.frame(
    Model = name,
    MAE = mean(abs(e)),
    MSE = mean(e ^2),
    RMSE = sqrt(mean(e^2)),
    R2 = 1-sum(e^2)/ sum((actual - mean(actual))^2)
    )
}
model <- lm(
  Production_t ~ Crop + Year + Harvested_Area_ha,
  data = training_data
)

summary(model)

# Generate predictions
predictions <- predict(
  model,
  newdata = test_data
)

# Evaluate model
results <- getMet(
  test_data$Production_t,
  predictions,
  "Linear Regression"
)

print(results)

comparison <- data.frame(
  Actual = test_data$Production_t,
  Predicted = predictions
)

plot(
  comparison$Actual,
  comparison$Predicted,
  xlab = "Actual Production",
  ylab = "Predicted Production",
  main = "Actual vs Predicted Production",
  col = "blue",
  pch = 19
)

abline(0, 1, col = "red", lwd = 2)


residuals <- test_data$Production_t - predictions

plot(
  predictions,
  residuals,
  xlab = "Predicted Production",
  ylab = "Residuals",
  main = "Residual Plot",
  pch = 19,
  col = "blue"
)

abline(h = 0, col = "red", lwd = 2)
               
               
install.packages("caret")   # only once
library(caret)

set.seed(123)
knn_model <- train(
  Production_t ~ Crop + Year + Harvested_Area_ha,
  data = training_data,
  method = "knn",
  preProcess = c("center", "scale")
)

knn_pred <- predict(knn_model, newdata = test_data)

knn_results <- getMet(test_data$Production_t, knn_pred, "KNN Regression")

all_results <- rbind(results, knn_results)
print(all_results, row.names = FALSE)

print(knn_model)

# KNN actual vs predicted
plot(test_data$Production_t, knn_pred,
     xlab = "Actual Production", ylab = "Predicted Production",
     main = "KNN Regression: Actual vs Predicted",
     col = "darkgreen", pch = 19)
abline(0, 1, col = "red", lwd = 2)

# Model comparison
barplot(all_results$RMSE / 1e6, names.arg = all_results$Model,
        ylab = "RMSE (million tonnes)", main = "Model Comparison: RMSE",
        col = c("#2C7896", "#168C85"))


