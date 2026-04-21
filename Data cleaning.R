# NP070563 Nitesh Ghimire
# NP070610 Suman Upreti
# NP070620 Salina Neupane
# NP070607 Sudip Kumar Singh

# --------------------------
# INSTALL & LOAD LIBRARIES
# Run this once to install:
# install.packages("ggplot2")
# install.packages("dplyr")
# install.packages("rpart")
# install.packages("rpart.plot")
# --------------------------
library(ggplot2)
library(dplyr)
library(rpart)
library(rpart.plot)


# ==============================================================
# CREATE OUTPUT FOLDERS FOR DIAGRAMS
# All plots will be auto-saved here with proper names
# ==============================================================
dir.create("plots",                                                    showWarnings = FALSE)
dir.create("plots/EDA",                                                showWarnings = FALSE)
dir.create("plots/Objective1_NP070563_Nitesh_Ghimire",                showWarnings = FALSE)
dir.create("plots/Objective2_NP070610_Suman_Upreti",                  showWarnings = FALSE)
dir.create("plots/Objective3_NP070620_Salina_Neupane",                showWarnings = FALSE)
dir.create("plots/Objective4_NP070607_Sudip_Kumar_Singh",             showWarnings = FALSE)
dir.create("plots/ExtraFeature1_Correlation",                          showWarnings = FALSE)
dir.create("plots/ExtraFeature2_DecisionTree",                         showWarnings = FALSE)
dir.create("plots/ExtraFeature3_TimeSeries",                           showWarnings = FALSE)
dir.create("plots/ExtraFeature4_SpendingGroup",                        showWarnings = FALSE)

cat("All plot folders created successfully.\n")


# --------------------------
# DATA IMPORT
# --------------------------

# Load dataset - update path to your file location
datas <- read.csv("../Documents/6. retail_data.csv", stringsAsFactors = FALSE,
                  na.strings = c("", "NA"))

# Initial Data Inspection
cat("=== Initial Data Summary ===\n")
cat("Dimensions:", dim(datas), "\n")
cat("\nStructure:\n")
str(datas)
cat("\nColumn Names:", names(datas), "\n")
cat("\nSummary:\n")
print(summary(datas))


# --------------------------
# DATA CLEANING STEPS
# --------------------------

dataset <- datas

# Step 1: Remove unnecessary index columns
dataset$X.1 <- NULL
dataset$X   <- NULL

# Step 2: Convert placeholder values to NA
char_cols <- sapply(dataset, is.character)
dataset[char_cols] <- lapply(dataset[char_cols], function(x) {
  x[x == "_" | x == "--" | x == "N/A"] <- NA
  return(x)
})

# Step 3: Convert numeric columns - remove any character contamination
dataset$Age             <- as.numeric(gsub("[^0-9.-]", "", dataset$Age))
dataset$Total_Purchases <- as.numeric(gsub("[^0-9.-]", "", dataset$Total_Purchases))
dataset$Amount          <- as.numeric(gsub("[^0-9.-]", "", dataset$Amount))
dataset$Total_Amount    <- as.numeric(gsub("[^0-9.-]", "", dataset$Total_Amount))

# Step 4: Fix invalid numeric values
dataset$Age             <- ifelse(dataset$Age < 18 | dataset$Age > 100, NA, dataset$Age)
dataset$Total_Purchases <- ifelse(dataset$Total_Purchases < 0, NA, dataset$Total_Purchases)
dataset$Amount          <- ifelse(dataset$Amount < 0, NA, dataset$Amount)

# Step 5: Remove rows missing critical columns
dataset <- dataset[!is.na(dataset$Ratings) & !is.na(dataset$Customer_Segment), ]

# Step 6: Fill missing numeric values with median
dataset$Age             <- ifelse(is.na(dataset$Age), median(dataset$Age, na.rm = TRUE), dataset$Age)
dataset$Total_Purchases <- ifelse(is.na(dataset$Total_Purchases), median(dataset$Total_Purchases, na.rm = TRUE), dataset$Total_Purchases)
dataset$Amount          <- ifelse(is.na(dataset$Amount), median(dataset$Amount, na.rm = TRUE), dataset$Amount)

# Step 7: Fill missing factor columns with mode
fill_mode <- function(x) {
  mode_val <- names(which.max(table(x, useNA = "no")))
  x[is.na(x)] <- mode_val
  return(x)
}
dataset$Gender           <- fill_mode(dataset$Gender)
dataset$Income           <- fill_mode(dataset$Income)
dataset$Customer_Segment <- fill_mode(dataset$Customer_Segment)
dataset$Product_Category <- fill_mode(dataset$Product_Category)
dataset$Shipping_Method  <- fill_mode(dataset$Shipping_Method)
dataset$Payment_Method   <- fill_mode(dataset$Payment_Method)

# Step 8: Remove duplicate rows
dataset <- dataset[!duplicated(dataset), ]

# Step 9: Convert categorical columns to factors
dataset$Gender           <- as.factor(dataset$Gender)
dataset$Income           <- as.factor(dataset$Income)
dataset$Customer_Segment <- as.factor(dataset$Customer_Segment)
dataset$Product_Category <- as.factor(dataset$Product_Category)
dataset$Product_Brand    <- as.factor(dataset$Product_Brand)
dataset$Shipping_Method  <- as.factor(dataset$Shipping_Method)
dataset$Payment_Method   <- as.factor(dataset$Payment_Method)
dataset$Order_Status     <- as.factor(dataset$Order_Status)
dataset$Feedback         <- as.factor(dataset$Feedback)

# Step 10: Fix Ratings column
# Ratings is text: "High", "Medium", "Low" - convert to ordered factor
dataset$Ratings     <- factor(dataset$Ratings, levels = c("Low", "Medium", "High"), ordered = TRUE)
dataset$Ratings_Num <- as.numeric(dataset$Ratings)  # Low=1, Medium=2, High=3

# Step 11: Convert Month from text to number
month_map <- c("January"=1,"February"=2,"March"=3,"April"=4,
               "May"=5,"June"=6,"July"=7,"August"=8,
               "September"=9,"October"=10,"November"=11,"December"=12)
dataset$Month_Num <- month_map[dataset$Month]

# Step 12: Normalize numeric columns (min-max scaling)
normalize <- function(x) (x - min(x, na.rm = TRUE)) / (max(x, na.rm = TRUE) - min(x, na.rm = TRUE))
dataset$Age_norm             <- normalize(dataset$Age)
dataset$Total_Purchases_norm <- normalize(dataset$Total_Purchases)
dataset$Amount_norm          <- normalize(dataset$Amount)


# --------------------------
# DATA VALIDATION
# --------------------------
cat("\n=== Cleaned Data Summary ===\n")
cat("New Dimensions:", dim(dataset), "\n")
cat("\nMissing Values After Cleaning:\n")
print(colSums(is.na(dataset)))
cat("\nRatings Distribution:\n")
print(table(dataset$Ratings))


# --------------------------
# EXPLORATORY DATA ANALYSIS
# --------------------------

# Overall Ratings Distribution
ggplot(dataset, aes(x = Ratings, fill = Ratings)) +
  geom_bar(width = 0.6) +
  scale_fill_manual(values = c("Low" = "#FF6B6B", "Medium" = "#FFD93D", "High" = "#6BCB77")) +
  geom_text(stat = "count", aes(label = after_stat(count)), vjust = -0.4, size = 4) +
  labs(title = "Overall Distribution of Customer Ratings",
       x = "Rating", y = "Count") +
  theme_minimal() +
  theme(legend.position = "none")
ggsave("plots/EDA/EDA_01_Overall_Ratings_Distribution.png",
       width = 8, height = 5, dpi = 150)
cat("Saved: EDA_01_Overall_Ratings_Distribution.png\n")


# ==============================================================
# OBJECTIVE 1 - Nitesh Ghimire, NP070563
# Hypothesis 1: Customers belonging to premium or high-value
# segments tend to give higher ratings compared to lower-value
# segments, reflecting greater satisfaction with products.
#
# Objective 1: To evaluate the relationship between customer
#              segment and product ratings.
# ==============================================================

# Analysis 1-1: Is there a significant difference in ratings
#               across different customer segments?
seg_summary <- dataset %>%
  group_by(Customer_Segment) %>%
  summarise(
    Count        = n(),
    Mean_Rating  = round(mean(Ratings_Num), 3),
    Median       = median(Ratings_Num),
    SD           = round(sd(Ratings_Num), 3)
  )
print(seg_summary)

ggplot(seg_summary, aes(x = reorder(Customer_Segment, -Mean_Rating),
                        y = Mean_Rating, fill = Customer_Segment)) +
  geom_bar(stat = "identity", width = 0.6) +
  geom_text(aes(label = Mean_Rating), vjust = -0.4, size = 4) +
  labs(title    = "Average Product Ratings by Customer Segment",
       subtitle = "Objective 1 - Nitesh Ghimire, NP070563",
       x        = "Customer Segment", y = "Mean Rating (1=Low, 2=Med, 3=High)") +
  theme_minimal() +
  theme(legend.position = "none")
ggsave("plots/Objective1_NP070563_Nitesh_Ghimire/Obj1_Analysis1-1_BarChart_AvgRating_by_CustomerSegment.png",
       width = 8, height = 5, dpi = 150)
cat("Saved: Obj1_Analysis1-1_BarChart_AvgRating_by_CustomerSegment.png\n")

# Analysis 1-2: Is customer segment a statistically significant
#               predictor of ratings? (One-Way ANOVA)
anova_seg <- aov(Ratings_Num ~ Customer_Segment, data = dataset)
cat("\n--- ANOVA: Customer Segment vs Ratings ---\n")
print(summary(anova_seg))

cat("\n--- Tukey Post-hoc Test ---\n")
print(TukeyHSD(anova_seg))

ggplot(dataset, aes(x = Customer_Segment, y = Ratings_Num, fill = Customer_Segment)) +
  geom_boxplot(outlier.colour = "red", outlier.shape = 16) +
  labs(title    = "Rating Distribution by Customer Segment",
       subtitle = "Objective 1 - Nitesh Ghimire, NP070563",
       x        = "Customer Segment", y = "Rating (1=Low, 2=Med, 3=High)") +
  theme_minimal() +
  theme(legend.position = "none")
ggsave("plots/Objective1_NP070563_Nitesh_Ghimire/Obj1_Analysis1-2_BoxPlot_RatingDistribution_by_CustomerSegment.png",
       width = 8, height = 5, dpi = 150)
cat("Saved: Obj1_Analysis1-2_BoxPlot_RatingDistribution_by_CustomerSegment.png\n")

# Analysis 1-3: What proportion of each rating class falls in each segment?
ggplot(dataset, aes(x = Customer_Segment, fill = Ratings)) +
  geom_bar(position = "fill") +
  scale_y_continuous(labels = scales::percent) +
  scale_fill_manual(values = c("Low" = "#FF6B6B", "Medium" = "#FFD93D", "High" = "#6BCB77")) +
  labs(title    = "Proportion of Rating Classes by Customer Segment",
       subtitle = "Objective 1 - Nitesh Ghimire, NP070563",
       x        = "Customer Segment", y = "Proportion", fill = "Rating") +
  theme_minimal()
ggsave("plots/Objective1_NP070563_Nitesh_Ghimire/Obj1_Analysis1-3_StackedBar_RatingClass_Proportion_by_Segment.png",
       width = 8, height = 5, dpi = 150)
cat("Saved: Obj1_Analysis1-3_StackedBar_RatingClass_Proportion_by_Segment.png\n")


# ==============================================================
# OBJECTIVE 2 - Suman Upreti, NP070610
# Hypothesis 2: Customers from higher income brackets spend more
# and give higher ratings as they tend to purchase premium products
# that meet their quality expectations.
#
# Objective 2: To investigate the influence of income level and
#              spending behaviour on product ratings.
# ==============================================================

# Analysis 2-1: Do customers with higher income give higher average ratings?
income_summary <- dataset %>%
  group_by(Income) %>%
  summarise(
    Count        = n(),
    Mean_Rating  = round(mean(Ratings_Num), 3),
    Mean_Amount  = round(mean(Amount), 2)
  )
print(income_summary)

ggplot(income_summary, aes(x = reorder(Income, -Mean_Rating),
                           y = Mean_Rating, fill = Income)) +
  geom_bar(stat = "identity", width = 0.6) +
  geom_text(aes(label = Mean_Rating), vjust = -0.4, size = 4) +
  labs(title    = "Average Ratings by Income Bracket",
       subtitle = "Objective 2 - Suman Upreti, NP070610",
       x        = "Income Level", y = "Mean Rating (1=Low, 2=Med, 3=High)") +
  theme_minimal() +
  theme(legend.position = "none")
ggsave("plots/Objective2_NP070610_Suman_Upreti/Obj2_Analysis2-1_BarChart_AvgRating_by_IncomeBracket.png",
       width = 8, height = 5, dpi = 150)
cat("Saved: Obj2_Analysis2-1_BarChart_AvgRating_by_IncomeBracket.png\n")

# Analysis 2-2: Is there a correlation between amount spent and ratings?
cor_result <- cor(dataset$Amount_norm, dataset$Ratings_Num, method = "pearson")
print(paste("Pearson Correlation (Amount vs Ratings):", round(cor_result, 4)))

ggplot(dataset, aes(x = Amount_norm, y = Ratings_Num)) +
  geom_point(alpha = 0.2, color = "#4472C4") +
  geom_smooth(method = "lm", col = "red", se = TRUE) +
  labs(title    = "Relationship between Amount Spent and Ratings",
       subtitle = paste0("Objective 2 - Suman Upreti, NP070610  |  r = ", round(cor_result, 3)),
       x        = "Amount Spent (Normalised)", y = "Rating (1=Low, 2=Med, 3=High)") +
  theme_minimal()
ggsave("plots/Objective2_NP070610_Suman_Upreti/Obj2_Analysis2-2_ScatterPlot_AmountSpent_vs_Ratings.png",
       width = 8, height = 5, dpi = 150)
cat("Saved: Obj2_Analysis2-2_ScatterPlot_AmountSpent_vs_Ratings.png\n")

# Analysis 2-3: Does income moderate spending vs ratings? (Linear Regression)
lm_income <- lm(Ratings_Num ~ Amount_norm + Income, data = dataset)
cat("\n--- Linear Regression: Amount + Income on Ratings ---\n")
print(summary(lm_income))

ggplot(data.frame(Fitted = lm_income$fitted.values, Residuals = lm_income$residuals),
       aes(x = Fitted, y = Residuals)) +
  geom_point(alpha = 0.2, color = "#70AD47") +
  geom_smooth(method = "lm", col = "red") +
  labs(title    = "Residual Plot - Income & Spending Model",
       subtitle = "Objective 2 - Suman Upreti, NP070610",
       x        = "Fitted Values", y = "Residuals") +
  theme_minimal()
ggsave("plots/Objective2_NP070610_Suman_Upreti/Obj2_Analysis2-3_ResidualPlot_LinearRegression_Income_Spending.png",
       width = 8, height = 5, dpi = 150)
cat("Saved: Obj2_Analysis2-3_ResidualPlot_LinearRegression_Income_Spending.png\n")


# ==============================================================
# OBJECTIVE 3 - Salina Neupane, NP070620
# Hypothesis 3: Certain product categories and brands consistently
# receive higher ratings than others, indicating that product type
# is a significant factor in determining customer satisfaction.
#
# Objective 3: To analyse the impact of product category and brand
#              on customer ratings.
# ==============================================================

# Analysis 3-1: Which product categories receive the highest average ratings?
cat_summary <- dataset %>%
  group_by(Product_Category) %>%
  summarise(Count = n(), Mean_Rating = round(mean(Ratings_Num), 3)) %>%
  arrange(desc(Mean_Rating))
print(cat_summary)

ggplot(cat_summary, aes(x = reorder(Product_Category, Mean_Rating),
                        y = Mean_Rating, fill = Mean_Rating)) +
  geom_bar(stat = "identity") +
  coord_flip() +
  scale_fill_gradient(low = "#FFD93D", high = "#C00000") +
  geom_text(aes(label = Mean_Rating), hjust = -0.2, size = 3.5) +
  labs(title    = "Average Ratings by Product Category",
       subtitle = "Objective 3 - Salina Neupane, NP070620",
       x        = "Product Category", y = "Mean Rating") +
  theme_minimal()
ggsave("plots/Objective3_NP070620_Salina_Neupane/Obj3_Analysis3-1_BarChart_AvgRating_by_ProductCategory.png",
       width = 9, height = 6, dpi = 150)
cat("Saved: Obj3_Analysis3-1_BarChart_AvgRating_by_ProductCategory.png\n")

# Analysis 3-2: Is the difference across categories significant? (Kruskal-Wallis)
kw_result <- kruskal.test(Ratings_Num ~ Product_Category, data = dataset)
print(kw_result)

ggplot(dataset, aes(x = Product_Category, y = Ratings_Num, fill = Product_Category)) +
  geom_boxplot(outlier.size = 0.5) +
  coord_flip() +
  labs(title    = "Ratings Distribution per Product Category",
       subtitle = "Objective 3 - Salina Neupane, NP070620",
       x        = "Product Category", y = "Rating (1=Low, 2=Med, 3=High)") +
  theme_minimal() +
  theme(legend.position = "none")
ggsave("plots/Objective3_NP070620_Salina_Neupane/Obj3_Analysis3-2_BoxPlot_RatingDistribution_by_ProductCategory.png",
       width = 9, height = 6, dpi = 150)
cat("Saved: Obj3_Analysis3-2_BoxPlot_RatingDistribution_by_ProductCategory.png\n")

# Analysis 3-3: Which product brands are the top rated?
brand_summary <- dataset %>%
  group_by(Product_Brand) %>%
  summarise(Count = n(), Mean_Rating = round(mean(Ratings_Num), 3)) %>%
  filter(Count >= 10) %>%
  arrange(desc(Mean_Rating)) %>%
  head(10)
print(brand_summary)

ggplot(brand_summary, aes(x = reorder(Product_Brand, Mean_Rating),
                          y = Mean_Rating, fill = Mean_Rating)) +
  geom_bar(stat = "identity") +
  coord_flip() +
  scale_fill_gradient(low = "#9DC3E6", high = "#2E75B6") +
  geom_text(aes(label = Mean_Rating), hjust = -0.2, size = 3.5) +
  labs(title    = "Top 10 Highest-Rated Product Brands",
       subtitle = "Objective 3 - Salina Neupane, NP070620",
       x        = "Product Brand", y = "Mean Rating") +
  theme_minimal()
ggsave("plots/Objective3_NP070620_Salina_Neupane/Obj3_Analysis3-3_BarChart_Top10_Rated_ProductBrands.png",
       width = 9, height = 6, dpi = 150)
cat("Saved: Obj3_Analysis3-3_BarChart_Top10_Rated_ProductBrands.png\n")


# ==============================================================
# OBJECTIVE 4 - Sudip Kumar Singh, NP070607
# Hypothesis 4: Customers who use faster shipping methods and
# convenient payment options tend to give higher ratings as the
# overall purchase experience influences customer satisfaction.
#
# Objective 4: To examine how shipping method and payment method
#              affect customer ratings.
# ==============================================================

# Analysis 4-1: Do different shipping methods result in different ratings?
ship_summary <- dataset %>%
  group_by(Shipping_Method) %>%
  summarise(Count = n(), Mean_Rating = round(mean(Ratings_Num), 3))
print(ship_summary)

anova_ship <- aov(Ratings_Num ~ Shipping_Method, data = dataset)
cat("\n--- ANOVA: Shipping Method vs Ratings ---\n")
print(summary(anova_ship))

ggplot(dataset, aes(x = Shipping_Method, y = Ratings_Num, fill = Shipping_Method)) +
  geom_boxplot(outlier.colour = "darkred", outlier.shape = 16) +
  stat_summary(fun = mean, geom = "point", shape = 18, size = 4, color = "black") +
  labs(title    = "Ratings Distribution by Shipping Method",
       subtitle = "Objective 4 - Sudip Kumar Singh, NP070607",
       x        = "Shipping Method", y = "Rating (1=Low, 2=Med, 3=High)") +
  theme_minimal() +
  theme(legend.position = "none")
ggsave("plots/Objective4_NP070607_Sudip_Kumar_Singh/Obj4_Analysis4-1_BoxPlot_Ratings_by_ShippingMethod.png",
       width = 8, height = 5, dpi = 150)
cat("Saved: Obj4_Analysis4-1_BoxPlot_Ratings_by_ShippingMethod.png\n")

# Analysis 4-2: Does payment method significantly affect ratings?
pay_summary <- dataset %>%
  group_by(Payment_Method) %>%
  summarise(Count = n(), Mean_Rating = round(mean(Ratings_Num), 3))
print(pay_summary)

anova_pay <- aov(Ratings_Num ~ Payment_Method, data = dataset)
cat("\n--- ANOVA: Payment Method vs Ratings ---\n")
print(summary(anova_pay))

ggplot(pay_summary, aes(x = reorder(Payment_Method, -Mean_Rating),
                        y = Mean_Rating, fill = Payment_Method)) +
  geom_bar(stat = "identity", width = 0.6) +
  geom_text(aes(label = Mean_Rating), vjust = -0.4, size = 4) +
  labs(title    = "Average Ratings by Payment Method",
       subtitle = "Objective 4 - Sudip Kumar Singh, NP070607",
       x        = "Payment Method", y = "Mean Rating") +
  theme_minimal() +
  theme(legend.position = "none")
ggsave("plots/Objective4_NP070607_Sudip_Kumar_Singh/Obj4_Analysis4-2_BarChart_AvgRating_by_PaymentMethod.png",
       width = 8, height = 5, dpi = 150)
cat("Saved: Obj4_Analysis4-2_BarChart_AvgRating_by_PaymentMethod.png\n")

# Analysis 4-3: Is there an association between shipping and payment method?
ship_pay_table <- table(dataset$Shipping_Method, dataset$Payment_Method)
chisq_result <- chisq.test(ship_pay_table)
print(chisq_result)

combo_summary <- dataset %>%
  group_by(Shipping_Method, Payment_Method) %>%
  summarise(Mean_Rating = round(mean(Ratings_Num), 3), .groups = "drop")

ggplot(combo_summary, aes(x = Payment_Method, y = Shipping_Method, fill = Mean_Rating)) +
  geom_tile(color = "white", linewidth = 0.8) +
  geom_text(aes(label = Mean_Rating), size = 4) +
  scale_fill_gradient(low = "#FFDDC1", high = "#C00000") +
  labs(title    = "Heatmap: Mean Ratings by Shipping & Payment Method",
       subtitle = "Objective 4 - Sudip Kumar Singh, NP070607",
       x        = "Payment Method", y = "Shipping Method", fill = "Mean Rating") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 30, hjust = 1))
ggsave("plots/Objective4_NP070607_Sudip_Kumar_Singh/Obj4_Analysis4-3_Heatmap_Ratings_Shipping_vs_Payment.png",
       width = 9, height = 6, dpi = 150)
cat("Saved: Obj4_Analysis4-3_Heatmap_Ratings_Shipping_vs_Payment.png\n")


# ==============================================================
# ADDITIONAL FEATURES
# ==============================================================

# Extra Feature 1
# Correlation Analysis
# How do Age, Total Purchases, and Amount relate to Ratings?
cor_matrix <- cor(
  dataset[, c("Age_norm", "Total_Purchases_norm", "Amount_norm", "Ratings_Num")],
  use = "complete.obs"
)
colnames(cor_matrix) <- c("Age", "Total Purchases", "Amount", "Ratings")
rownames(cor_matrix) <- c("Age", "Total Purchases", "Amount", "Ratings")
cat("\n--- Correlation Matrix ---\n")
print(round(cor_matrix, 3))

cor_df <- as.data.frame(as.table(cor_matrix))
ggplot(cor_df, aes(x = Var1, y = Var2, fill = Freq)) +
  geom_tile(color = "white") +
  geom_text(aes(label = round(Freq, 2)), size = 4) +
  scale_fill_gradient2(low = "#C00000", mid = "white", high = "#4472C4",
                       midpoint = 0, limits = c(-1, 1)) +
  labs(title    = "Correlation Heatmap - Numeric Variables vs Ratings",
       subtitle = "Extra Feature 1 - Correlation Analysis",
       x = "", y = "", fill = "Correlation") +
  theme_minimal()
ggsave("plots/ExtraFeature1_Correlation/Extra1_CorrelationHeatmap_Numeric_Variables_vs_Ratings.png",
       width = 7, height = 6, dpi = 150)
cat("Saved: Extra1_CorrelationHeatmap_Numeric_Variables_vs_Ratings.png\n")


# Extra Feature 2
# Decision Tree: Classifying Ratings (Low / Medium / High)

dt_data <- dataset[, c("Age_norm", "Gender", "Income", "Customer_Segment",
                        "Total_Purchases_norm", "Amount_norm",
                        "Product_Category", "Shipping_Method",
                        "Payment_Method", "Ratings")]
dt_data <- na.omit(dt_data)

set.seed(123)
train_idx <- sample(1:nrow(dt_data), 0.8 * nrow(dt_data))
dt_train  <- dt_data[train_idx, ]
dt_test   <- dt_data[-train_idx, ]
cat("\nTraining rows:", nrow(dt_train), " | Testing rows:", nrow(dt_test), "\n")

dt_model <- rpart(
  Ratings ~ .,
  data    = dt_train,
  method  = "class",
  control = rpart.control(maxdepth = 5, minsplit = 50, cp = 0.001)
)

cat("\n--- Decision Tree Summary ---\n")
print(dt_model)

if (nrow(dt_model$frame) <= 1) {
  cat("WARNING: Tree has no splits. Lowering cp further...\n")
  dt_model <- rpart(Ratings ~ ., data = dt_train, method = "class",
                    control = rpart.control(maxdepth = 5, minsplit = 20, cp = 0.0001))
}

# Save Decision Tree plot using png() because rpart.plot is base R graphics
png("plots/ExtraFeature2_DecisionTree/Extra2_DecisionTree_Predict_RatingClass.png",
    width = 1200, height = 800, res = 120)
rpart.plot(
  dt_model,
  type          = 4,
  extra         = 104,
  fallen.leaves = TRUE,
  box.palette   = "RdYlGn",
  main          = "Decision Tree: Predicting Customer Ratings (Extra Feature 2)"
)
dev.off()
cat("Saved: Extra2_DecisionTree_Predict_RatingClass.png\n")

# Evaluate accuracy on test set
dt_pred     <- predict(dt_model, dt_test, type = "class")
dt_conf     <- table(Predicted = dt_pred, Actual = dt_test$Ratings)
dt_accuracy <- round(sum(diag(dt_conf)) / sum(dt_conf) * 100, 2)
cat("\n--- Confusion Matrix (Decision Tree) ---\n")
print(dt_conf)
print(paste("Decision Tree Accuracy:", dt_accuracy, "%"))

# Variable Importance bar chart
imp <- dt_model$variable.importance
if (!is.null(imp) && length(imp) > 0) {
  imp_df <- data.frame(Feature = names(imp), Importance = as.numeric(imp))
  imp_df <- imp_df[order(-imp_df$Importance), ]

  ggplot(imp_df, aes(x = reorder(Feature, Importance), y = Importance, fill = Importance)) +
    geom_bar(stat = "identity") +
    coord_flip() +
    scale_fill_gradient(low = "#9DC3E6", high = "#C00000") +
    geom_text(aes(label = round(Importance, 1)), hjust = -0.2, size = 3.5) +
    labs(title    = "Variable Importance - Decision Tree",
         subtitle = "Extra Feature 2: Which features drive Ratings?",
         x        = "Feature", y = "Importance Score") +
    theme_minimal() +
    theme(legend.position = "none")
  ggsave("plots/ExtraFeature2_DecisionTree/Extra2_VariableImportance_DecisionTree.png",
         width = 8, height = 5, dpi = 150)
  cat("Saved: Extra2_VariableImportance_DecisionTree.png\n")
} else {
  cat("No variable importance available - tree may have no splits.\n")
}


# Extra Feature 3
# Time Series Analysis: Monthly and Yearly Purchase Trends

monthly_summary <- dataset %>%
  group_by(Month_Num) %>%
  summarise(Transactions = n(), Mean_Rating = round(mean(Ratings_Num), 3)) %>%
  filter(!is.na(Month_Num)) %>%
  arrange(Month_Num)

cat("\n--- Monthly Purchase Summary ---\n")
print(monthly_summary)

ggplot(monthly_summary, aes(x = Month_Num, y = Transactions)) +
  geom_line(color = "#4472C4", linewidth = 1.2) +
  geom_point(color = "#4472C4", size = 3) +
  geom_text(aes(label = Transactions), vjust = -0.8, size = 3.5) +
  scale_x_continuous(breaks = 1:12, labels = month.abb) +
  labs(title    = "Total Customer Transactions per Month",
       subtitle = "Extra Feature 3 - Time Series Analysis",
       x        = "Month", y = "Number of Transactions") +
  theme_minimal()
ggsave("plots/ExtraFeature3_TimeSeries/Extra3_LineChart_Monthly_Transactions.png",
       width = 9, height = 5, dpi = 150)
cat("Saved: Extra3_LineChart_Monthly_Transactions.png\n")

ggplot(monthly_summary, aes(x = Month_Num, y = Mean_Rating)) +
  geom_line(color = "#ED7D31", linewidth = 1.2) +
  geom_point(color = "#ED7D31", size = 3) +
  geom_text(aes(label = Mean_Rating), vjust = -0.8, size = 3.5) +
  scale_x_continuous(breaks = 1:12, labels = month.abb) +
  labs(title    = "Average Customer Ratings per Month",
       subtitle = "Extra Feature 3 - Time Series Analysis",
       x        = "Month", y = "Mean Rating (1=Low, 2=Med, 3=High)") +
  theme_minimal()
ggsave("plots/ExtraFeature3_TimeSeries/Extra3_LineChart_Monthly_AvgRatings.png",
       width = 9, height = 5, dpi = 150)
cat("Saved: Extra3_LineChart_Monthly_AvgRatings.png\n")

yearly_summary <- dataset %>%
  group_by(Year) %>%
  summarise(Transactions = n(), Mean_Rating = round(mean(Ratings_Num), 3)) %>%
  filter(!is.na(Year)) %>%
  arrange(Year)

cat("\n--- Yearly Purchase Summary ---\n")
print(yearly_summary)

ggplot(yearly_summary, aes(x = factor(Year), y = Transactions, fill = factor(Year))) +
  geom_bar(stat = "identity", width = 0.6) +
  geom_text(aes(label = Transactions), vjust = -0.4, size = 4) +
  labs(title    = "Total Transactions per Year",
       subtitle = "Extra Feature 3 - Time Series Analysis",
       x        = "Year", y = "Transactions") +
  theme_minimal() +
  theme(legend.position = "none")
ggsave("plots/ExtraFeature3_TimeSeries/Extra3_BarChart_Yearly_Transactions.png",
       width = 7, height = 5, dpi = 150)
cat("Saved: Extra3_BarChart_Yearly_Transactions.png\n")

heatmap_data <- dataset %>%
  group_by(Year, Month_Num) %>%
  summarise(Transactions = n(), .groups = "drop") %>%
  filter(!is.na(Year) & !is.na(Month_Num))

ggplot(heatmap_data, aes(x = factor(Month_Num, levels = 1:12, labels = month.abb),
                         y = factor(Year), fill = Transactions)) +
  geom_tile(color = "white", linewidth = 0.5) +
  geom_text(aes(label = Transactions), size = 3.5) +
  scale_fill_gradient(low = "#C6EFCE", high = "#006100") +
  labs(title    = "Heatmap: Transactions by Month and Year",
       subtitle = "Extra Feature 3 - Time Series Analysis",
       x        = "Month", y = "Year", fill = "Transactions") +
  theme_minimal()
ggsave("plots/ExtraFeature3_TimeSeries/Extra3_Heatmap_Transactions_by_Month_and_Year.png",
       width = 10, height = 5, dpi = 150)
cat("Saved: Extra3_Heatmap_Transactions_by_Month_and_Year.png\n")


# Extra Feature 4
# Spending Group Detection (Percentile-Based)
cat("\n===== EXTRA FEATURE 4: Spending Group Detection =====\n")

p05 <- quantile(dataset$Amount, 0.05, na.rm = TRUE)
p95 <- quantile(dataset$Amount, 0.95, na.rm = TRUE)

dataset$Spend_Group <- ifelse(dataset$Amount <= p05, "Low Spender (Bottom 5%)",
                       ifelse(dataset$Amount >= p95, "High Spender (Top 5%)",
                              "Normal Spender"))

cat("\n--- Spending Group Summary ---\n")
print(table(dataset$Spend_Group))
cat("Bottom 5% threshold:", round(p05, 2), "\n")
cat("Top 5% threshold   :", round(p95, 2), "\n")

ggplot(dataset, aes(x = Spend_Group, y = Amount, fill = Spend_Group)) +
  geom_boxplot(outlier.colour = "red", outlier.shape = 16, outlier.size = 1) +
  scale_fill_manual(values = c(
    "Low Spender (Bottom 5%)"  = "#FF6B6B",
    "Normal Spender"           = "#4472C4",
    "High Spender (Top 5%)"    = "#6BCB77")) +
  labs(title    = "Amount Spent by Customer Spending Group",
       subtitle = "Extra Feature 4 - Percentile-Based Spending Detection",
       x        = "Spending Group", y = "Amount Spent") +
  theme_minimal() +
  theme(legend.position = "none")
ggsave("plots/ExtraFeature4_SpendingGroup/Extra4_BoxPlot_Amount_by_SpendingGroup.png",
       width = 8, height = 5, dpi = 150)
cat("Saved: Extra4_BoxPlot_Amount_by_SpendingGroup.png\n")

ggplot(dataset, aes(x = Total_Purchases_norm, y = Amount_norm, color = Spend_Group)) +
  geom_point(alpha = 0.3, size = 1.5) +
  scale_color_manual(values = c(
    "Low Spender (Bottom 5%)"  = "#FF6B6B",
    "Normal Spender"           = "#4472C4",
    "High Spender (Top 5%)"    = "#6BCB77")) +
  labs(title    = "Total Purchases vs Amount Spent - Spending Groups",
       subtitle = "Extra Feature 4 - Green = High, Blue = Normal, Red = Low",
       x        = "Total Purchases (Normalised)",
       y        = "Amount Spent (Normalised)",
       color    = "Spending Group") +
  theme_minimal()
ggsave("plots/ExtraFeature4_SpendingGroup/Extra4_ScatterPlot_Purchases_vs_Amount_by_SpendingGroup.png",
       width = 9, height = 6, dpi = 150)
cat("Saved: Extra4_ScatterPlot_Purchases_vs_Amount_by_SpendingGroup.png\n")

spend_rating <- dataset %>%
  group_by(Spend_Group) %>%
  summarise(
    Count       = n(),
    Mean_Rating = round(mean(Ratings_Num), 3),
    Median      = median(Ratings_Num),
    SD          = round(sd(Ratings_Num), 3)
  )
cat("\n--- Ratings by Spending Group ---\n")
print(spend_rating)

ggplot(spend_rating, aes(x = reorder(Spend_Group, -Mean_Rating),
                         y = Mean_Rating, fill = Spend_Group)) +
  geom_bar(stat = "identity", width = 0.6) +
  geom_text(aes(label = Mean_Rating), vjust = -0.4, size = 4) +
  scale_fill_manual(values = c(
    "Low Spender (Bottom 5%)"  = "#FF6B6B",
    "Normal Spender"           = "#4472C4",
    "High Spender (Top 5%)"    = "#6BCB77")) +
  labs(title    = "Average Ratings by Spending Group",
       subtitle = "Extra Feature 4 - Do high spenders rate differently?",
       x        = "Spending Group", y = "Mean Rating (1=Low, 2=Med, 3=High)") +
  theme_minimal() +
  theme(legend.position = "none")
ggsave("plots/ExtraFeature4_SpendingGroup/Extra4_BarChart_AvgRatings_by_SpendingGroup.png",
       width = 8, height = 5, dpi = 150)
cat("Saved: Extra4_BarChart_AvgRatings_by_SpendingGroup.png\n")

spend_cat <- dataset %>%
  group_by(Product_Category, Spend_Group) %>%
  summarise(Count = n(), .groups = "drop")

ggplot(spend_cat, aes(x = Product_Category, y = Count, fill = Spend_Group)) +
  geom_bar(stat = "identity", position = "dodge") +
  scale_fill_manual(values = c(
    "Low Spender (Bottom 5%)"  = "#FF6B6B",
    "Normal Spender"           = "#4472C4",
    "High Spender (Top 5%)"    = "#6BCB77")) +
  coord_flip() +
  labs(title    = "Spending Groups by Product Category",
       subtitle = "Extra Feature 4 - Which categories attract high spenders?",
       x        = "Product Category", y = "Count", fill = "Spending Group") +
  theme_minimal()
ggsave("plots/ExtraFeature4_SpendingGroup/Extra4_BarChart_SpendingGroup_by_ProductCategory.png",
       width = 10, height = 6, dpi = 150)
cat("Saved: Extra4_BarChart_SpendingGroup_by_ProductCategory.png\n")

anova_spend <- aov(Ratings_Num ~ Spend_Group, data = dataset)
cat("\n--- ANOVA: Spending Group vs Ratings ---\n")
print(summary(anova_spend))

cat("\n--- Tukey Post-hoc Test: Spending Groups ---\n")
print(TukeyHSD(anova_spend))


# --------------------------
# SAVE PROCESSED DATASET
# --------------------------
write.csv(dataset, "processed_retail_data.csv", row.names = FALSE)


# ==============================================================
# SUMMARY OF ALL SAVED PLOTS
# ==============================================================
cat("\n")
cat("=======================================================\n")
cat("ALL DIAGRAMS SAVED SUCCESSFULLY\n")
cat("=======================================================\n")
cat("Folder structure:\n")
cat("  plots/\n")
cat("  |-- EDA/\n")
cat("  |   |-- EDA_01_Overall_Ratings_Distribution.png\n")
cat("  |-- Objective1_NP070563_Nitesh_Ghimire/\n")
cat("  |   |-- Obj1_Analysis1-1_BarChart_AvgRating_by_CustomerSegment.png\n")
cat("  |   |-- Obj1_Analysis1-2_BoxPlot_RatingDistribution_by_CustomerSegment.png\n")
cat("  |   |-- Obj1_Analysis1-3_StackedBar_RatingClass_Proportion_by_Segment.png\n")
cat("  |-- Objective2_NP070610_Suman_Upreti/\n")
cat("  |   |-- Obj2_Analysis2-1_BarChart_AvgRating_by_IncomeBracket.png\n")
cat("  |   |-- Obj2_Analysis2-2_ScatterPlot_AmountSpent_vs_Ratings.png\n")
cat("  |   |-- Obj2_Analysis2-3_ResidualPlot_LinearRegression_Income_Spending.png\n")
cat("  |-- Objective3_NP070620_Salina_Neupane/\n")
cat("  |   |-- Obj3_Analysis3-1_BarChart_AvgRating_by_ProductCategory.png\n")
cat("  |   |-- Obj3_Analysis3-2_BoxPlot_RatingDistribution_by_ProductCategory.png\n")
cat("  |   |-- Obj3_Analysis3-3_BarChart_Top10_Rated_ProductBrands.png\n")
cat("  |-- Objective4_NP070607_Sudip_Kumar_Singh/\n")
cat("  |   |-- Obj4_Analysis4-1_BoxPlot_Ratings_by_ShippingMethod.png\n")
cat("  |   |-- Obj4_Analysis4-2_BarChart_AvgRating_by_PaymentMethod.png\n")
cat("  |   |-- Obj4_Analysis4-3_Heatmap_Ratings_Shipping_vs_Payment.png\n")
cat("  |-- ExtraFeature1_Correlation/\n")
cat("  |   |-- Extra1_CorrelationHeatmap_Numeric_Variables_vs_Ratings.png\n")
cat("  |-- ExtraFeature2_DecisionTree/\n")
cat("  |   |-- Extra2_DecisionTree_Predict_RatingClass.png\n")
cat("  |   |-- Extra2_VariableImportance_DecisionTree.png\n")
cat("  |-- ExtraFeature3_TimeSeries/\n")
cat("  |   |-- Extra3_LineChart_Monthly_Transactions.png\n")
cat("  |   |-- Extra3_LineChart_Monthly_AvgRatings.png\n")
cat("  |   |-- Extra3_BarChart_Yearly_Transactions.png\n")
cat("  |   |-- Extra3_Heatmap_Transactions_by_Month_and_Year.png\n")
cat("  |-- ExtraFeature4_SpendingGroup/\n")
cat("      |-- Extra4_BoxPlot_Amount_by_SpendingGroup.png\n")
cat("      |-- Extra4_ScatterPlot_Purchases_vs_Amount_by_SpendingGroup.png\n")
cat("      |-- Extra4_BarChart_AvgRatings_by_SpendingGroup.png\n")
cat("      |-- Extra4_BarChart_SpendingGroup_by_ProductCategory.png\n")
cat("=======================================================\n")
cat("Total plots saved: 22\n")
cat("=======================================================\n")

# ==============================================================
# END OF SCRIPT
# ==============================================================
cat("\n===== Analysis Complete =====\n")
