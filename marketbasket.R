# --------------------------------------------
# Market Basket Analysis using Association Rule Mining
# --------------------------------------------

# Load libraries
library(arules)
library(arulesViz)
library(dplyr)
library(readr)
library(ggplot2)

# --------------------------------------------
# 1. Import Dataset
# --------------------------------------------
data <- read.csv("online-retai.csv", stringsAsFactors = FALSE)

# View dataset
head(data)
str(data)
summary(data)
colnames(data)

# --------------------------------------------
# 2. Data Preprocessing
# --------------------------------------------

# Remove missing values
data <- data %>%
  filter(!is.na(Description),
         !is.na(InvoiceNo),
         Description != "",
         InvoiceNo != "")

# Remove cancelled transactions
data <- data %>%
  filter(!grepl("^C", InvoiceNo))

# Remove invalid quantity and price
data <- data %>%
  filter(Quantity > 0, UnitPrice > 0)

# Remove extra spaces
data$Description <- trimws(data$Description)

# View cleaned data
head(data)
dim(data)

# --------------------------------------------
# 3. Exploratory Data Analysis (EDA)
# --------------------------------------------

# Item frequency count
item_freq <- data %>%
  count(Description, sort = TRUE)

# Top 10 items
head(item_freq, 10)

# Plot top 10 items
top10 <- head(item_freq, 10)

ggplot(top10, aes(x = reorder(Description, n), y = n)) +
  geom_bar(stat = "identity", fill = "steelblue") +
  coord_flip() +
  labs(title = "Top 10 Frequently Purchased Products",
       x = "Product",
       y = "Frequency")

# --------------------------------------------
# 4. Convert Data into Transaction Format
# --------------------------------------------

basket <- split(data$Description, data$InvoiceNo)
transactions <- as(basket, "transactions")

# Transaction summary
summary(transactions)

# View first 5 transactions
inspect(transactions[1:5])

# --------------------------------------------
# 5. Item Frequency Plot
# --------------------------------------------

itemFrequencyPlot(transactions,
                  topN = 20,
                  type = "absolute",
                  main = "Top 20 Items Frequency",
                  col = "darkgreen")

# --------------------------------------------
# 6. Apply Apriori Algorithm
# --------------------------------------------

rules <- apriori(transactions,
                 parameter = list(supp = 0.01,
                                  conf = 0.3,
                                  minlen = 2))

# Rule summary
summary(rules)

# View first 10 rules
inspect(rules[1:10])

# --------------------------------------------
# 7. Sort Rules by Lift
# --------------------------------------------

rules_lift <- sort(rules, by = "lift", decreasing = TRUE)

# View top 10 rules
inspect(rules_lift[1:10])

# --------------------------------------------
# 8. Filter Strong Rules
# --------------------------------------------

strong_rules <- subset(rules, lift > 1)
strong_rules <- sort(strong_rules, by = "confidence", decreasing = TRUE)

# View top strong rules
inspect(strong_rules[1:10])

# --------------------------------------------
# 9. Visualize Association Rules
# --------------------------------------------

# Scatter plot
plot(rules,
     method = "scatterplot",
     measure = c("support", "confidence"),
     shading = "lift")

# Graph plot
plot(strong_rules[1:20], method = "graph", engine = "htmlwidget")

# Grouped matrix plot
plot(strong_rules[1:20], method = "grouped")

# --------------------------------------------
# 10. Save Rules to CSV
# --------------------------------------------

rules_df <- as(rules, "data.frame")
write.csv(rules_df, "online-retai.csv", row.names = FALSE)

# --------------------------------------------
# 11. Final Output
# --------------------------------------------

cat("Market Basket Analysis Completed Successfully\n")
cat("Total Number of Transactions:", length(transactions), "\n")
cat("Total Number of Rules Generated:", length(rules), "\n")
cat("Top 5 Strong Rules:\n")
inspect(strong_rules[1:5])