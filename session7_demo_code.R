library(knitr)
library(tidyverse)
library(here)
library(tidyverse)
library(fixest)
library(rpart)
library(rpart.plot)
library(caret)

##---------------------------------------------------------------------
# Logit regression and predicted probabilities

hmda <- read_csv("Hmda.csv")
#summary(hmda) --- if you are not familiar with the dataset
hmda$deny <- factor(hmda$deny, levels = c("no", "yes"))
hmda$deny <-as.numeric(hmda$deny)-1

hmda$black <- factor(hmda$black, levels = c("no", "yes"))
hmda$black <-as.numeric(hmda$black)-1

deny_logit <- glm(deny ~ dir, 
                 family = binomial(link = "logit"),
                 data=hmda)

prediction_grid <-data.frame(dir = seq(0, 3, 0.01))
prediction_grid$y_logit <- predict(deny_logit, prediction_grid, type = "response")

ggplot() +
  geom_hline(
    yintercept = c(0, 1),
    linetype = "dashed", colour = "darkred"
  ) +
  geom_point(
    data = hmda, aes(dir, deny),
    alpha = 0.25, size = 1.5, colour = "grey40"
  ) +
  geom_line(
    data = prediction_grid, aes(dir, y_logit),
    colour = "steelblue", linewidth = 1.1
  ) +
  labs(
    title = "Predicted Probability of Mortgage Denial Probability (Logit)",
    x = "Payment-to-income ratio (dir)",
    y = "Observed denial / predicted probability"
  ) +
  theme_minimal()

# Logit regression with race and a predicted probability difference

deny_logit_race <- glm(deny ~ dir + black, 
                 family = binomial(link = "logit"),
                 data=hmda)

summary(deny_logit)

summary(deny_logit_race)

prob <-predict(deny_logit_race, 
               newdata= data.frame("dir" = c(0.3,0.3),"black"=c(0, 1)),
               type = "response")

diff(prob)

# Probit regression and predicted probabilities

deny_probit <- glm(deny ~ dir, 
                 family = binomial(link = "probit"),
                 data=hmda)

prediction_grid$y_probit <- predict(deny_probit, prediction_grid, type = "response")

ggplot() +
  geom_hline(
    yintercept = c(0, 1),
    linetype = "dashed", colour = "darkred"
  ) +
  geom_point(
    data = hmda, aes(dir, deny),
    alpha = 0.25, size = 1.5, colour = "grey40"
  ) +
  geom_line(
    data = prediction_grid, aes(dir, y_probit),
    colour = "steelblue", linewidth = 1.1
  ) +
  labs(
    title = "Predicted Probability of Mortgage Denial (Probit)",
    x = "Payment-to-income ratio (dir)",
    y = "Observed denial / predicted probability"
  ) +
  theme_minimal()

##---------------------------------------------------------------------
# Instrumental variables (IV)


# Load the course census data into an object named census before running.
reg_iv <- feols(
  divorce ~ pop | region | marriage ~ popurban,
  data = census,
  vcov = "hetero"
)
# First stage
summary(reg_iv, stage =1) 
# Second stage
summary(reg_iv, stage =2)  

##-------------------------------------------------------------------
# Split the diamonds data

diamonds <- read_csv("diamonds.csv")
set.seed(14)

train_rows <- sample.int(nrow(diamonds), floor(0.8 * nrow(diamonds)))
train <- diamonds[train_rows, ]  # Keep the selected rows
test <- diamonds[-train_rows, ]  # Keep all the remaining rows

c(training = nrow(train), test = nrow(test))

# Fit a linear regression and predict the price of a new diamond

price_fit <- lm(price ~ carat + cut + color + clarity, data = train)
baseline_price <- mean(train$price)

new_diamond <- tibble(
  carat = 0.9, cut = "Ideal", color = "G", clarity = "VS2"
)

predict(price_fit, new_diamond)

# Compare baseline and regression prediction errors

predicted_price <- predict(price_fit, test)

errors <- tibble(
  Baseline = test$price - baseline_price,
  Regression = test$price - predicted_price
)

bind_rows(
  summarise(errors, across(everything(), 
                           ~ mean(abs(.x)))),
  summarise(errors, across(everything(), 
                           ~ sqrt(mean(.x^2))))
) %>%
  mutate(metric = c("MAE", "RMSE"), .before = 1)

##---------------------------------------------------------------------
# Regression tree and a shared train/test split for the tree examples

diamond_tree <- rpart(
  price ~ carat + cut,
  data = train,
  method = "anova",
  control = rpart.control(maxdepth = 3)
)

# Regression tree with five-fold cross-validation

tc <- trainControl(method = "cv", number = 5)
diamond_tree_2 <- train(
  price ~ carat + cut,
  data = train,
  trControl = tc,
  method = "rpart",
  tuneGrid = expand.grid(cp = 0),
  control = rpart.control(maxdepth = 3)
)

diamond_tree_2$results     # Cross-validation results
diamond_tree_2$finalModel  # Final fitted rpart tree

# Plot both fitted trees

rpart.plot(diamond_tree, type = 3, extra = 0)
prp(diamond_tree_2$finalModel)

# Predict prices for five diamonds in the test set

new_diamonds <- test[1:5, c("carat", "cut")]

new_diamonds$predicted_price <- round(
  predict(diamond_tree, newdata = new_diamonds), 2
)
new_diamonds$actual_price <- test$price[1:5]

kable(new_diamonds, row.names = FALSE)
