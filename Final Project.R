library(ggplot2)
library(dplyr)
library(car)
library(glmnet)
library(tidyr)
# The dataset used is "Congressional Voting Records" from the UCI Machine Learning Repository
votes <- read.csv("C:/Users/Keia Strickland/OneDrive/Desktop/Work & School/Computer Science/Statistics with R/house-votes-84.csv") # Load dataset
str(votes) # Observe structure of dataset

colnames(votes) <- c(
  "Party",
  "Handicapped_Infants",
  "Water_Project_Cost_Sharing",
  "Adoption_Of_The_Budget_Resolution",
  "Physician_Fee_Freeze",
  "El_Salvador_Aid",
  "Religious_Groups_In_Schools",
  "Anti_Satellite_Test_Ban",
  "Aid_To_Nicaraguan_Contras",
  "Mx_Missile",
  "Immigration",
  "Synfuels_Corporation_Cutback",
  "Education_Spending",
  "Superfund_Right_To_Sue",
  "Crime",
  "Duty_Free_Exports",
  "Export_Administration_Act_South_Africa"
) # Give appropriate column names

# Convert votes to numeric
votes_numeric <- votes %>%
  mutate(across(-Party, ~ case_when(
    . == "y" ~ 1,
    . == "n" ~ 0,
    TRUE ~ NA_real_
  )))

# Clean data
votes_clean <- na.omit(votes_numeric)
str(votes_clean)

# Party as factor
votes_clean$Party <- as.factor(votes_clean$Party)

# Fit logistic regression model
# Coefficient signs:
# Positive coefficient -> "Yes" vote increases probability of being Republican
# Negative coefficient -> "Yes" vote increases probability of being Democrat
logit_model <- glm(Party ~., data = votes_clean, family = binomial)
summary(logit_model)

# View model accuracy
pred_logit <- ifelse(predict(logit_model, type="response") > 0.5, "republican", "democrat")
mean(pred_logit == votes_clean$Party)

# Observe multicollinear variables
vif(logit_model)

# Create matrix for Ridge Regression
x <- model.matrix(Party ~ ., data = votes_clean)[, -1]

# Response variable (convert to 0/1)
y <- ifelse(votes_clean$Party == "republican", 1, 0)

# Cross-validate (alpha = 0)
set.seed(123)
ridge_cv <- cv.glmnet(x, y, alpha = 0, family = "binomial")

# Extract the fitted ridge model
logit_model_refit <- ridge_cv$glmnet.fit

# View coefficients at optimal lambda
coef(ridge_cv, s = ridge_cv$lambda.min)

# View accuracy of Ridge Regression Model
pred_ridge <- predict(ridge_cv, newx = x, s = "lambda.min", type = "class")
mean(pred_ridge == y)

# Plots

plot(ridge_cv)
# Reshape the data to long format
votes_long <- votes_clean %>%
  pivot_longer(
    cols = -Party,
    names_to = "Issue",
    values_to = "Vote"
  )

# Calculate proportion of 'yes' votes per party and issue
votes_summary <- votes_long %>%
  group_by(Party, Issue) %>%
  summarise(Yes_Proportion = mean(Vote), .groups = "drop")

ggplot(votes_summary, aes(x = Issue, y = Yes_Proportion, fill = Party)) +
  geom_bar(stat = "identity", position = "dodge") +
  coord_flip() +  # Flip coordinates for better readability
  labs(
    title = "Proportion of 'Yes' Votes by Party and Issue",
    x = "Issue",
    y = "Proportion of Yes Votes"
  ) +
  scale_fill_manual(values = c("democrat" = "blue", "republican" = "red")) +
  theme_minimal()