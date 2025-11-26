library(HSAUR)
library(ggplot2)
data <- HSAUR::Forbes2000

ggplot(Forbes2000, aes(x = category)) +
  geom_bar(fill = "steelblue") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 90, hjust = 1)) +
  labs(title = "Frequency of Categories", x = "Category", y = "Count")

ggplot(Forbes2000, aes(x = country)) +
  geom_bar(fill = "darkred") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 90, hjust = 1)) +
  labs(title = "Frequency of Countries", x = "Country", y = "Count")

library(dplyr)

#this is the function to keep top 4 countries and rest as others
keep_top <- function(x, n=4) {
  top_n <- names(sort(table(x), decreasing=TRUE))[1:n]
  new_x <- ifelse(x %in% top_n, as.character(x), "Others")
  return(factor(new_x, levels = c(top_n, "Others")))
}

df_mod <- Forbes2000
df_mod$category_mod <- keep_top(df_mod$category)
df_mod$country_mod <- keep_top(df_mod$country)

df_agg <- df_mod %>% count(category_mod, country_mod)

ggplot(df_agg, aes(x = country_mod, y = n, fill = category_mod)) +
  geom_bar(stat = "identity") +
  theme_minimal() +
  labs(title = "Top Industries in Top Countries", 
       x = "Country", y = "Frequency")


crabs <- read.table("https://users.stat.ufl.edu/~aa/cat/data/Crabs.dat", header = TRUE)

crabs$Y <- ifelse(crabs$sat > 0, 1, 0)
crabs$weight_kg <- crabs$weight / 1000

model_a <- glm(Y ~ weight_kg, data = crabs, family = binomial)
summary(model_a)

new_data <- data.frame(weight_kg = 5)
prob_5kg <- predict(model_a, newdata = new_data, type = "response")
print(prob_5kg)

plot_data <- data.frame(weight_kg = seq(min(crabs$weight_kg), 6, 0.1))
preds <- predict(model_a, newdata = plot_data, type = "link", se.fit = TRUE)

plot_data$prob <- plogis(preds$fit)
plot_data$lower <- plogis(preds$fit - 1.96 * preds$se.fit)
plot_data$upper <- plogis(preds$fit + 1.96 * preds$se.fit)

ggplot(crabs, aes(x = weight_kg, y = Y)) +
  geom_jitter(height = 0.05, alpha = 0.5) +
  geom_line(data = plot_data, aes(y = prob), color = "red", size = 1) +
  geom_ribbon(data = plot_data, aes(y = prob, ymin = lower, ymax = upper), 
              alpha = 0.2, fill = "red") +
  labs(y = "Probability (Satellite Present)", x = "Weight (kg)")

model_d <- glm(Y ~ weight_kg + width, data = crabs, family = binomial)
summary(model_d)

#To determine significance at the 5\% level, examine the Pr($>|z|$) column in the summary. If $p < 0.05$, the predictor is significant.
#None of the predictors (weight \& width) are significant as Pr($>|z|$) is greater than 0.05.
