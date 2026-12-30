####
######## EFFECT OF THE BUBBLE RATING ON HOTEL VIEWS
####
# Propensity score matching on TripAdvisor hotels in Rome

rm(list = ls())

library(readxl)
library(dplyr)
library(tidyr)
library(ggplot2)
library(tableone)
library(MatchIt)
library(cobalt)
library(lmtest)
library(sandwich)
library(rdrobust)

df_raw <- read_excel("data/tripadvisor_hotels_rome.xlsx", guess_max = 5000)
dim(df_raw)   # 4599 hotels, 272 columns


####
######## DATA PROCESSING
####

# Prices, location grade, discount and photos contain some text for missing values
to_number <- function(x) suppressWarnings(as.numeric(gsub("[^0-9.]", "", x)))

df_all <- df_raw %>%
  mutate(price_min      = to_number(price_min),
         price_max      = to_number(price_max),
         location_grade = to_number(location_grade),
         discount_perc  = to_number(discount_perc),
         photos         = to_number(photos),
         price_mean     = (price_min + price_max) / 2,
         # Treatment: bubble rating above 4
         treatment      = ifelse(bubble_rating > 4, 1, 0),
         # Few hotels have views and some have many: use the log
         log_views      = log(1 + views))

# Hotel stars. "no stars" is a separate class
df_all$class <- case_when(df_all$class == "no stars"    ~ "No Stars",
                          df_all$class %in% c("1", "2") ~ "Low Stars",
                          df_all$class == "3"           ~ "Mid Stars",
                          df_all$class %in% c("4", "5") ~ "High Stars")
df_all$class <- factor(df_all$class, levels = c("No Stars", "Low Stars", "Mid Stars", "High Stars"))

# Keep the hotels with photos, prices and location grade
df <- df_all %>% drop_na(photos, price_mean, location_grade)
nrow(df)              # 3206
table(df$treatment)   # 1375 control, 1831 treated
table(df$class)


####
######## DESCRIPTIVE STATISTICS
####

# Dependent variable
summary(df$views)
sum(df_all$views > 0)   # only 172 hotels out of 4599 have at least one view
sum(df$views > 0)       # 168 in the sample used for the matching

# Are treated and control hotels similar before the matching?
# |SMD| > 0.1 means that they are not
covariates <- c("class", "n_reviews", "price_mean", "photos", "discount_perc",
                "award_travellers_choice", "award_cert_excellence", "category_hotel")
tab_before <- CreateTableOne(vars = covariates, strata = "treatment", data = df, test = FALSE)
print(tab_before, smd = TRUE)


####
######## RAW EFFECT
####

t.test(log_views ~ treatment, data = df)

# Regression with the covariates
lm1 <- lm(reformulate(c("treatment", covariates), "log_views"), data = df)
summary(lm1)


####
######## MATCHING
####

# 0. Our first model
# Two problems: hotels without stars were counted as 4-5 stars, and each control
# was used only once. The treated hotels are more than the controls, so many of
# them are lost and the result changes with the order of the matching.
df_first <- df %>%
  filter(views < max(views)) %>%   # the most viewed hotel (88 views) was left out
  mutate(class = factor(ifelse(class == "No Stars", "High Stars", as.character(class))))

first_model <- function(order) {
  model <- matchit(reformulate(covariates, "treatment"), data = df_first,
                   method = "nearest", distance = "glm",
                   replace = FALSE, ratio = 4, caliper = 0.05, m.order = order)
  fit <- lm(log_views ~ treatment, data = match.data(model, data = df_first))
  round(coef(summary(fit))["treatment", c("Estimate", "Pr(>|t|)")], 5)
}
first_model("largest")    # 0.00857, p = 0.62: the result we presented
first_model("smallest")
first_model("closest")

# In the next models the same control can be used more than once (replace = TRUE)

# 1. Nearest neighbor on the propensity score (main model)
psm_model <- matchit(reformulate(covariates, "treatment"), data = df,
                     method = "nearest", distance = "glm",
                     replace = TRUE, ratio = 1, caliper = 0.05)

# 2. Same model with 4 controls for each treated hotel
psm_model4 <- matchit(reformulate(covariates, "treatment"), data = df,
                      method = "nearest", distance = "glm",
                      replace = TRUE, ratio = 4, caliper = 0.05)

# 3. Mahalanobis distance
mdm_model <- matchit(reformulate(covariates, "treatment"), data = df,
                     method = "nearest", distance = "mahalanobis",
                     replace = TRUE, ratio = 1)

# 4. Without the two awards given for good reviews: they depend on the rating
no_awards <- setdiff(covariates, c("award_travellers_choice", "award_cert_excellence"))
psm_no_awards <- matchit(reformulate(no_awards, "treatment"), data = df,
                         method = "nearest", distance = "glm",
                         replace = TRUE, ratio = 1, caliper = 0.05)

# 5. Only the hotels with stars
df_stars <- df %>% filter(class != "No Stars") %>% droplevels()
psm_stars <- matchit(reformulate(covariates, "treatment"), data = df_stars,
                     method = "nearest", distance = "glm",
                     replace = TRUE, ratio = 1, caliper = 0.05)


####
######## MATCHING QUALITY
####

summary(psm_model)$nn

# Love plot: after the matching the points should be below 0.1
balance_plot <- love.plot(psm_model, stats = "mean.diffs", abs = TRUE, binary = "std",
                          thresholds = c(m = 0.1), drop.distance = TRUE,
                          var.names = c(n_reviews = "Number of reviews",
                                        price_mean = "Average price",
                                        photos = "Number of photos",
                                        discount_perc = "Discount (%)",
                                        award_travellers_choice = "Travellers' Choice award",
                                        award_cert_excellence = "Certificate of Excellence",
                                        category_hotel = "Category: hotel",
                                        "class_No Stars" = "No stars",
                                        "class_Low Stars" = "1-2 stars",
                                        "class_Mid Stars" = "3 stars",
                                        "class_High Stars" = "4-5 stars"),
                          sample.names = c("Before matching", "After matching"),
                          colors = c("#d98c5f", "#2f6f5e"), size = 3.5,
                          title = "Differences between treated and control hotels") +
  labs(x = "Absolute standardised mean difference") +
  theme(legend.position = "bottom", legend.title = element_blank())
ggsave("images/balance_before_after_matching.png", balance_plot, width = 8, height = 5, dpi = 150, bg = "white")


####
######## EFFECT ON THE VIEWS (ATT)
####

# Difference in log views on the matched hotels.
# Standard errors take into account the pairs and the hotels used more than once.
att <- function(model, data, name) {
  matched <- get_matches(model, data = data)
  fit     <- lm(log_views ~ treatment, data = matched, weights = weights)
  test    <- coeftest(fit, vcov. = vcovCL(fit, cluster = ~ subclass + id))
  smd     <- summary(model)$sum.matched[, "Std. Mean Diff."]
  data.frame(model   = name,
             effect  = test["treatment", "Estimate"],
             se      = test["treatment", "Std. Error"],
             p_value = test["treatment", "Pr(>|t|)"],
             max_smd = max(abs(smd)))
}

results <- rbind(
  att(psm_model,     df,       "Nearest neighbor, 1 control"),
  att(psm_model4,    df,       "Nearest neighbor, 4 controls"),
  att(mdm_model,     df,       "Mahalanobis distance"),
  att(psm_no_awards, df,       "Without review awards"),
  att(psm_stars,     df_stars, "Only hotels with stars"))


####
######## CHECK AROUND THE ROUNDING THRESHOLD
####

# The bubbles are the average score rounded to the nearest half:
# 4.24 is shown as 4 bubbles, 4.26 as 4.5. If the bubbles matter,
# the views should jump at 4.25 (regression discontinuity).
df_all$score <- as.numeric(df_all$score_adjusted)
rdd <- rdrobust(y = df_all$log_views, x = df_all$score, c = 4.25)
summary(rdd)


####
######## RESULTS
####

results <- results %>% mutate(low = effect - 1.96 * se, high = effect + 1.96 * se)
results %>% mutate(across(where(is.numeric), ~ round(.x, 3)))

effect_plot <- ggplot(results, aes(x = effect, y = reorder(model, 5:1))) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey50") +
  geom_errorbar(aes(xmin = low, xmax = high), width = 0.15, color = "#2f6f5e", orientation = "y") +
  geom_point(size = 3, color = "#2f6f5e") +
  labs(title = "Effect of a bubble rating above 4 on log(1 + views)",
       subtitle = "With 95% confidence intervals", x = NULL, y = NULL) +
  theme_minimal(base_size = 13) +
  theme(plot.title.position = "plot")
ggsave("images/estimated_effects.png", effect_plot, width = 8, height = 3.8, dpi = 150, bg = "white")
