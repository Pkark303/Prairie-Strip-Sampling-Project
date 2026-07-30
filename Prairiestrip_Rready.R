# Load the package first
install.packages(c("emmeans", "multcomp", "multcompView"))

install.packages("ggResidpanel")
library(ggResidpanel)

# Load the nlme package
library(nlme)
library(emmeans)
library(multcomp)
library(multcompView)
library(dplyr)
library(car)

# Assuming your data frame is named 'Prairiestrip_Rready'
# and it includes columns: response (numeric), treatment (factor), distance (factor)

# Convert the necessary columns to factors if not already
Prairiestrip_Rready$Treatments <- as.factor(Prairiestrip_Rready$Treatments)
Prairiestrip_Rready$Distance <- as.factor(Prairiestrip_Rready$Distance)
Prairiestrip_Rready$Block <- as.factor(Prairiestrip_Rready$Block)

str(Prairiestrip_Rready)

options(contrasts = c("contr.sum", "contr.poly"))

# Fit the model
model <- lme(
  log(pH) ~ Treatments * Distance,
  random = ~1 | Block,
  data = Prairiestrip_Rready
)

# Type III ANOVA
Anova(model, type = "III")

resid_panel(
  model,
  plots = c("qq", "hist", "resid", "fitted"),
  smoother = TRUE,
  qqbands = TRUE
)


# ============================================================
# if distance is significant
# ============================================================

# Step 1: Estimate marginal means by Distance only
em_dist <- emmeans(model, ~ Distance)

# Step 2: Pairwise comparison
pairs(em_dist, adjust = "tukey")

# Step 3: Compact letter display
emmeans:::cld.emmGrid(
  em_dist,
  Letters = letters,
  adjust = "tukey"
)

# Step 4: Back-transform for interpretation
summary(em_dist, type = "response")


# ============================================================
# if only treatments are significant
# ============================================================

# 1. Estimate marginal means for Treatments averaged across all Distances
em_trt <- emmeans(model, ~ Treatments)

# 2. Perform pairwise comparisons on the log scale
pairs(em_trt, adjust = "tukey")

# 3. Compact Letter Display for significance grouping
emmeans:::cld.emmGrid(
  em_trt,
  Letters = letters,
  adjust = "tukey"
)

# 4. Back-transform results for interpretation
summary(em_trt, type = "response")


# ============================================================
# if the interaction is significant
# ============================================================

em_interaction <- emmeans(model, ~ Treatments * Distance)

class(em_interaction)
# "emmGrid"

pairs(em_interaction, adjust = "none")

emmeans:::cld.emmGrid(
  em_interaction,
  Letters = letters,
  adjust = "none"
)

summary(em_interaction, type = "response")


# ============================================================
# Top 2 and bottom 2 Treatment x Distance combinations
# ============================================================

# 1. Get estimated marginal means in response scale
em_response <- summary(em_interaction, type = "response")

# 2. View top 2 highest predicted values
top2 <- em_response %>%
  as.data.frame() %>%
  arrange(desc(response)) %>%
  slice(1:2)

# 3. View bottom 2 lowest predicted values
bottom2 <- em_response %>%
  as.data.frame() %>%
  arrange(response) %>%
  slice(1:2)

# 4. Print the results
cat("Top 2 performing Treatment × Distance combinations:\n")
print(top2)

cat("\nBottom 2 performing Treatment × Distance combinations:\n")
print(bottom2)


