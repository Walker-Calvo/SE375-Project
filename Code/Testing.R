library(tidyverse)

# Read in the CSV data
stratapult_data <- read.csv("stratapult_testing_data-v2.csv", stringsAsFactors = FALSE)

# Convert factor columns and set "low" as the reference level
stratapult_data <- stratapult_data %>%
  mutate(
    hook = factor(hook, levels = c("low", "high")),
    stop = factor(stop, levels = c("low", "high")),
    tension = factor(tension, levels = c("low", "high"))
  )

# Verify structure, factor levels, and summary statistics
str(stratapult_data)
summary(stratapult_data)

# Fit the full 3-factor ANOVA model (including all 2-way and 3-way interactions)
anova_model <- aov(distance ~ hook * stop * tension, data = stratapult_data)

# Display the ANOVA table
summary(anova_model)

# Remove 3-way interaction (hook:stop:tension, p = 0.0592)
m1 <- update(anova_model, . ~ . - hook:stop:tension)
summary(m1)

# Step 2: Remove stop:tension interaction (p = 0.5376) -> Final Reduced Model
m2 <- update(m1, . ~ . - stop:tension)
summary(m2)

# Fit equivalent linear regression model to view parameter estimates
final_lm <- lm(distance ~ hook + stop + tension + hook:stop + hook:tension, data = stratapult_data)
summary(final_lm)

# Interaction Test with Hook and Tension
with(stratapult_data, {
  interaction.plot(
    x.factor = hook,
    trace.factor = tension,
    response = distance,
    fun = mean,
    type = "b",
    pch = c(19, 15),
    lty = c(2, 1),
    col = c("#1f77b4", "#d62728"),
    lwd = 2.5,
    ylim = c(30, 86),
    xaxt = "n",
    legend = FALSE,
    xlab = "Hook Position",
    ylab = "Mean Distance",
    main = "Interaction Plot: Hook x Tension"
  )
  axis(1, at = c(1, 2), labels = c("low", "high"))
  legend(
    "topleft",
    title = "Tension Level",
    legend = c("Low", "High"),
    col = c("#1f77b4", "#d62728"),
    pch = c(19, 15),
    lty = c(2, 1),
    lwd = 2.5,
    bty = "o"
  )
})

# Interaction Test with Stop and Tension
with(stratapult_data, {
  interaction.plot(
    x.factor = hook,
    trace.factor = stop,
    response = distance,
    fun = mean,
    type = "b",
    pch = c(19, 17),
    lty = c(2, 1),
    col = c("#1b9e77", "#7570b3"),
    lwd = 2.5,
    ylim = c(30, 86),
    xaxt = "n",
    legend = FALSE,
    xlab = "Hook Position",
    ylab = "Mean Distance",
    main = "Interaction Plot: Hook x Stop"
  )
  axis(1, at = c(1, 2), labels = c("low", "high"))
  legend(
    "topleft",
    title = "Stop Position",
    legend = c("Low", "High"),
    col = c("#1b9e77", "#7570b3"),
    pch = c(19, 17),
    lty = c(2, 1),
    lwd = 2.5,
    bty = "o"
  )
})

#Residual Testing
par(mfrow = c(1, 2))
plot(final_lm, which = c(1, 2))
par(mfrow = c(1, 1))

# Shapiro-Wilk normality test on residuals
shapiro.test(residuals(final_lm))
