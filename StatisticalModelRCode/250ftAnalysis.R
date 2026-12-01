library(tidyverse)
library(emmeans)
library(splines)
library(readxl)
library(lme4)
library(dplyr)
library(ggplot2)
library(pROC)
library(tidyr)
library(knitr)
library(marginaleffects)
library(scales)

#Read Data (250 ft. Bus Stops)
crash <- read.csv("Crashes250ftBusStopNICC.csv", na = c("#N/A", "NA"))

bus_ref <- read.csv("Bus Stops Data - Reference.csv")  # adjust path/sheet if needed

bus_int <- read.csv("BusStops1400ftIntersectionNI.csv")   # adjust path

# 2. Attach stopabbr to each crash via NEAR_FID ----
crash2 <- crash %>%
  left_join(
    bus_ref %>% 
      mutate(stopabbr = as.character(stopabbr)),
    by = c("NEAR_FID" = "FID")
  )

bus_int_single <- bus_int %>%
  group_by(uta_stopid) %>%
  slice_min(order_by = NEAR_DIST, n = 1, with_ties = FALSE) %>%
  ungroup()

crash3 <- crash2 %>%
  left_join(
    bus_int_single %>%
      mutate(uta_stopid = as.character(uta_stopid)),
    by = c("stopabbr" = "uta_stopid"),
    suffix = c("", "_stop_int")
  ) %>%
  rename(
    CrashStopDist = NEAR_DIST,          # if this is the crash→stop distance
    StopIntDist   = NEAR_DIST_stop_int  # stop→intersection distance
  )

crash3 <- crash3 %>%
  mutate(
    StopAtIntersection = if_else(StopIntDist <= 50, 1L, 0L),
    # Create Pedestrian by checking if either column is Y
    Pedestrian = if_else(Pedestri_1 == "Y" | Bicycle__1 == "Y", 1L, 0L)
  ) %>%
  rename(
    Bus_Stop_Location = Bus.Stop.Location,
    Bus_Stop_Land_Use = Bus.Stop.Land.Use
  )

crash3 <- crash3 %>%
  mutate(Bus_Stop_Land_Use = fct_collapse(as.character(Bus_Stop_Land_Use),
                                          "Residential/Mixed" = c("Single Home", "Apartment", "Mixed Use"),
                                          "Commercial"        = c("Commercial", "Business"),
                                          "Agricultural"      = c("Undeveloped", "Farming", "Industrial"),
                                          "Institutional"     = c("Government", "School", "Church", "Hospital", "Library", "Transit station"),
                                          "Recreational"      = c("Recreational"),
                                          "Empty"             = c(" ")
  ))
#Re-level Land Use to Commercial 
crash3$Bus_Stop_Land_Use <- relevel(factor(crash3$Bus_Stop_Land_Use), ref = "Commercial")

# Re-level Location to Nearside
crash3$Bus_Stop_Location <- relevel(factor(crash3$Bus_Stop_Location), ref = "NS")

crash3$DOT_AADT <- as.numeric(as.character(crash3$DOT_AADT))

crash3$AvgBoard <- as.numeric(as.character(crash3$AvgBoard))

crash3$SPEED_LMT <- as.numeric(as.character(crash3$SPEED_LMT))

crash3$CrashStopDist <- round(crash3$CrashStopDist, 1)

crash3$StopIntDist <- round(crash3$StopIntDist, 1)

#Resolves empty strings
# This replaces "" and " " with NA for every column in the dataframe
crash3[crash3 == "" | crash3 == " "| crash3 == "Empty"] <- NA

# Then, drop the empty factor levels from all variables at once
crash3 <- droplevels(crash3)

#Modeling
crash3$Pedestrian <- factor(crash3$Pedestrian)
model4 <- glm(Pedestrian ~ ns(CrashStopDist, 2) + 
                ns(SPEED_LMT, 2) + 
                DOT_AADT + 
                AvgBoard +
                AvgAlighting +
                Intersecti + 
                Bus_Stop_Location + 
                Bus_Stop_Land_Use +
                StopIntDist +
                ns(CrashStopDist, 2)*Bus_Stop_Location,
              data = crash3, family = binomial)
summary(model4)

# Print observation counts
cat("Observations used in model4:", nobs(model4), "\n")
cat("Rows removed due to missing values:", nrow(crash3) - nobs(model4), "\n")
cat("Pedestrian crashes in model4:", sum(model.frame(model4)$Pedestrian == "1"), "\n")

drop1(model4, test='Chisq')

# Print observation counts
cat("Observations used in model4:", nobs(model4), "\n")
cat("Rows removed due to missing values:", nrow(crash3) - nobs(model4), "\n")

# Set the global font to serif
par(family = "serif")
#summary(crash3)

tmp.w <- as.numeric(names(model4$y))
model4.1 <- update(model4, . ~ ns(CrashStopDist, 2) + 
                     ns(SPEED_LMT, 2) + 
                     I(DOT_AADT/1000) + 
                     I(AvgBoard/10) +
                     Intersecti + 
                     Bus_Stop_Location + 
                     Bus_Stop_Land_Use +
                     StopIntDist +
                     ns(CrashStopDist, 2)*Bus_Stop_Location, subset=tmp.w)
anova(model4.1, model4)

#summary(model4.1)

drop1(model4.1, test='Chisq')


thesis_theme <- theme(
  text = element_text(family = "serif", size = 12),
  axis.text = element_text(family = "serif", size = 12),
  axis.title = element_text(family = "serif", size = 12),
  plot.title = element_text(family = "serif", face = "bold", size = 12)
)

em4.1 <- emmeans(model4.1, ~Bus_Stop_Land_Use)

p_landuse <- plot(
  em4.1,
  type = "response",
  xlab = "Probability a Crash is VRU Related (250 ft.)",
  ylab = "Transit Stop Land Use",
) + thesis_theme

p_pairs <- plot(pairs(em4.1, type = "response")) + thesis_theme

em4.2 <- emmeans(model4.1, ~ Bus_Stop_Location)

p_location <- plot(
  em4.2,
  type = "response",
  xlab = "Probability a Crash is VRU Related (250 ft.)",
  ylab = "Transit Stop Location",
) + thesis_theme

prediction_theme <- theme_bw(base_size = 12, base_family = "serif") +
  theme(
    panel.background = element_rect(fill = "white"),
    panel.grid.major = element_line(color = "#D9D9E0", linewidth = 0.5),
    panel.grid.minor = element_blank(),
    panel.border = element_rect(color = "#77758A", fill = NA, linewidth = 0.6),
    axis.text = element_text(color = "#24213F"),
    axis.title = element_text(color = "#24213F")
  )

newdat<-data.frame(SPEED_LMT = 40, DOT_AADT = 25000, AvgBoard = 5, 
                   Intersecti = "Y", 
                   Bus_Stop_Location = "FS", Bus_Stop_Land_Use = "Commercial",
                   StopIntDist = 154.303, CrashStopDist = seq(0.58, 340.27,length.out = 100))
#Use the median values of each predictor category to hold them all constant
newdat$pred1 <- predict(model4.1,newdat,type = "response")
distance_plot <- ggplot(newdat, aes(x = CrashStopDist, y = pred1)) +
  geom_line() + scale_y_continuous(labels = scales::label_number(accuracy = 0.001)) +
  labs(
    x = "Distance of a Crash from Transit Stop",
    y = "Probability a Crash is VRU Related"
  ) + prediction_theme

newdata<-data.frame(CrashStopDist = 140.4, DOT_AADT = 25000, AvgBoard = 5, 
                    Intersecti = "Y", 
                    Bus_Stop_Location = "FS", Bus_Stop_Land_Use = "Commercial",
                    StopIntDist = 154.303, SPEED_LMT = seq(0, 65,length.out = 100))
#Use the median values of each predictor category to hold them all constant
newdata$pred1 <- predict(model4.1,newdata,type = "response")
speedlimit_plot <- ggplot(newdata, aes(x = SPEED_LMT, y = pred1)) +
  geom_line() +
  labs(
    x = "Speed Limit (mph)",
    y = "Probability a Crash is VRU Related"
  ) + prediction_theme

ggsave("landuse250ft.png", plot = p_landuse,
       width = 7, height = 4, units = "in",
       dpi = 600, device = "png")

ggsave("landuse250ft_pairs.png", plot = p_pairs,
       width = 7, height = 4, units = "in",
       dpi = 600, device = "png")

ggsave("location250ft.png", plot = p_location,
       width = 7, height = 4, units = "in",
       dpi = 600, device = "png")
ggsave("distance250ft.png", plot = distance_plot,
       width = 7, height = 4, units = "in",
       dpi = 600, device = "png")
ggsave("speedlimit250.png", plot = speedlimit_plot, 
       width = 7, height = 4, units = "in", 
       dpi = 600, device = "png")

# Get the estimated marginal means (predicted probabilities) for each location
location_means <- emmeans(model4.1, ~ Bus_Stop_Location, type = "response")
landuse_means <- emmeans(model4.1, ~ Bus_Stop_Land_Use, type = "response")

# See the predicted probability for each specific location
print(location_means)
print(landuse_means)

# Perform pairwise comparisons to see which specific locations differ from one another, fdr adjustment
pairs(location_means, adjust = "none")

exp(coef(model4.1))

exp(confint(model4.1))

#Export
# Export the drop1 Chi-sq test results
#drop1_table <- as.data.frame(drop1(model4, test='Chisq'))
#write.csv(drop1_table, "model4_drop1_results.csv")

#drop4.1_table <- as.data.frame(drop1(model4.1, test='Chisq'))
#write.csv(drop4.1_table, "model4_1_drop1_results.csv")

# Export the ANOVA comparison between models
#anova_table <- as.data.frame(anova(model4.1, model4))
#write.csv(anova_table, "model_comparison_anova.csv")

# Combine Odds Ratios and Confidence Intervals into one table
#odds_ratios <- exp(coef(model4.1))
#conf_intervals <- exp(confint(model4.1))
#results_table <- cbind(Odds_Ratio = odds_ratios, conf_intervals)

#write.csv(results_table, "model4_1_odds_ratios.csv")

#Goodness of fit measures
roc_object <- roc(model4$y, predict(model4, type = "response"))
roc_object2 <- roc(model4.1$y, predict(model4.1, type = "response"))
plot(roc_object)
auc(roc_object)
plot(roc_object2)
auc(roc_object2)
ci.auc(roc_object)
ci.auc(roc_object2)

#Create descriptive stats
# Extract observations used in the full logistic regression model
model_data <- model.frame(model4)

# Check number of observations
nrow(model_data)

model_data <- crash3[
  as.integer(rownames(model.frame(model4))),
]

# Numerical variables
numeric_vars <- c(
  "CrashStopDist",
  "SPEED_LMT",
  "DOT_AADT",
  "AvgBoard",
  "AvgAlighting",
  "StopIntDist"
)

# Create numerical descriptive statistics table
numeric_summary <- model_data %>%
  select(all_of(numeric_vars)) %>%
  pivot_longer(
    cols = everything(),
    names_to = "Variable",
    values_to = "Value"
  ) %>%
  group_by(Variable) %>%
  summarise(
    N = sum(!is.na(Value)),
    Minimum = min(Value, na.rm = TRUE),
    Maximum = max(Value, na.rm = TRUE),
    Mean = mean(Value, na.rm = TRUE),
    SD = sd(Value, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    across(
      c(Minimum, Maximum, Mean, SD),
      ~ round(.x, 2)
    )
  )

# Display table
kable(numeric_summary,
      caption = "Descriptive Statistics for Numerical Variables")
# Categorical variables
categorical_vars <- c(
  "Pedestrian",
  "Intersecti",
  "Bus_Stop_Location",
  "Bus_Stop_Land_Use"
)

# Create categorical descriptive statistics table
categorical_summary <- model_data %>%
  select(all_of(categorical_vars)) %>%
  mutate(across(everything(), as.character)) %>%
  pivot_longer(
    cols = everything(),
    names_to = "Variable",
    values_to = "Category"
  ) %>%
  filter(!is.na(Category)) %>%
  count(Variable, Category, name = "N") %>%
  group_by(Variable) %>%
  mutate(
    Percentage = round(100 * N / sum(N), 2)
  ) %>%
  ungroup()

# Display table
kable(categorical_summary,
      caption = "Descriptive Statistics for Categorical Variables")


#Plot Stop Location and Distance Interaction
pred_df <- plot_predictions(
  model4.1,
  condition = list(
    "CrashStopDist" = seq(0, 1500, by = 10),
    "Bus_Stop_Location"
  ),
  type = "response",
  draw = FALSE
)

# Fix ribbon clipping: probabilities cannot be negative
pred_df$conf.low <- pmax(0, pred_df$conf.low)

# 2. Consistent scale vectors
legend_title <- "Stop Location:"
stop_breaks  <- c("NS", "FS", "MB", "Cen")
stop_labels  <- c("Near-Side (NS)", "Far-Side (FS)", "Mid-Block (MB)", "Center (Cen)")
stop_colors  <- c("#E41A1C", "#377EB8", "#4DAF4A", "#984EA3")
stop_lines   <- c("solid", "dashed", "dotdash", "longdash")

# 3. Build plot
p <- ggplot(
  pred_df,
  aes(
    x = CrashStopDist,
    y = estimate,
    color = Bus_Stop_Location,
    fill = Bus_Stop_Location,
    linetype = Bus_Stop_Location
  )
) +
  geom_ribbon(
    aes(ymin = conf.low, ymax = conf.high),
    color = NA,
    alpha = 0.16
  ) +
  geom_line(linewidth = 0.85) +
  scale_color_manual(name = legend_title, breaks = stop_breaks, labels = stop_labels, values = stop_colors) +
  scale_fill_manual(name = legend_title, breaks = stop_breaks, labels = stop_labels, values = stop_colors) +
  scale_linetype_manual(name = legend_title, breaks = stop_breaks, labels = stop_labels, values = stop_lines) +
  scale_x_continuous(
    breaks = seq(0, 300, by = 50),
    expand = c(0.01, 0)
  ) +
  scale_y_continuous(
    labels = scales::number_format(accuracy = 0.01),
    expand = expansion(mult = c(0, 0.02))
  ) +
  # coord_cartesian sets viewing limits without clipping underlying ribbon data
  coord_cartesian(
    xlim = c(0, 300),
    ylim = c(0, 0.085)
  ) +
  labs(
    x = "Crash-to-Stop Distance (ft)",
    y = "Predicted Probability of VRU Crash"
  ) +
  guides(
    color = guide_legend(
      nrow = 2,           # Splits into 2 balanced rows so text never clips
      byrow = TRUE,
      override.aes = list(
        alpha = 0.25,
        linewidth = 0.85
      )
    )
  ) +
  theme_bw(base_size = 11, base_family = "serif") +
  theme(
    legend.position = "bottom",
    legend.box = "horizontal",
    legend.title = element_text(face = "plain", size = 10.5, family = "serif"),
    legend.text = element_text(size = 9, family = "serif"),
    legend.key.width = unit(1.0, "cm"),
    legend.key.height = unit(0.4, "cm"),
    legend.spacing.x = unit(0.2, "cm"),
    legend.spacing.y = unit(0.1, "cm"),
    legend.margin = margin(t = 4, b = 2, unit = "pt"),
    plot.margin = margin(t = 8, r = 14, b = 6, l = 8, unit = "pt"),
    panel.grid.minor = element_blank(),
    axis.title = element_text(face = "plain", size = 11, family = "serif"),
    axis.title.y = element_text(margin = margin(r = 6)),
    axis.title.x = element_text(margin = margin(t = 6)),
    axis.text = element_text(color = "black", size = 9.5, family = "serif")
  )

# 4. Save at publication dimensions
ggsave(
  filename = "Figure1_StopLocation_Distance.png",
  plot = p,
  width = 6.5,
  height = 4.4,
  units = "in",
  dpi = 300,
  type = "cairo"
)
