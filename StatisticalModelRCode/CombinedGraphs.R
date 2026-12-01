library(tidyverse)
library(emmeans)
library(splines)
library(readxl)
library(lme4)
library(dplyr)
library(ggplot2)

#Read Data
# ==========================================
# 1. 250ft Analysis
# ==========================================
crash   <- read.csv("Crashes250ftBusStopNICC.csv", na = c("#N/A", "NA"))
bus_ref <- read.csv("Bus Stops Data - Reference.csv")
bus_int <- read.csv("BusStops1400ftIntersectionNI.csv")

# Clean & attach reference data
crash2 <- crash %>%
  left_join(
    bus_ref %>% 
      filter(!is.na(FID)) %>% 
      distinct(FID, .keep_all = TRUE) %>% 
      mutate(stopabbr = as.character(stopabbr)),
    by = c("NEAR_FID" = "FID")
  )

# Filter nearest intersection
bus_int_single <- bus_int %>%
  filter(uta_stopid != 0 & !is.na(uta_stopid)) %>%
  group_by(uta_stopid) %>%
  slice_min(order_by = NEAR_DIST, n = 1, with_ties = FALSE) %>%
  ungroup()

# Join, rename, and transform
crash3 <- crash2 %>%
  left_join(
    bus_int_single %>% mutate(uta_stopid = as.character(uta_stopid)),
    by = c("stopabbr" = "uta_stopid"),
    suffix = c("", "_stop_int")
  ) %>%
  rename(
    CrashStopDist     = NEAR_DIST,
    StopIntDist       = NEAR_DIST_stop_int,
    Bus_Stop_Location = Bus.Stop.Location,
    Bus_Stop_Land_Use = Bus.Stop.Land.Use
  ) %>%
  mutate(
    StopAtIntersection = if_else(StopIntDist <= 50, 1L, 0L),
    Pedestrian         = if_else(Pedestri_1 == "Y" | Bicycle__1 == "Y", 1L, 0L),
    Bus_Stop_Land_Use  = fct_collapse(as.character(Bus_Stop_Land_Use),
                          "Residential/Mixed" = c("Single Home", "Apartment", "Mixed Use"),
                          "Commercial"        = c("Commercial", "Business"),
                          "Agricultural"      = c("Undeveloped", "Farming", "Industrial"),
                          "Institutional"     = c("Government", "School", "Church", "Hospital", "Library", "Transit station"),
                          "Recreational"      = c("Recreational"),
                          "Empty"             = c(" ")
                        )
  )

# Clean empty strings FIRST before setting factor levels
crash3[crash3 == "" | crash3 == " " | crash3 == "Empty"] <- NA
crash3 <- droplevels(crash3)

# Re-level factors and convert numeric types
crash3 <- crash3 %>%
  mutate(
    Bus_Stop_Land_Use = relevel(factor(Bus_Stop_Land_Use), ref = "Commercial"),
    Bus_Stop_Location = relevel(factor(Bus_Stop_Location), ref = "NS"),
    DOT_AADT          = as.numeric(as.character(DOT_AADT)),
    AvgBoard          = as.numeric(as.character(AvgBoard)),
    SPEED_LMT         = as.numeric(as.character(SPEED_LMT)),
    CrashStopDist     = round(CrashStopDist, 1),
    StopIntDist       = round(StopIntDist, 1)
  )


# ==========================================
# 2. 1400ft Analysis
# ==========================================

crash1400   <- read.csv("Crashes1400ftBusStopNICC.csv", na = c("#N/A", "NA"))
bus_ref1400 <- read.csv("Bus Stops Data - Reference.csv")
bus_int1400 <- read.csv("BusStops1400ftIntersectionNI.csv")

# Clean & attach reference data
crash21400 <- crash1400 %>%
  left_join(
    bus_ref1400 %>% 
      filter(!is.na(FID)) %>% 
      distinct(FID, .keep_all = TRUE) %>% 
      mutate(stopabbr = as.character(stopabbr)),
    by = c("NEAR_FID" = "FID")
  )

# Filter nearest intersection
bus_int_single1400 <- bus_int1400 %>%
  filter(uta_stopid != 0 & !is.na(uta_stopid)) %>%
  group_by(uta_stopid) %>%
  slice_min(order_by = NEAR_DIST, n = 1, with_ties = FALSE) %>%
  ungroup()

# Join, rename, and transform
crash31400 <- crash21400 %>%
  left_join(
    bus_int_single1400 %>% mutate(uta_stopid = as.character(uta_stopid)),
    by = c("stopabbr" = "uta_stopid"),
    suffix = c("", "_stop_int")
  ) %>%
  rename(
    CrashStopDist     = NEAR_DIST,
    StopIntDist       = NEAR_DIST_stop_int,
    Bus_Stop_Location = Bus.Stop.Location,
    Bus_Stop_Land_Use = Bus.Stop.Land.Use
  ) %>%
  mutate(
    StopAtIntersection = if_else(StopIntDist <= 50, 1L, 0L),
    Pedestrian         = if_else(Pedestri_1 == "Y" | Bicycle__1 == "Y", 1L, 0L),
    Bus_Stop_Land_Use  = fct_collapse(as.character(Bus_Stop_Land_Use),
                          "Residential/Mixed" = c("Single Home", "Apartment", "Mixed Use"),
                          "Commercial"        = c("Commercial", "Business"),
                          "Agricultural"      = c("Undeveloped", "Farming", "Industrial"),
                          "Institutional"     = c("Government", "School", "Church", "Hospital", "Library", "Transit station"),
                          "Recreational"      = c("Recreational"),
                          "Empty"             = c(" ")
                        )
  )

# Clean empty strings FIRST before setting factor levels
crash31400[crash31400 == "" | crash31400 == " " | crash31400 == "Empty"] <- NA
crash31400 <- droplevels(crash31400)

# Re-level factors and convert numeric types
crash31400 <- crash31400 %>%
  mutate(
    Bus_Stop_Land_Use = relevel(factor(Bus_Stop_Land_Use), ref = "Commercial"),
    Bus_Stop_Location = relevel(factor(Bus_Stop_Location), ref = "NS"),
    DOT_AADT          = as.numeric(as.character(DOT_AADT)),
    AvgBoard          = as.numeric(as.character(AvgBoard)),
    SPEED_LMT         = as.numeric(as.character(SPEED_LMT)),
    CrashStopDist     = round(CrashStopDist, 1),
    StopIntDist       = round(StopIntDist, 1)
  )

#Modeling
#250 ft analysis
par(family = "serif")

# Convert outcome to factor
crash3$Pedestrian <- factor(crash3$Pedestrian)

# Fit full glm model
model4 <- glm(Pedestrian ~ ns(CrashStopDist, 2) + 
                ns(SPEED_LMT, 2) + 
                DOT_AADT + 
                AvgBoard +
                AvgAlighting +
                Intersecti + 
                Bus_Stop_Location + 
                Bus_Stop_Land_Use +
                StopIntDist +
                ns(CrashStopDist, 2) * Bus_Stop_Location,
              data = crash3, family = binomial)
summary(model4)

# Single Term Deletion Test on Full Model
drop1(model4, test = 'Chisq')

# Rerun Reduced Model (Dropping AvgAlighting)
model4.1 <- update(model4, . ~ . - AvgAlighting)

# Likelihood Ratio Test & Summary on Reduced Model
anova(model4.1, model4, test = "Chisq")
summary(model4.1)
drop1(model4.1, test = 'Chisq')


# ==============================================================================
# Probability Plots (Reduced model: model4.1)
# ==============================================================================

# Plot 1: Distance Effect
newdat <- data.frame(
  SPEED_LMT          = 40, 
  DOT_AADT           = 25000, 
  AvgBoard           = 5,
  Intersecti         = "Y", 
  Bus_Stop_Location  = "FS", 
  Bus_Stop_Land_Use  = "Commercial",
  StopIntDist        = 154.303, 
  CrashStopDist      = seq(0.58, 340.27, length.out = 100)
)

newdat$pred1 <- predict(model4.1, newdat, type = "response")

plot(
  pred1 ~ CrashStopDist, 
  data = newdat, 
  type = "l", 
  xlab = "Distance of a Crash from Transit Stop", 
  ylab = "Probability a Crash is VRU Related", 
  main = "VRU Crash Probability 250 ft."
)

# Plot 2: Speed Limit Effect
newdata <- data.frame(
  CrashStopDist      = 140.4, 
  DOT_AADT           = 25000, 
  AvgBoard           = 5, 
  Intersecti         = "Y", 
  Bus_Stop_Location  = "FS", 
  Bus_Stop_Land_Use  = "Commercial",
  StopIntDist        = 154.303, 
  SPEED_LMT          = seq(0, 65, length.out = 100)
)

newdata$pred1 <- predict(model4.1, newdata, type = "response")

plot(
  pred1 ~ SPEED_LMT, 
  data = newdata, 
  type = "l", 
  xlab = "Speed Limit (mph)", 
  ylab = "Probability a Crash is VRU Related", 
  main = "VRU Crash Probability 250 ft."
)

em4.1 <- emmeans(model4.1, ~Bus_Stop_Land_Use)
#Plot Land Use
plot(em4.1, type="response", xlab = "Probability a Crash is VRU Related (250 ft.)", ylab = "Transit Stop Land Use", main = "VRU Crash Probability 250 ft.") + 
  theme(
    text = element_text(family = "serif"),
    axis.text = element_text(family = "serif"),
    axis.title = element_text(family = "serif"),
    plot.title = element_text(family = "serif", face = "bold"))
plot(pairs(em4.1, type="response")) + 
  theme(
    text = element_text(family = "serif"),
    axis.text = element_text(family = "serif"),
    axis.title = element_text(family = "serif"),
    plot.title = element_text(family = "serif", face = "bold"))

#Location Plots
em4.2 <- emmeans(model4.1, ~Bus_Stop_Location)
plot(em4.2, type="response", xlab = "Probability a Crash is VRU Related (250 ft.)", ylab = "Transit Stop Location", main = "VRU Crash Probability 250 ft.") + 
  theme(
    text = element_text(family = "serif"),
    axis.text = element_text(family = "serif"),
    axis.title = element_text(family = "serif"),
    plot.title = element_text(family = "serif", face = "bold"))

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

#1400 ft Analysis
crash31400$Pedestrian <- factor(crash31400$Pedestrian)


# ==============================================================================
# 1. FIT FULL GLM MODEL (1400 ft)
# ==============================================================================
model4_1400 <- glm(Pedestrian ~ ns(CrashStopDist, 2) + 
                     ns(SPEED_LMT, 2) + 
                     DOT_AADT + 
                     AvgBoard +
                     AvgAlighting +
                     Intersecti + 
                     Bus_Stop_Location + 
                     Bus_Stop_Land_Use +
                     StopIntDist +
                     ns(CrashStopDist, 2) * Bus_Stop_Location,
                   data = crash31400, family = binomial)

summary(model4_1400)


# ==============================================================================
# 2. SINGLE TERM DELETION TEST ON FULL MODEL
# ==============================================================================
drop1(model4_1400, test = 'Chisq')


# ==============================================================================
# 3. RERUN REDUCED MODEL (DROPPING AvgAlighting)
# ==============================================================================
# Drop non-significant variable cleanly without subsetting issues
model4.1_1400 <- update(model4_1400, . ~ . - AvgAlighting)


# ==============================================================================
# 4. SINGLE TERM DELETION TEST & LIKELIHOOD RATIO TEST ON REDUCED MODEL
# ==============================================================================
anova(model4.1_1400, model4_1400, test = "Chisq")
summary(model4.1_1400)
drop1(model4.1_1400, test = 'Chisq')


# ==============================================================================
# 5. PROBABILITY PLOTS (REDUCED MODEL: model4.1_1400)
# ==============================================================================

# Plot 1: Distance Effect
newdat1400 <- data.frame(
  SPEED_LMT          = 35, 
  DOT_AADT           = 20000, 
  AvgBoard           = 5, 
  Intersecti         = "Y", 
  Bus_Stop_Location  = "FS", 
  Bus_Stop_Land_Use  = "Commercial",
  StopIntDist        = 158.663, 
  CrashStopDist      = seq(0.58, 1487.834, length.out = 100)
)

newdat1400$pred1 <- predict(model4.1_1400, newdat1400, type = "response")

pdf("vru_probability_plot.pdf", width = 6, height = 4.5)

plot(
  pred1 ~ CrashStopDist, 
  data = newdat1400, 
  type = "l", 
  xlab = "Distance of a Crash from Bus Stop", 
  ylab = "Probability (%) a Crash is VRU Related", 
  main = "VRU Crash Probability 1,400 ft."
)

dev.off()

# Plot 2: Speed Limit Effect
newdata1400 <- data.frame(
  CrashStopDist      = 140.4, 
  DOT_AADT           = 20000, 
  AvgBoard           = 5, 
  Intersecti         = "Y", 
  Bus_Stop_Location  = "FS", 
  Bus_Stop_Land_Use  = "Commercial",
  StopIntDist        = 158.663, 
  SPEED_LMT          = seq(0, 65, length.out = 100)
)

newdata1400$pred1 <- predict(model4.1_1400, newdata1400, type = "response")

pdf("vru_speedlimit_plot.pdf", width = 6, height = 4.5)

speedlimit_plot1400 <- plot(
  pred1 ~ SPEED_LMT, 
  data = newdata1400, 
  type = "l", 
  xlab = "Speed Limit (mph)", 
  ylab = "Probability (%) a Crash is VRU Related", 
  main = "VRU Crash Probability 1,400 ft."
)

dev.off()


# ==============================================================================
# 6. ESTIMATED MARGINAL MEANS & POST-HOC FIGURES (REDUCED MODEL)
# ==============================================================================

# --- Land Use Analysis ---
em4.1_1400 <- emmeans(model4.1_1400, ~ Bus_Stop_Land_Use, type = "response")

plot(em4.1_1400, xlab = "Probability (%) a Crash is VRU Related (1,400 ft.)", 
     ylab = "Bus Stop Land Use", 
     main = "VRU Crash Probability 1,400 ft.") + 
  theme(
    text = element_text(family = "serif"),
    axis.text = element_text(family = "serif"),
    axis.title = element_text(family = "serif"),
    plot.title = element_text(family = "serif", face = "bold")
  )

plot(pairs(em4.1_1400)) + 
  theme(
    text = element_text(family = "serif"),
    axis.text = element_text(family = "serif"),
    axis.title = element_text(family = "serif"),
    plot.title = element_text(family = "serif", face = "bold")
  )


# --- Location Analysis ---
em4.2_1400 <- emmeans(model4.1_1400, ~ Bus_Stop_Location, type = "response")

plot(em4.2_1400, xlab = "Probability (%) a Crash is VRU Related (1,400 ft.)", 
     ylab = "Bus Stop Location", 
     main = "VRU Crash Probability 1,400 ft.") + 
  theme(
    text = element_text(family = "serif"),
    axis.text = element_text(family = "serif"),
    axis.title = element_text(family = "serif"),
    plot.title = element_text(family = "serif", face = "bold")
  )

# Print Summary Tables & Odds Ratios
location_means1400 <- emmeans(model4.1_1400, ~ Bus_Stop_Location, type = "response")
landuse_means1400  <- emmeans(model4.1_1400, ~ Bus_Stop_Land_Use, type = "response")

print(location_means1400)
print(landuse_means1400)

# Pairwise comparisons
pairs(location_means1400, adjust = "none")


# ==============================================================================
# 7. MODEL COEFFICIENTS & ODDS RATIOS (REDUCED MODEL)
# ==============================================================================
exp(coef(model4.1_1400))
exp(confint(model4.1_1400))

#Combined Graphs - Speed Limit & Crash to Stop Distance
pdf("VRU_Probability_Plots_serif.pdf", width = 6, height = 4.5)
par(family = "serif")
# ==============================================================================
# COMBINED PROBABILITY PLOTS (250 ft vs. 1,400 ft Models)
# ==============================================================================
# ------------------------------------------------------------------------------
# 1. Combined Distance Effect Plot
# ------------------------------------------------------------------------------
# Set up a continuous distance sequence covering both models' range (up to 1,400+ ft)
dist_seq <- seq(0.58, 1487.834, length.out = 200)

# Create baseline data frame for predictions
grid_dist_250 <- data.frame(
  SPEED_LMT = 40, DOT_AADT = 25000, AvgBoard = 5, Intersecti = "Y", 
  Bus_Stop_Location = "FS", Bus_Stop_Land_Use = "Commercial", 
  StopIntDist = 154.303, CrashStopDist = dist_seq
)

grid_dist_1400 <- data.frame(
  SPEED_LMT = 35, DOT_AADT = 20000, AvgBoard = 5, Intersecti = "Y", 
  Bus_Stop_Location = "FS", Bus_Stop_Land_Use = "Commercial", 
  StopIntDist = 158.663, CrashStopDist = dist_seq
)

# Predict probabilities (clipping 250ft predictions to its native domain <= 340 ft for precision)
grid_dist_250$pred  <- predict(model4.1, grid_dist_250, type = "response")
grid_dist_1400$pred <- predict(model4.1_1400, grid_dist_1400, type = "response")

# Plot 1400ft curve first (wider range)
plot(pred ~ CrashStopDist, data = grid_dist_1400, type = "l", col = "firebrick", lwd = 2,
     xlab = "Distance of a Crash from Transit Stop (ft.)", 
     ylab = "Probability a Crash is VRU Related", 
     main = "",
     ylim = c(0, max(c(grid_dist_250$pred, grid_dist_1400$pred), na.rm = TRUE) * 1.3))

# Overlay 250ft curve (restricted to its max boundary)
lines(pred ~ CrashStopDist, data = subset(grid_dist_250, CrashStopDist <= 340.27), 
      col = "navy", lwd = 2, lty = 2)

# Add Legend
legend("topright", legend = c("250 ft. Analysis", "1,400 ft. Analysis"),
       col = c("navy", "firebrick"), lwd = 2, lty = c(2, 1), bty = "n")


# ------------------------------------------------------------------------------
# 2. Combined Speed Limit Effect Plot
# ------------------------------------------------------------------------------
speed_seq <- seq(0, 65, length.out = 100)

# Create prediction grid for speed limit comparison
grid_speed_250 <- data.frame(
  CrashStopDist = 140.4, DOT_AADT = 25000, AvgBoard = 5, Intersecti = "Y", 
  Bus_Stop_Location = "FS", Bus_Stop_Land_Use = "Commercial", 
  StopIntDist = 154.303, SPEED_LMT = speed_seq
)

grid_speed_1400 <- data.frame(
  CrashStopDist = 140.4, DOT_AADT = 20000, AvgBoard = 5, Intersecti = "Y", 
  Bus_Stop_Location = "FS", Bus_Stop_Land_Use = "Commercial", 
  StopIntDist = 158.663, SPEED_LMT = speed_seq
)

grid_speed_250$pred  <- predict(model4.1, grid_speed_250, type = "response")
grid_speed_1400$pred <- predict(model4.1_1400, grid_speed_1400, type = "response")

# Plot combined Speed Limit Curves
plot(pred ~ SPEED_LMT, data = grid_speed_1400, type = "l", col = "firebrick", lwd = 2,
     xlab = "Speed Limit (mph)", 
     ylab = "Probability a Crash is VRU Related", 
     main = "",
     ylim = c(0, max(c(grid_speed_250$pred, grid_speed_1400$pred)) * 1.4))

# Overlay 250ft curve
lines(pred ~ SPEED_LMT, data = grid_speed_250, col = "navy", lwd = 2, lty = 2)

# Add Legend
legend("topright", legend = c("250 ft. Analysis", "1,400 ft. Analysis"),
       col = c("navy", "firebrick"), lwd = 2, lty = c(2, 1), bty = "n")

# ==============================================================================
# 2. CLOSE PDF DEVICE
# ==============================================================================
dev.off()
