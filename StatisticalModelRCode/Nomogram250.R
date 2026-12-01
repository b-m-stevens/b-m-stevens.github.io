library(R6Nomogram)

# model4.1 comes from 250ftAnalysis.R

crash3.1 <- crash3
crash3.1$Intersecti <- factor(crash3.1$Intersecti)
crash3.1$Bus_Stop_Location <- factor(crash3.1$Bus_Stop_Location)
crash3.1$Bus_Stop_Land_Use <- factor(crash3.1$Bus_Stop_Land_Use)
crash3.1 <- crash3.1[!is.na(crash3.1$StopIntDist),]
crash3.1 <- crash3.1[!is.na(crash3.1$Pedestrian),]
crash3.1 <- crash3.1[!is.na(crash3.1$CrashStopDist),]
crash3.1 <- crash3.1[!is.na(crash3.1$SPEED_LMT),]
crash3.1 <- crash3.1[!is.na(crash3.1$DOT_AADT),]
crash3.1 <- crash3.1[!is.na(crash3.1$AvgBoard),]
crash3.1 <- crash3.1[!is.na(crash3.1$Intersecti),]
crash3.1 <- crash3.1[!is.na(crash3.1$Bus_Stop_Location),]
crash3.1 <- crash3.1[!is.na(crash3.1$Bus_Stop_Land_Use),]
crash3.1 <- crash3.1[!is.na(crash3.1$StopIntDist),]


model4.1.1 <- update(model4.1, data=crash3.1, subset = NULL)


n4.1 <- R6Nomogram$new(model4.1.1)

n4.1$x.pretty.vals$Bus_Stop_Land_Use
n4.1$x.pretty.vals$Bus_Stop_Land_Use <- c("C", "M", "I", "A", "R")

#CrashStopDist:StopLocation
desired_vals <- c(
  "50.7:Cen", "125.6:Cen", "199.5:Cen",
  "50:FS",  "150:FS",  "250:FS",
  "50:NS",  "150:NS",  "250:NS",
  "50:MB",  "150:MB",  "250:MB"
)
# 3. Find the matching positions in the full vector
current_vals <- n4.1$x.pretty.vals$`CrashStopDist:Bus_Stop_Location`
idx <- match(desired_vals, current_vals)
# 4. Subset BOTH x.pretty.vals and x.pretty.points with the exact same indices
n4.1$x.pretty.vals$`CrashStopDist:Bus_Stop_Location`   <- current_vals[idx]
n4.1$x.pretty.points$`CrashStopDist:Bus_Stop_Location` <- n4.1$x.pretty.points$`CrashStopDist:Bus_Stop_Location`[idx]

n4.1$options$txt.pos <- 1.0
#CrashStopDist
n4.1$x.y.offsets$CrashStopDist
n4.1$x.y.offsets$CrashStopDist <- c(1.75, 1, -1.75, -1, -1.75, -1)

n4.1$x.y.offsets$SPEED_LMT
n4.1$x.y.offsets$SPEED_LMT <- c(1, 1, 2, 1, -1, -1, -1)

n4.1$x.y.offsets$DOT_AADT
n4.1$x.y.offsets$DOT_AADT <- c(-1, 1, -1, 1, -1, 1, -1)

n4.1$x.y.offsets$`CrashStopDist:Bus_Stop_Location`
n4.1$x.y.offsets$`CrashStopDist:Bus_Stop_Location` <- c(1, 1, 1, 2, 1, 3, -1, -2.5, -4.5, -1.75, -1, -3.5)

n4.1$x.labels <- c(
  "Crash to Stop Distance",                   # [1] CrashStopDist
  "Speed Limit",                              # [2] SPEED_LMT
  "AADT",                                     # [3] DOT_AADT
  "Average Boarding",                        # [4] AvgBoard
  "Intersection Involved",                   # [5] Intersecti
  "Stop Location",                           # [6] Bus_Stop_Location
  "Stop Land Use",                           # [7] Bus_Stop_Land_Use
  "Stop to Intersection Distance",            # [8] StopIntDist
  "Crash-to-Stop Distance : Stop Location"    # [9] CrashStopDist:Bus_Stop_Location
)

par(family = "serif")
n4.1$plot()
