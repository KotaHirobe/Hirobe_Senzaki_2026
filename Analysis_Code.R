# Checking sound attenuation ####
# install.packages("here")
library(here)
Soundlevel <- read.csv(here("AcousticAttenuation.csv"))

print(head(Soundlevel))

library(ggplot2)
library(tidyr)

long_data <- Soundlevel %>%
  pivot_longer(
    cols = c(d1609, d1616, d1648, d1636, d1628, h1403, h1604, h1803, h201001, h201604, whitenoise, no_sounds),
    names_to = "variable",
    values_to = "value"
  )

ggplot(long_data, aes(x = dist, y = value, color = variable, group = variable)) +
  geom_line() +
  labs(title = "Sound Levels Over Distance", x = "Distance(m)", y = "Sound Level(dBA)") +
  theme_classic(base_size = 22)


# Loading the data ####
merged_data <- read.csv(here("Deer_FID_AD.csv"))

# Delete NA
library(dplyr)
merged_data <- merged_data %>%
  filter(if_all(-actime, ~ !is.na(.)))

# Read "light" as a numeric value
merged_data$light <- as.numeric(merged_data$light)

# Convert the date (numeric) to a datetime value
merged_data$sunrise <- as.POSIXct(paste(merged_data$day, merged_data$sunrise))
merged_data$sunset <- as.POSIXct(paste(merged_data$day, merged_data$sunset))
merged_data$time <- as.POSIXct(paste(merged_data$day, merged_data$time))

# Convert the date to elapsed days
min_date <- min(merged_data$day, na.rm = TRUE)
merged_data$day_count <- as.numeric(difftime(merged_data$day, min_date, units = "days")) +1
head(merged_data)

# Separating daytime and night-time
merged_data$day_or_night <- ifelse(merged_data$time >= merged_data$sunrise & merged_data$time <= merged_data$sunset,
                               "day",
                               ifelse(merged_data$time > merged_data$sunset | merged_data$time < merged_data$sunrise,
                                      "night", NA))

print(head(merged_data))
table(merged_data$day_or_night)

# Convert the time to a decimal value
library(lubridate)
merged_data$time_num <- hour(merged_data$time) + minute(merged_data$time)/60


# Assign site numbers to each observation ####
library(geosphere)

# Add a new column "site_number" with initial values set to NA
merged_data$site_number <- NA

# Assign the same ID to coordinates within a 150 m radius
for (i in 1:nrow(merged_data)) {
  current_coords <- c(merged_data$longitude[i], merged_data$latitude[i])
  distances <- distHaversine(current_coords, 
                             cbind(merged_data$longitude, merged_data$latitude))
  within_radius <- which(distances <= 150)
  merged_data$site_number[within_radius] <- i
}

# Resolve duplicates and assign consecutive numbers
unique_sites <- unique(na.omit(merged_data$site_number))
merged_data$site_number <- match(merged_data$site_number, unique_sites)


###
# Remove one record if the distance is less than 150 m and the date gap is under 7 days
library(dplyr)
merged_data$day <- as.Date(merged_data$day)
merged_data <- merged_data[order(merged_data$site_number, merged_data$number), ]

merged_data <- merged_data %>%
  arrange(site_number, species, day_count) %>% 
  group_by(site_number, species) %>%
  mutate(diff_days = day_count - lag(day_count, default = first(day_count))) %>%
  filter(!(diff_days < 7 & row_number() == 2)) %>%
  dplyr::select(-diff_days) %>%
  ungroup()

head(merged_data)
table(merged_data$species)

# Add seasons
merged_data <- merged_data %>%
  mutate(
    season = case_when(
      format(day, "%m") %in% c("08", "09", "12", "05") ~ "NonMating",
      format(day, "%m") %in% c("10", "11") ~ "Mating"
    )
  )

print(head(merged_data))




# Assign site IDs according to the home range
library(geosphere) 

# Column for site numbers
merged_data$site_number_core <- NA
merged_data$site_number_home <- NA

library(sf)
# Convert to an sf object
Deer_sf <- st_as_sf(merged_data, coords = c("longitude", "latitude"), crs = 4326)
Deer_utm <- st_transform(Deer_sf, crs = 32654)

# Retrieve the bounding box of the Deer dataset
bbox <- st_bbox(Deer_utm)

# Geberate a 5 km * 5km grid
grid <- st_make_grid(
  st_as_sfc(bbox), 
  cellsize = c(5000, 5000), 
  what = "polygons"
) %>% st_as_sf()

# Assign unique IDs to each grid cell
grid <- grid %>% mutate(grid_id = row_number())

# Assign points to grid cells
Deer_with_grid <- st_join(Deer_utm, grid)

unique_sites <- unique(na.omit(Deer_with_grid$grid_id))
Deer_with_grid$grid_id <- match(Deer_with_grid$grid_id, unique_sites)

# Assign the grid ID to site_number_home
merged_data <- merged_data %>% mutate(site_number_home = Deer_with_grid$grid_id)
Deer_with_grid <- Deer_with_grid %>% mutate(site_number_home = Deer_with_grid$grid_id)

print(merged_data)

library(ggplot2)
ggplot() +
  geom_sf(data = grid, fill = NA, color = "gray") + 
  geom_sf(data = Deer_with_grid, aes(color = as.factor(site_number_home)), size = 3) + # ポイント
  labs(color = "Location ID", title = NULL) +
  theme_classic()

library(sf)
library(ggplot2)
library(rnaturalearth)

# Retrieve prefectire-level administrative boundaries of Japan
jp_pref <- rnaturalearth::ne_states(country = "Japan", returnclass = "sf")

# Filter the data to include only Hokkaido
hokkaido <- subset(jp_pref, name == "Hokkaidō")

# Match the CRS to that of the grid
hokkaido2       <- st_transform(hokkaido, st_crs(grid))
Deer_with_grid2 <- st_transform(Deer_with_grid, st_crs(grid))

# Retreive the bounding box as numeric coordinates
bb <- st_bbox(grid)

ggplot() +
  geom_sf(data = hokkaido2, fill = "gray95", color = "gray40", linewidth = 0.4) +
  geom_sf(data = grid,      fill = NA,      color = "gray70", linewidth = 0.3) +
  geom_sf(data = Deer_with_grid2, aes(color = as.factor(site_number_home)), size = 3) +
  labs(color = "Location ID", title = NULL) +
  theme_classic() +
  coord_sf(
    xlim = c(as.numeric(bb["xmin"]), as.numeric(bb["xmax"])),
    ylim = c(as.numeric(bb["ymin"]), as.numeric(bb["ymax"])),
    expand = TRUE
  )  

Deer_with_grid3 <- subset(Deer_with_grid2, FID <= 150)
Deer_with_grid3 <- Deer_with_grid3 %>%
  mutate(grid_id = match(grid_id, sort(unique(grid_id))))

ggplot() +
  geom_sf(data = hokkaido2, fill = "gray95", color = "gray40", linewidth = 0.4) +
  geom_sf(data = grid,      fill = NA,      color = "gray70", linewidth = 0.3) +
  geom_sf(data = Deer_with_grid3, aes(color = as.factor(grid_id)), size = 3) +
  labs(color = "Location ID", title = NULL) +
  theme_classic() +
  coord_sf(
    xlim = c(as.numeric(bb["xmin"]), as.numeric(bb["xmax"])),
    ylim = c(as.numeric(bb["ymin"]), as.numeric(bb["ymax"])),
    expand = TRUE
  )  



# LMM ####
library(lme4)
library(Matrix)

Deer <- subset(merged_data, FID <= 150)
Deer$log_light <- log((Deer$light)+1)

# Correlation efficient
cor_vars <- Deer %>%
  dplyr::select(where(is.numeric))

cor_matrix <- cor(cor_vars, use = "complete.obs", method = "pearson")
print(cor_matrix)

# Split cues into separate variables
Deer <- Deer %>%
  mutate(
    human_visual = factor(ifelse(cues %in% c(
      "human_vi", "human_vi_ac", "human_vi_dog_ac", "human_vi_no",
      "human_vi_dog_vi", "human_vi_ac_dog_vi", "human_vi_dog_vi_ac",
      "human_vi_no_dog_vi", "human_vi_dog_vi_cover", "human_vi_dog_vi_ac_cover"
    ), 1, 0)),
    
    dog_visual = factor(ifelse(cues %in% c(
      "human_vi_dog_vi", "human_vi_ac_dog_vi",
      "human_vi_dog_vi_ac", "human_vi_no_dog_vi"
    ), 1, 0)),
    
    blinddog_visual = factor(ifelse(cues %in% c(
      "human_vi_dog_vi_cover", "human_vi_dog_vi_ac_cover"
    ), 1, 0)),
    
    human_acoustic = factor(ifelse(cues %in% c(
      "human_vi_ac", "human_vi_ac_dog_vi"
    ), 1, 0)),
    
    dog_acoustic = factor(ifelse(cues %in% c(
      "human_vi_dog_vi_ac", "human_vi_dog_ac", "human_vi_dog_vi_ac_cover"
    ), 1, 0)),
    
    noise_acoustic = factor(ifelse(cues %in% c(
      "human_vi_no", "human_vi_no_dog_vi"
    ), 1, 0)),
    
    no_acoustic = factor(ifelse(cues %in% c(
      "human_vi", "human_vi_dog_vi", "human_vi_dog_vi_cover"
    ), 1, 0))
  )


# Preliminary analysis: test the effect of playback voiced duration on FID
deer_prep <- Deer[Deer$human_acoustic == 1,]
deer_prep$actime <- as.numeric(deer_prep$actime)

prep_deer_model <- lm(
  FID ~ log_light + SD + flock + AvgWind + season + actime,
  data = deer_prep
)

summary(prep_deer_model)

prep_AD <- lm(
  AD ~ log_light + SD + flock + AvgWind + season + actime,
  data = deer_prep
)

summary(prep_AD)

library(dplyr)

Deer <- Deer %>%
  mutate(
    dog_visual      = factor(dog_visual,      levels = c(0, 1)),
    blinddog_visual = factor(blinddog_visual, levels = c(0, 1)),
    human_acoustic  = factor(human_acoustic,  levels = c(0, 1)),
    dog_acoustic    = factor(dog_acoustic,    levels = c(0, 1)),
    noise_acoustic  = factor(noise_acoustic,  levels = c(0, 1))
  )

Deer$season <- factor(Deer$season)  


# Fit an LMM using lmer()
Deer_model <- lmer(
  FID ~ 
    dog_visual + 
    blinddog_visual + 
    human_acoustic + 
    dog_acoustic + 
    dog_visual:human_acoustic + 
    dog_visual:dog_acoustic +
    noise_acoustic + 
    log_light +
    SD + 
    flock +
    AvgWind + 
    season + 
    (1 | site_number_home),
  data = Deer
)

summary(Deer_model)
signif(summary(Deer_model)$coefficients, 3)

library(lmerTest)

Deer_model_p <- lmer(
  FID ~ dog_visual + blinddog_visual + human_acoustic + dog_acoustic +
    dog_visual:human_acoustic + dog_visual:dog_acoustic + noise_acoustic +
    log_light + SD + flock + AvgWind + season + (1 | site_number_home),
  data = Deer
)

summary(Deer_model_p)

library(performance)
# Calculate and inspect R2 values
model_r2 <- r2_nakagawa(Deer_model)
print(model_r2)

# Check the correlation efficient
library(car)
vif(lm(FID ~ 
         dog_visual + 
         blinddog_visual + 
         human_acoustic + 
         dog_acoustic + 
         dog_visual:human_acoustic + 
         dog_visual:dog_acoustic +
         noise_acoustic + 
         log_light +
         SD + 
         flock +
         AvgWind + 
         season,
       data = Deer))

# =====================================================================
# FID analysis: evidence for using the log-normal error structure with
# log-transformed SD as the main model
#
#   MAIN analysis        : data after exclusion (FID <= 150), n = 266
#   SENSITIVITY analysis : all data (no exclusion), n = 288
#
# Prerequisite in the R session: merged_data
# Outputs: console tables + CSV files and TIFF figures in out_dir
# =====================================================================
library(lme4)
library(lmerTest)     # Satterthwaite p-values (load after lme4)
library(dplyr)
library(tidyr)
library(DHARMa)
library(broom.mixed)

out_dir <- "FID_results"
dir.create(out_dir, showWarnings = FALSE)

# All figures are saved as TIFF (LZW-compressed, 300 dpi); size is given in inches
open_tiff <- function(name, width, height, res = 300) {
  tiff(file.path(out_dir, paste0(name, ".tiff")),
       width = width, height = height, units = "in", res = res, compression = "lzw")
}

# ---------------------------------------------------------------------
# 0. Data preparation
#    prep_deer() builds the cue dummies, log_light and the factors, so that the
#    same definitions are applied to the main data and to the all-data set.
#    (AD_analysis_report.R reuses this function.)
# ---------------------------------------------------------------------
prep_deer <- function(data) {
  cues_human_visual <- c(
    "human_vi", "human_vi_ac", "human_vi_dog_ac", "human_vi_no",
    "human_vi_dog_vi", "human_vi_ac_dog_vi", "human_vi_dog_vi_ac",
    "human_vi_no_dog_vi", "human_vi_dog_vi_cover", "human_vi_dog_vi_ac_cover"
  )
  cues_dog_visual      <- c("human_vi_dog_vi", "human_vi_ac_dog_vi",
                            "human_vi_dog_vi_ac", "human_vi_no_dog_vi")
  cues_blinddog_visual <- c("human_vi_dog_vi_cover", "human_vi_dog_vi_ac_cover")
  cues_human_acoustic  <- c("human_vi_ac", "human_vi_ac_dog_vi")
  cues_dog_acoustic    <- c("human_vi_dog_vi_ac", "human_vi_dog_ac",
                            "human_vi_dog_vi_ac_cover")
  cues_noise_acoustic  <- c("human_vi_no", "human_vi_no_dog_vi")
  cues_no_acoustic     <- c("human_vi", "human_vi_dog_vi", "human_vi_dog_vi_cover")
  
  # 0/1 factor with fixed levels, so that levels are identical across datasets
  to_flag <- function(x, set) factor(as.integer(x %in% set), levels = c(0, 1))
  
  data %>%
    mutate(
      log_light       = log(light + 1),
      human_visual    = to_flag(cues, cues_human_visual),
      dog_visual      = to_flag(cues, cues_dog_visual),
      blinddog_visual = to_flag(cues, cues_blinddog_visual),
      human_acoustic  = to_flag(cues, cues_human_acoustic),
      dog_acoustic    = to_flag(cues, cues_dog_acoustic),
      noise_acoustic  = to_flag(cues, cues_noise_acoustic),
      no_acoustic     = to_flag(cues, cues_no_acoustic),
      season          = factor(season)
    )
}

vars_needed <- c("FID", "dog_visual", "blinddog_visual", "human_acoustic",
                 "dog_acoustic", "noise_acoustic", "log_light", "SD",
                 "flock", "AvgWind", "season", "site_number_home")

prep_FID <- function(d) {
  n0 <- nrow(d)
  d  <- d %>% filter(if_all(all_of(vars_needed), ~ !is.na(.)))
  cat("n =", nrow(d), "(dropped", n0 - nrow(d), "rows with missing values)",
      "/ range(FID) =", range(d$FID), "/ FID <= 0:", sum(d$FID <= 0), "\n")
  stopifnot(all(d$FID > 0))   # if any FID is 0, consider log(FID + 1) instead
  d$log_FID <- log(d$FID)
  d
}

Deer     <- prep_deer(subset(merged_data, FID <= 150))
Deer_all <- prep_deer(merged_data)

Deer_FID     <- prep_FID(Deer)       # MAIN analysis (expected n = 266)
Deer_FID_all <- prep_FID(Deer_all)   # SENSITIVITY analysis only (expected n = 288)
cat("MAIN analysis n =", nrow(Deer_FID), "| SENSITIVITY (all data) n =", nrow(Deer_FID_all), "\n")
if (nrow(Deer_FID) != 266)
  warning("Main-analysis n is not 266: check merged_data and the FID <= 150 filter.")

# ---------------------------------------------------------------------
# 1. Predictor checks (correlation and collinearity), main data
# ---------------------------------------------------------------------
cor_mat <- cor(Deer_FID[, c("FID", "SD", "flock", "AvgWind", "log_light")],
               use = "complete.obs", method = "pearson")
cat("\n=== Correlation matrix of continuous variables (main data) ===\n")
print(round(cor_mat, 2))
write.csv(round(cor_mat, 3), file.path(out_dir, "table0_correlation.csv"))

if (requireNamespace("car", quietly = TRUE)) {
  # VIF from a fixed-effects-only linear model (main effects only)
  vif_fit <- lm(FID ~ dog_visual + blinddog_visual + human_acoustic + dog_acoustic +
                  noise_acoustic + log_light + SD + flock + AvgWind + season,
                data = Deer_FID)
  cat("\n=== (G)VIF of the fixed effects (main effects only) ===\n")
  print(car::vif(vif_fit))
}

# ---------------------------------------------------------------------
# 2. Model-fitting helper
#    NOTE: update() is deliberately not used; always call fit() so that
#    the data and the formula are explicit.
#    Gamma GLMM was not retained as a candidate because it did not converge.
# ---------------------------------------------------------------------
rhs_core <- "dog_visual + blinddog_visual + human_acoustic + dog_acoustic +
             dog_visual:human_acoustic + dog_visual:dog_acoustic + noise_acoustic +
             log_light + AvgWind + season + (1 | site_number_home)"

fit <- function(resp, sd_term, data, flock = TRUE, REML = FALSE) {
  rhs <- paste(rhs_core, "+", sd_term, if (flock) "+ flock" else "")
  lmer(as.formula(paste(resp, "~", rhs)), data = data, REML = REML)
}

# ---------------------------------------------------------------------
# 3. Shape of the FID-SD relationship (exploratory figure)
#    The decision to log-transform SD is based on the DHARMa residual-vs-SD
#    figure created in section 5 (fig_DHARMa_resid_vs_SD).
# ---------------------------------------------------------------------
open_tiff("fig_FID_vs_SD", width = 10, height = 3.5)
par(mfrow = c(1, 2))
plot(Deer_FID$SD, Deer_FID$log_FID, xlab = "SD", ylab = "log(FID)")
lines(lowess(Deer_FID$SD, Deer_FID$log_FID), col = "red")
plot(log(Deer_FID$SD), Deer_FID$log_FID, xlab = "log(SD)", ylab = "log(FID)")
lines(lowess(log(Deer_FID$SD), Deer_FID$log_FID), col = "red")
par(mfrow = c(1, 1))
dev.off()

# ---------------------------------------------------------------------
# 4. Candidate error structures / SD forms (ML fits, same data)
#    Candidates include flock (same as the original model).
# ---------------------------------------------------------------------
cand_ML <- list(
  Gaussian_SD     = fit("FID",     "SD",      Deer_FID),
  Gaussian_logSD  = fit("FID",     "log(SD)", Deer_FID),
  LogNormal_SD    = fit("log_FID", "SD",      Deer_FID),
  LogNormal_logSD = fit("log_FID", "log(SD)", Deer_FID)
)
stopifnot(length(unique(sapply(cand_ML, nobs))) == 1)   # identical n for all models

# AIC/BIC on the original FID scale: models with log(FID) as the response
# need the Jacobian term +2 * sum(log(FID)).
jac    <- 2 * sum(log(Deer_FID$FID))
is_log <- grepl("^LogNormal", names(cand_ML))
aic_tab <- data.frame(
  model = names(cand_ML),
  n     = sapply(cand_ML, nobs),
  npar  = sapply(cand_ML, function(m) attr(logLik(m), "df")),
  AIC   = sapply(cand_ML, AIC) + ifelse(is_log, jac, 0),
  BIC   = sapply(cand_ML, BIC) + ifelse(is_log, jac, 0),
  row.names = NULL
)
aic_tab$dAIC   <- aic_tab$AIC - min(aic_tab$AIC)
aic_tab$dBIC   <- aic_tab$BIC - min(aic_tab$BIC)
aic_tab$AIC_wt <- exp(-aic_tab$dAIC / 2) / sum(exp(-aic_tab$dAIC / 2))
cat("\n=== Table 1. Information criteria (original FID scale) ===\n")
print(aic_tab, digits = 4)
write.csv(aic_tab, file.path(out_dir, "table1_AIC_BIC.csv"), row.names = FALSE)

# ---------------------------------------------------------------------
# 5. Residual diagnostics for all candidates (DHARMa, REML fits)
# ---------------------------------------------------------------------
cand_REML <- list(
  Gaussian_SD     = fit("FID",     "SD",      Deer_FID, REML = TRUE),
  Gaussian_logSD  = fit("FID",     "log(SD)", Deer_FID, REML = TRUE),
  LogNormal_SD    = fit("log_FID", "SD",      Deer_FID, REML = TRUE),
  LogNormal_logSD = fit("log_FID", "log(SD)", Deer_FID, REML = TRUE)
)

diag_row <- function(m, name, save_plot = TRUE) {
  sim <- simulateResiduals(m, n = 1000, seed = 123)
  if (save_plot) {
    open_tiff(paste0("fig_DHARMa_", name), width = 9, height = 6)
    plot(sim, main = name)
    dev.off()
  }
  g <- function(expr) tryCatch(expr, error = function(e) NA_real_)
  disp <- testDispersion(sim, plot = FALSE)
  outl <- testOutliers(sim, plot = FALSE)
  data.frame(
    model        = name,
    n            = nobs(m),
    KS_p         = g(testUniformity(sim, plot = FALSE)$p.value),
    dispersion   = unname(g(disp$statistic)),
    dispersion_p = g(disp$p.value),
    n_outliers   = unname(g(outl$statistic)),
    outlier_p    = g(outl$p.value),
    quantile_p   = g(testQuantiles(sim, plot = FALSE)$p.value),  # combined quantile test
    singular     = isSingular(m)
  )
}
diag_tab <- bind_rows(lapply(names(cand_REML), function(nm) diag_row(cand_REML[[nm]], nm)))
cat("\n=== Table 2. DHARMa diagnostics of the candidate models ===\n")
print(diag_tab, digits = 3)
write.csv(diag_tab, file.path(out_dir, "table2_DHARMa_diagnostics.csv"), row.names = FALSE)

# DHARMa residuals vs SD for the log-normal models with linear SD and with log(SD).
# This is the diagnostic that motivated log-transforming SD.
open_tiff("fig_DHARMa_resid_vs_SD", width = 10, height = 4)
par(mfrow = c(1, 2))
plotResiduals(simulateResiduals(cand_REML$LogNormal_SD, n = 1000, seed = 123),
              Deer_FID$SD, xlab = "SD", main = "Log-normal, linear SD")
plotResiduals(simulateResiduals(cand_REML$LogNormal_logSD, n = 1000, seed = 123),
              Deer_FID$SD, xlab = "SD", main = "Log-normal, log(SD)")
par(mfrow = c(1, 1))
dev.off()

# ---------------------------------------------------------------------
# 6. Final model: log-normal error structure + log(SD), without flock
#    (flock is excluded because it may itself be influenced by the response)
# ---------------------------------------------------------------------
m_final <- fit("log_FID", "log(SD)", Deer_FID, flock = FALSE, REML = TRUE)
cat("\n=== Final model summary ===\n")
print(summary(m_final))
cat("Singular fit:", isSingular(m_final), "\n")

# DHARMa diagnostics of the final model, including residuals vs predictors
sim_final <- simulateResiduals(m_final, n = 1000, seed = 123)
open_tiff("fig_DHARMa_final", width = 9, height = 6)
plot(sim_final, main = "Final model")
dev.off()
open_tiff("fig_DHARMa_final_predictors", width = 9, height = 7)
par(mfrow = c(2, 2))
plotResiduals(sim_final, Deer_FID$SD,        xlab = "SD")
plotResiduals(sim_final, Deer_FID$AvgWind,   xlab = "AvgWind")
plotResiduals(sim_final, Deer_FID$log_light, xlab = "log_light")
plotResiduals(sim_final, Deer_FID$season,    xlab = "season")
par(mfrow = c(1, 1))
dev.off()
print(testDispersion(sim_final, plot = FALSE))
print(testOutliers(sim_final, plot = FALSE))

# Effect sizes: exp(estimate) = multiplicative effect on the median FID.
# The log(SD) row is a power-law exponent (FID is proportional to SD^b), not a ratio.
eff_tab <- tidy(m_final, "fixed", conf.int = TRUE) %>%
  filter(term != "(Intercept)") %>%
  mutate(
    ratio      = ifelse(term == "log(SD)", NA, exp(estimate)),
    ratio_low  = ifelse(term == "log(SD)", NA, exp(conf.low)),
    ratio_high = ifelse(term == "log(SD)", NA, exp(conf.high)),
    pct_change = (ratio - 1) * 100
  ) %>%
  select(term, estimate, conf.low, conf.high, ratio, ratio_low, ratio_high,
         pct_change, p.value)
cat("\n=== Table 3. Fixed effects of the final model (main data, n =", nobs(m_final), ") ===\n")
print(eff_tab, n = Inf, width = Inf)
write.csv(eff_tab, file.path(out_dir, "table3_final_model_effects.csv"), row.names = FALSE)

# ---------------------------------------------------------------------
# 7. Sensitivity analyses
#    (a) original Gaussian model (SD linear, with flock), (b) with flock,
#    (c) all data (n = 288), (d) Gaussian error structure with log(SD)
# ---------------------------------------------------------------------
sens <- list(
  Final                 = m_final,
  Original_Gaussian     = fit("FID",     "SD",      Deer_FID, flock = TRUE,  REML = TRUE),
  With_flock            = fit("log_FID", "log(SD)", Deer_FID, flock = TRUE,  REML = TRUE),
  All_data              = fit("log_FID", "log(SD)", Deer_FID_all, flock = FALSE, REML = TRUE),
  Gaussian_logSD        = fit("FID",     "log(SD)", Deer_FID, flock = FALSE, REML = TRUE)
)
sens_n <- data.frame(
  model   = names(sens),
  n       = sapply(sens, nobs),
  dataset = ifelse(names(sens) == "All_data", "Sensitivity (all data)", "Main data (FID <= 150)"),
  row.names = NULL
)
cat("\nSample sizes of the main and sensitivity models:\n"); print(sens_n)
write.csv(sens_n, file.path(out_dir, "table4_sample_sizes.csv"), row.names = FALSE)

sens_long <- bind_rows(lapply(names(sens), function(nm)
  tidy(sens[[nm]], "fixed") %>% mutate(model = nm))) %>%
  filter(term != "(Intercept)") %>%
  mutate(term = ifelse(term %in% c("SD", "log(SD)"), "SD_term", term))

sens_tab <- sens_long %>%
  select(model, term, estimate, p.value) %>%
  pivot_wider(names_from = model, values_from = c(estimate, p.value))
cat("\n=== Table 4. Robustness of fixed effects (sign and p-value across models) ===\n")
cat("(Gaussian estimates are in metres, others on the log scale: compare sign and p only)\n")
print(sens_tab, n = Inf, width = Inf)
write.csv(sens_tab, file.path(out_dir, "table4_sensitivity_coefficients.csv"), row.names = FALSE)

# Agreement with the final model: same sign and same significance (p < 0.05),
# counted over the terms that are present in the final model
final_ref <- sens_long %>%
  filter(model == "Final") %>%
  transmute(term, sign_final = sign(estimate), sig_final = (p.value < 0.05))
agree_tab <- sens_long %>%
  filter(model != "Final") %>%
  inner_join(final_ref, by = "term") %>%
  mutate(same_sign = sign(estimate) == sign_final,
         same_sig  = (p.value < 0.05) == sig_final) %>%
  group_by(model) %>%
  summarise(n_terms = n(), same_sign = sum(same_sign), same_significance = sum(same_sig))
cat("\n=== Table 5. Agreement with the final model (number of terms) ===\n")
print(agree_tab)
write.csv(agree_tab, file.path(out_dir, "table5_agreement.csv"), row.names = FALSE)

# DHARMa diagnostics for the all-data model (sensitivity analysis)
cat("\n=== DHARMa diagnostics of the all-data model ===\n")
print(diag_row(sens$All_data, "All_data"), digits = 3)

cat("\nDone. Tables and figures were saved in:", normalizePath(out_dir), "\n")

# Calculate the confidence intervals
conf_intervals_Deer <- confint(m_final, method = "Wald")
print(conf_intervals_Deer)

conf_intervals_Deer <- conf_intervals_Deer[!rownames(conf_intervals_Deer) %in% c(".sig01", ".sig02",  ".sigma"), ]
estimates <- summary(m_final)$coefficients

# Convert to a data frame
results <- data.frame(
  term = rownames(estimates),
  estimate = estimates[, "Estimate"],
  lwr = conf_intervals_Deer[, 1],
  upr = conf_intervals_Deer[, 2]
)
# Remove rows containing NA values
results <- na.omit(results)
print(results)
signif(results$lwr, 3)
signif(results$upr, 3)


# Estimate FID values
library(emmeans)

emmeans_FID <- emmeans(
  m_final,
  ~ dog_visual * blinddog_visual * human_acoustic * dog_acoustic * noise_acoustic,
  tran = "log")

plot(emmeans_FID)
emm_df <- as.data.frame(emmeans_FID, type = "response")


sub_8 <- subset(
  emm_df,
  (dog_visual == "0" & blinddog_visual == "0" & human_acoustic == "0" &
     dog_acoustic == "0" & noise_acoustic == "0") |
    # 2) dog_visual1: dog_visual="1"
    (dog_visual == "1" & blinddog_visual == "0" & human_acoustic == "0" &
       dog_acoustic == "0" & noise_acoustic == "0") |
    # 3) blinddog_visual1
    (dog_visual == "0" & blinddog_visual == "1" & human_acoustic == "0" &
       dog_acoustic == "0" & noise_acoustic == "0") |
    # 4) human_acoustic1
    (dog_visual == "0" & blinddog_visual == "0" & human_acoustic == "1" &
       dog_acoustic == "0" & noise_acoustic == "0") |
    # 5) dog_acoustic1
    (dog_visual == "0" & blinddog_visual == "0" & human_acoustic == "0" &
       dog_acoustic == "1" & noise_acoustic == "0") |
    # 6) noise_acoustic1
    (dog_visual == "0" & blinddog_visual == "0" & human_acoustic == "0" &
       dog_acoustic == "0" & noise_acoustic == "1") |
    # 7) dog_visual1:human_acoustic1
    (dog_visual == "1" & blinddog_visual == "0" & human_acoustic == "1" &
       dog_acoustic == "0" & noise_acoustic == "0") |
    # 8) dog_visual1:dog_acoustic1
    (dog_visual == "1" & blinddog_visual == "0" & human_acoustic == "0" &
       dog_acoustic == "1" & noise_acoustic == "0") )

library(dplyr)

sub_8 <- sub_8 %>%
  mutate(
    scenario = case_when(
      dog_visual == "0" & blinddog_visual == "0" & human_acoustic == "0" &
        dog_acoustic == "0" & noise_acoustic == "0" ~ "Intercept",
      dog_visual == "1" & blinddog_visual == "0" & human_acoustic == "0" &
        dog_acoustic == "0" & noise_acoustic == "0" ~ "dog_visual1",
      blinddog_visual == "1" & dog_visual == "0" & human_acoustic == "0" &
        dog_acoustic == "0" & noise_acoustic == "0" ~ "blinddog_visual1",
      human_acoustic == "1" & dog_visual == "0" & blinddog_visual == "0" &
        dog_acoustic == "0" & noise_acoustic == "0" ~ "human_acoustic1",
      dog_acoustic == "1" & dog_visual == "0" & blinddog_visual == "0" &
        human_acoustic == "0" & noise_acoustic == "0" ~ "dog_acoustic1",
      noise_acoustic == "1" & dog_visual == "0" & blinddog_visual == "0" &
        human_acoustic == "0" & dog_acoustic == "0" ~ "noise_acoustic1",
      dog_visual == "1" & human_acoustic == "1" &
        blinddog_visual == "0" & dog_acoustic == "0" & noise_acoustic == "0" ~
        "dog_visual1:human_acoustic1",
      dog_visual == "1" & dog_acoustic == "1" &
        blinddog_visual == "0" & human_acoustic == "0" & noise_acoustic == "0" ~
        "dog_visual1:dog_acoustic1"    ),
    scenario = factor(
      scenario,
      levels = c("Intercept",
                 "dog_visual1",
                 "blinddog_visual1",
                 "human_acoustic1",
                 "dog_acoustic1",
                 "noise_acoustic1",
                 "dog_visual1:human_acoustic1",
                 "dog_visual1:dog_acoustic1")
    )
  )

print(sub_8)

sub_8 <- sub_8 %>%
  mutate(
    group = case_when(
      scenario %in% c("blinddog_visual1", "noise_acoustic1") ~ "Control",
      scenario == "human_acoustic1"                   ~ "Human",
      scenario %in% c("dog_visual1",
                      "dog_acoustic1")                ~ "Dog",
      scenario %in% c("dog_visual1:human_acoustic1",
                      "dog_visual1:dog_acoustic1"
                      )    ~ "Interaction",
      scenario == "Intercept" ~ "Baseline" 
    ),
    group = factor(group, levels = c("Baseline", "Human", "Dog", "Interaction", "Control")),
    
    
    scenario_lab = case_when(
      scenario == "Intercept"                    ~ "Baseline (Approaching surveyor only)",
      scenario == "dog_visual1"                  ~ "Dog decoy",
      scenario == "blinddog_visual1"             ~ "Covered dog decoy",
      scenario == "human_acoustic1"              ~ "Human voice",
      scenario == "dog_acoustic1"                ~ "Dog barking",
      scenario == "noise_acoustic1"              ~ "White noise",
      scenario == "dog_visual1:human_acoustic1"  ~ "Dog decoy + Human voice",
      scenario == "dog_visual1:dog_acoustic1"    ~ "Dog decoy + Dog barking"
    ),
    scenario_lab = factor(
      scenario_lab,
      levels = c(
        "Baseline (Approaching surveyor only)",
        "Human voice",
        "Dog decoy",
        "Dog barking",
        "Dog decoy + Human voice",
        "Dog decoy + Dog barking",
        "Covered dog decoy",
        "White noise"
      )
    )
  )


library(ggplot2)

ggplot(sub_8, aes(x = scenario_lab, y = response)) +
  geom_point(size = 4) +
  geom_errorbar(aes(ymin = lower.CL, ymax = upper.CL), width = 0.2, linewidth = 1) +
  xlab(NULL) +
  ylab("Predicted FID (m)") +
  theme_classic() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        plot.margin = margin(t = 5, r = 5, b = 5, l = 50)) 




# AD ####
Deer_model_AD <- lmer(
  AD ~ dog_visual + 
    blinddog_visual + 
    human_acoustic + 
    dog_acoustic + 
    dog_visual:human_acoustic + 
    dog_visual:dog_acoustic +
    noise_acoustic + 
    log_light +
    SD + 
    flock +
    AvgWind + 
    season +  
    (1 | site_number_home),
  data = Deer
)

summary(Deer_model_AD)

library(lmerTest)

Deer_model_AD_p <- lmer(
  AD ~ dog_visual + blinddog_visual + human_acoustic + dog_acoustic +
    dog_visual:human_acoustic + dog_visual:dog_acoustic + noise_acoustic +
    log_light + SD + flock + AvgWind + season + (1 | site_number_home),
  data = Deer
)

summary(Deer_model_AD_p)

library(performance)
# calculate and inspect the R2 values
model_r2_AD <- r2_nakagawa(Deer_model_AD)
print(model_r2_AD)

# =====================================================================
# AD analysis: evidence for using the log-normal error structure with
# log-transformed SD as the main model (same procedure as for FID)
#
# Prerequisites in the R session:
#   - merged_data, and the function prep_deer()
# Outputs: console tables + CSV files and TIFF figures in out_dir
# =====================================================================
library(lme4)
library(lmerTest)     # Satterthwaite p-values (load after lme4)
library(dplyr)
library(tidyr)
library(DHARMa)
library(broom.mixed)

out_dir <- "AD_results"
dir.create(out_dir, showWarnings = FALSE)

# All figures are saved as TIFF (LZW-compressed, 300 dpi); size is given in inches
open_tiff <- function(name, width, height, res = 300) {
  tiff(file.path(out_dir, paste0(name, ".tiff")),
       width = width, height = height, units = "in", res = res, compression = "lzw")
}

# ---------------------------------------------------------------------
# 0. Data preparation
# ---------------------------------------------------------------------
Deer     <- prep_deer(subset(merged_data, FID <= 150))   # main dataset (after exclusion)
Deer_all <- prep_deer(merged_data)                       # all data (sensitivity analysis)

vars_needed <- c("AD", "dog_visual", "blinddog_visual", "human_acoustic",
                 "dog_acoustic", "noise_acoustic", "log_light", "SD",
                 "flock", "AvgWind", "season", "site_number_home")

prep_AD <- function(d) {
  n0 <- nrow(d)
  d  <- d %>% filter(if_all(all_of(vars_needed), ~ !is.na(.)))
  cat("n =", nrow(d), "(dropped", n0 - nrow(d), "rows with missing values)",
      "/ range(AD) =", range(d$AD), "/ AD <= 0:", sum(d$AD <= 0),
      "/ AD > SD:", sum(d$AD > d$SD), "\n")
  stopifnot(all(d$AD > 0))   # if any AD is 0, consider log(AD + 1) instead
  d$log_AD <- log(d$AD)
  d$ratio  <- d$AD / d$SD    # AD cannot exceed SD by design (ratio <= 1)
  d
}
Deer_AD     <- prep_AD(Deer)        # MAIN analysis: FID <= 150 subset (expected n = 266, as for FID)
Deer_AD_all <- prep_AD(Deer_all)    # SENSITIVITY analysis only: all data (expected n = 288)
cat("MAIN analysis n =", nrow(Deer_AD), "| SENSITIVITY (all data) n =", nrow(Deer_AD_all), "\n")
if (nrow(Deer_AD) != 266)
  warning("Main-analysis n is not 266: check merged_data, the FID <= 150 filter and missing AD values.")

# ---------------------------------------------------------------------
# 1. Shape of the AD-SD relationship (justifies log(SD))
# ---------------------------------------------------------------------
open_tiff("fig_AD_vs_SD", width = 10, height = 3.5)
par(mfrow = c(1, 3))
plot(Deer_AD$SD, Deer_AD$log_AD, xlab = "SD", ylab = "log(AD)")
lines(lowess(Deer_AD$SD, Deer_AD$log_AD), col = "red")
plot(log(Deer_AD$SD), Deer_AD$log_AD, xlab = "log(SD)", ylab = "log(AD)")
lines(lowess(log(Deer_AD$SD), Deer_AD$log_AD), col = "red")
abline(0, 1, col = "blue", lty = 2)            # AD = SD (upper bound)
hist(Deer_AD$ratio, main = "AD / SD", xlab = "AD / SD")
par(mfrow = c(1, 1))
dev.off()
print(summary(Deer_AD$ratio))

# ---------------------------------------------------------------------
# 2. Model-fitting helper
#    NOTE: update() is deliberately not used; always call fit() so that
#    the data and the formula are explicit.
# ---------------------------------------------------------------------
rhs_core <- "dog_visual + blinddog_visual + human_acoustic + dog_acoustic +
             dog_visual:human_acoustic + dog_visual:dog_acoustic + noise_acoustic +
             log_light + AvgWind + season + (1 | site_number_home)"

fit <- function(resp, sd_term, data, flock = TRUE, REML = FALSE) {
  rhs <- paste(rhs_core, "+", sd_term, if (flock) "+ flock" else "")
  lmer(as.formula(paste(resp, "~", rhs)), data = data, REML = REML)
}

# ---------------------------------------------------------------------
# 3. Candidate error structures / SD forms (ML fits, same data, n = nrow(Deer_AD))
#    Candidates include flock so that they match the FID comparison.
# ---------------------------------------------------------------------
cand_ML <- list(
  Gaussian_SD     = fit("AD",     "SD",      Deer_AD),
  Gaussian_logSD  = fit("AD",     "log(SD)", Deer_AD),
  LogNormal_SD    = fit("log_AD", "SD",      Deer_AD),
  LogNormal_logSD = fit("log_AD", "log(SD)", Deer_AD)
)
stopifnot(length(unique(sapply(cand_ML, nobs))) == 1)   # identical n for all models

# AIC/BIC on the original AD scale: models with log(AD) as the response
# need the Jacobian term +2 * sum(log(AD)).
jac <- 2 * sum(log(Deer_AD$AD))
is_log <- grepl("^LogNormal", names(cand_ML))
aic_tab <- data.frame(
  model = names(cand_ML),
  n     = sapply(cand_ML, nobs),
  npar  = sapply(cand_ML, function(m) attr(logLik(m), "df")),
  AIC   = sapply(cand_ML, AIC) + ifelse(is_log, jac, 0),
  BIC   = sapply(cand_ML, BIC) + ifelse(is_log, jac, 0),
  row.names = NULL
)
aic_tab$dAIC    <- aic_tab$AIC - min(aic_tab$AIC)
aic_tab$dBIC    <- aic_tab$BIC - min(aic_tab$BIC)
aic_tab$AIC_wt  <- exp(-aic_tab$dAIC / 2) / sum(exp(-aic_tab$dAIC / 2))
cat("\n=== Table 1. Information criteria (original AD scale) ===\n")
print(aic_tab, digits = 4)
write.csv(aic_tab, file.path(out_dir, "table1_AIC_BIC.csv"), row.names = FALSE)

# ---------------------------------------------------------------------
# 4. Residual diagnostics for all candidates (DHARMa, REML fits)
# ---------------------------------------------------------------------
cand_REML <- list(
  Gaussian_SD     = fit("AD",     "SD",      Deer_AD, REML = TRUE),
  Gaussian_logSD  = fit("AD",     "log(SD)", Deer_AD, REML = TRUE),
  LogNormal_SD    = fit("log_AD", "SD",      Deer_AD, REML = TRUE),
  LogNormal_logSD = fit("log_AD", "log(SD)", Deer_AD, REML = TRUE)
)

diag_row <- function(m, name, save_plot = TRUE) {
  sim <- simulateResiduals(m, n = 1000, seed = 123)
  if (save_plot) {
    open_tiff(paste0("fig_DHARMa_", name), width = 9, height = 6)
    plot(sim, main = name)
    dev.off()
  }
  g <- function(expr) tryCatch(expr, error = function(e) NA_real_)
  disp <- testDispersion(sim, plot = FALSE)
  outl <- testOutliers(sim, plot = FALSE)
  data.frame(
    model        = name,
    n            = nobs(m),
    KS_p         = g(testUniformity(sim, plot = FALSE)$p.value),
    dispersion   = unname(g(disp$statistic)),
    dispersion_p = g(disp$p.value),
    n_outliers   = unname(g(outl$statistic)),
    outlier_p    = g(outl$p.value),
    quantile_p   = g(testQuantiles(sim, plot = FALSE)$p.value),  # combined quantile test
    singular     = isSingular(m)
  )
}
diag_tab <- bind_rows(lapply(names(cand_REML), function(nm) diag_row(cand_REML[[nm]], nm)))
cat("\n=== Table 2. DHARMa diagnostics of the candidate models ===\n")
print(diag_tab, digits = 3)
write.csv(diag_tab, file.path(out_dir, "table2_DHARMa_diagnostics.csv"), row.names = FALSE)

# DHARMa residuals vs SD for the log-normal models with linear SD and with log(SD).
# This is the diagnostic that motivated log-transforming SD.
open_tiff("fig_DHARMa_resid_vs_SD", width = 10, height = 4)
par(mfrow = c(1, 2))
plotResiduals(simulateResiduals(cand_REML$LogNormal_SD, n = 1000, seed = 123),
              Deer_AD$SD, xlab = "SD", main = "Log-normal, linear SD")
plotResiduals(simulateResiduals(cand_REML$LogNormal_logSD, n = 1000, seed = 123),
              Deer_AD$SD, xlab = "SD", main = "Log-normal, log(SD)")
par(mfrow = c(1, 1))
dev.off()

# ---------------------------------------------------------------------
# 5. Final model: log-normal error structure + log(SD), without flock
# ---------------------------------------------------------------------
m_final <- fit("log_AD", "log(SD)", Deer_AD, flock = FALSE, REML = TRUE)
cat("\n=== Final model summary ===\n")
print(summary(m_final))
cat("Singular fit:", isSingular(m_final), "\n")

# DHARMa diagnostics of the final model, including residuals vs predictors
sim_final <- simulateResiduals(m_final, n = 1000, seed = 123)
open_tiff("fig_DHARMa_final", width = 9, height = 6)
plot(sim_final, main = "Final model")
dev.off()
open_tiff("fig_DHARMa_final_predictors", width = 9, height = 7)
par(mfrow = c(2, 2))
plotResiduals(sim_final, Deer_AD$SD,      xlab = "SD")
plotResiduals(sim_final, Deer_AD$AvgWind, xlab = "AvgWind")
plotResiduals(sim_final, Deer_AD$log_light, xlab = "log_light")
plotResiduals(sim_final, Deer_AD$season,  xlab = "season")
par(mfrow = c(1, 1))
dev.off()
print(testDispersion(sim_final, plot = FALSE))
print(testOutliers(sim_final, plot = FALSE))

# Effect sizes: exp(estimate) = multiplicative effect on the median AD.
# The log(SD) row is a power-law exponent (AD is proportional to SD^b), not a ratio.
eff_tab <- tidy(m_final, "fixed", conf.int = TRUE) %>%
  filter(term != "(Intercept)") %>%
  mutate(
    ratio      = ifelse(term == "log(SD)", NA, exp(estimate)),
    ratio_low  = ifelse(term == "log(SD)", NA, exp(conf.low)),
    ratio_high = ifelse(term == "log(SD)", NA, exp(conf.high)),
    pct_change = (ratio - 1) * 100
  ) %>%
  select(term, estimate, conf.low, conf.high, ratio, ratio_low, ratio_high,
         pct_change, p.value)
cat("\n=== Table 3. Fixed effects of the final model (main data, n =", nobs(m_final), ") ===\n")
print(eff_tab, n = Inf, width = Inf)
write.csv(eff_tab, file.path(out_dir, "table3_final_model_effects.csv"), row.names = FALSE)

# ---------------------------------------------------------------------
# 6. Sensitivity analyses
#    (a) with flock, (b) all data (no exclusion),
#    (c) Gaussian error structure with log(SD)
# ---------------------------------------------------------------------
sens <- list(
  Final                 = m_final,
  With_flock            = fit("log_AD", "log(SD)", Deer_AD, flock = TRUE,  REML = TRUE),
  All_data              = fit("log_AD", "log(SD)", Deer_AD_all, flock = FALSE, REML = TRUE),
  Gaussian_logSD        = fit("AD",     "log(SD)", Deer_AD, flock = FALSE, REML = TRUE),
  Original_Gaussian = fit("AD", "SD", Deer_AD, flock = TRUE, REML = TRUE),
)
sens_n <- data.frame(
  model   = names(sens),
  n       = sapply(sens, nobs),
  dataset = ifelse(names(sens) == "All_data", "Sensitivity (all data)", "Main data (FID <= 150)"),
  row.names = NULL
)
cat("\nSample sizes of the main and sensitivity models:\n"); print(sens_n)
write.csv(sens_n, file.path(out_dir, "table4_sample_sizes.csv"), row.names = FALSE)

sens_long <- bind_rows(lapply(names(sens), function(nm)
  tidy(sens[[nm]], "fixed") %>% mutate(model = nm))) %>%
  filter(term != "(Intercept)") %>%
  mutate(term = ifelse(term %in% c("SD", "log(SD)"), "SD_term", term))

sens_tab <- sens_long %>%
  select(model, term, estimate, p.value) %>%
  pivot_wider(names_from = model, values_from = c(estimate, p.value))
cat("\n=== Table 4. Robustness of fixed effects (sign and p-value across models) ===\n")
cat("(Gaussian estimates are in metres, others on the log scale: compare sign and p only)\n")
print(sens_tab, n = Inf, width = Inf)
write.csv(sens_tab, file.path(out_dir, "table4_sensitivity_coefficients.csv"), row.names = FALSE)

# Agreement with the final model: same sign and same significance (p < 0.05),
# counted over the terms that are present in the final model
final_ref <- sens_long %>%
  filter(model == "Final") %>%
  transmute(term, sign_final = sign(estimate), sig_final = (p.value < 0.05))
agree_tab <- sens_long %>%
  filter(model != "Final") %>%
  inner_join(final_ref, by = "term") %>%
  mutate(same_sign = sign(estimate) == sign_final,
         same_sig  = (p.value < 0.05) == sig_final) %>%
  group_by(model) %>%
  summarise(n_terms = n(), same_sign = sum(same_sign), same_significance = sum(same_sig))
cat("\n=== Table 5. Agreement with the final model (number of terms) ===\n")
print(agree_tab)
write.csv(agree_tab, file.path(out_dir, "table5_agreement.csv"), row.names = FALSE)

# DHARMa diagnostics for the all-data model (sensitivity analysis)
cat("\n=== DHARMa diagnostics of the all-data model ===\n")
print(diag_row(sens$All_data, "All_data"), digits = 3)

cat("\nDone. Tables and figures were saved in:", normalizePath(out_dir), "\n")

# Calculate the confidence intervals
conf_intervals_Deer_AD <- confint(m_final, method = "Wald")
print(conf_intervals_Deer_AD)

conf_intervals_Deer_AD <- conf_intervals_Deer_AD[!rownames(conf_intervals_Deer_AD) %in% c(".sig01", ".sig02",  ".sigma"), ]
estimates_AD <- summary(m_final)$coefficients

# Convert to a data frame
results_AD <- data.frame(
  term = rownames(estimates_AD),
  estimate = estimates_AD[, "Estimate"],
  lwr = conf_intervals_Deer_AD[, 1],
  upr = conf_intervals_Deer_AD[, 2]
)
# Remove rows containing NA values
results_AD <- na.omit(results_AD)
print(results_AD)

# Estimate AD values
library(emmeans)

emmeans_AD <- emmeans(
  m_final,
  ~ dog_visual * blinddog_visual * human_acoustic * dog_acoustic * noise_acoustic,
  tran = "log")

plot(emmeans_AD)
emm_df_AD <- as.data.frame(emmeans_AD, type = "response")


sub_AD <- subset(
  emm_df_AD,
  (dog_visual == "0" & blinddog_visual == "0" & human_acoustic == "0" &
     dog_acoustic == "0" & noise_acoustic == "0") |
    # 2) dog_visual1: dog_visual="1"
    (dog_visual == "1" & blinddog_visual == "0" & human_acoustic == "0" &
       dog_acoustic == "0" & noise_acoustic == "0") |
    # 3) blinddog_visual1
    (dog_visual == "0" & blinddog_visual == "1" & human_acoustic == "0" &
       dog_acoustic == "0" & noise_acoustic == "0") |
    # 4) human_acoustic1
    (dog_visual == "0" & blinddog_visual == "0" & human_acoustic == "1" &
       dog_acoustic == "0" & noise_acoustic == "0") |
    # 5) dog_acoustic1
    (dog_visual == "0" & blinddog_visual == "0" & human_acoustic == "0" &
       dog_acoustic == "1" & noise_acoustic == "0") |
    # 6) noise_acoustic1
    (dog_visual == "0" & blinddog_visual == "0" & human_acoustic == "0" &
       dog_acoustic == "0" & noise_acoustic == "1") |
    # 7) dog_visual1:human_acoustic1
    (dog_visual == "1" & blinddog_visual == "0" & human_acoustic == "1" &
       dog_acoustic == "0" & noise_acoustic == "0") |
    # 8) dog_visual1:dog_acoustic1
    (dog_visual == "1" & blinddog_visual == "0" & human_acoustic == "0" &
       dog_acoustic == "1" & noise_acoustic == "0"))

library(dplyr)

sub_AD <- sub_AD %>%
  mutate(
    scenario = case_when(
      dog_visual == "0" & blinddog_visual == "0" & human_acoustic == "0" &
        dog_acoustic == "0" & noise_acoustic == "0" ~ "Intercept",
      dog_visual == "1" & blinddog_visual == "0" & human_acoustic == "0" &
        dog_acoustic == "0" & noise_acoustic == "0" ~ "dog_visual1",
      blinddog_visual == "1" & dog_visual == "0" & human_acoustic == "0" &
        dog_acoustic == "0" & noise_acoustic == "0" ~ "blinddog_visual1",
      human_acoustic == "1" & dog_visual == "0" & blinddog_visual == "0" &
        dog_acoustic == "0" & noise_acoustic == "0" ~ "human_acoustic1",
      dog_acoustic == "1" & dog_visual == "0" & blinddog_visual == "0" &
        human_acoustic == "0" & noise_acoustic == "0" ~ "dog_acoustic1",
      noise_acoustic == "1" & dog_visual == "0" & blinddog_visual == "0" &
        human_acoustic == "0" & dog_acoustic == "0" ~ "noise_acoustic1",
      dog_visual == "1" & human_acoustic == "1" &
        blinddog_visual == "0" & dog_acoustic == "0" & noise_acoustic == "0" ~
        "dog_visual1:human_acoustic1",
      dog_visual == "1" & dog_acoustic == "1" &
        blinddog_visual == "0" & human_acoustic == "0" & noise_acoustic == "0" ~
        "dog_visual1:dog_acoustic1"    ),
    scenario = factor(
      scenario,
      levels = c("Intercept",
                 "dog_visual1",
                 "blinddog_visual1",
                 "human_acoustic1",
                 "dog_acoustic1",
                 "noise_acoustic1",
                 "dog_visual1:human_acoustic1",
                 "dog_visual1:dog_acoustic1")
    )
  )

print(sub_AD)

sub_AD <- sub_AD %>%
  mutate(
    group = case_when(
      scenario %in% c("blinddog_visual1", "noise_acoustic1") ~ "Control",
      scenario == "human_acoustic1"                   ~ "Human",
      scenario %in% c("dog_visual1",
                      "dog_acoustic1")                ~ "Dog",
      scenario %in% c("dog_visual1:human_acoustic1",
                      "dog_visual1:dog_acoustic1")    ~ "Interaction",
      scenario == "Intercept" ~ "Baseline" 
    ),
    group = factor(group, levels = c("Baseline", "Human", "Dog", "Interaction", "Control")),
    
    
    scenario_lab = case_when(
      scenario == "Intercept"                    ~ "Baseline (Approaching surveyor only)",
      scenario == "dog_visual1"                  ~ "Dog decoy",
      scenario == "blinddog_visual1"             ~ "Covered dog decoy",
      scenario == "human_acoustic1"              ~ "Human voice",
      scenario == "dog_acoustic1"                ~ "Dog barking",
      scenario == "noise_acoustic1"              ~ "White noise",
      scenario == "dog_visual1:human_acoustic1"  ~ "Dog decoy + Human voice",
      scenario == "dog_visual1:dog_acoustic1"    ~ "Dog decoy + Dog barking"
    ),
    scenario_lab = factor(
      scenario_lab,
      levels = c(
        "Baseline (Approaching surveyor only)",
        "Human voice",
        "Dog decoy",
        "Dog barking",
        "Dog decoy + Human voice",
        "Dog decoy + Dog barking",
        "Covered dog decoy",
        "White noise"
      )
    )
  )


library(ggplot2)

ggplot(sub_AD, aes(x = scenario_lab, y = response)) +
  geom_point(size = 4) +
  geom_errorbar(aes(ymin = lower.CL, ymax = upper.CL), width = 0.2, linewidth = 1) +
  xlab(NULL) +
  ylab("Predicted AD (m)") +
  theme_classic() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        plot.margin = margin(t = 5, r = 5, b = 5, l = 50)) 



# FID Subset analysis using human unimodal cue
Deer_unimodal <- subset(Deer, dog_visual == 0 & blinddog_visual == 0 &
                        human_acoustic == 0 & dog_acoustic == 0 & noise_acoustic == 0)
View(Deer_unimodal)

Deer_model_unimodal_FID <- lm(
  FID ~ 
    log_light +
    SD + 
    flock +
    AvgWind + 
    season
  ,data = Deer_unimodal
)


summary(Deer_model_unimodal_FID)
signif(summary(Deer_model_unimodal_FID)$coefficients, 3)


# FID subset analysis using the human multimodal cues
Deer_multimodal <- subset(Deer, dog_visual == 0 & blinddog_visual == 0 &
                          dog_acoustic == 0 & noise_acoustic == 0)
View(Deer_multimodal)

Deer_model_multimodal_FID <- lm(
  FID ~ 
    human_acoustic +
    log_light +
    SD + 
    flock +
    AvgWind + 
    season 
  ,data = Deer_multimodal
)


summary(Deer_model_multimodal_FID)
signif(summary(Deer_model_unimodal_FID)$coefficients, 3)


# FID subset analysis using the dog unimodal cue
Deer_unimodal_dog <- subset(Deer, dog_visual == 1 & blinddog_visual == 0 &
                          human_acoustic == 0 & dog_acoustic == 0 & noise_acoustic == 0)
View(Deer_unimodal_dog)

Deer_model_unimodal_dog_FID <- lm(
  FID ~ 
    log_light +
    SD + 
    flock +
    AvgWind + 
    season 
  ,data = Deer_unimodal_dog
)


summary(Deer_model_unimodal_dog_FID)
signif(summary(Deer_model_unimodal_dog_FID)$coefficients, 3)


# FID subset analysis using the dog multimodal cues
Deer_multimodal_dog <- subset(Deer, dog_visual == 1 & blinddog_visual == 0 &
                          human_acoustic == 0 & noise_acoustic == 0)
View(Deer_multimodal_dog)

Deer_model_multimodal_dog_FID <- lm(
  FID ~ 
    dog_acoustic +
    log_light +
    SD + 
    flock +
    AvgWind + 
    season,
  data = Deer_multimodal_dog
)


summary(Deer_model_multimodal_dog_FID)
signif(summary(Deer_model_multimodal_dog_FID)$coefficients, 3)



# AD subset analysis using the human unimodal cue
Deer_unimodal <- subset(Deer, dog_visual == 0 & blinddog_visual == 0 &
                          human_acoustic == 0 & dog_acoustic == 0 & noise_acoustic == 0)
View(Deer_unimodal)

Deer_model_unimodal_AD <- lm(
  AD ~ 
    log_light +
    SD + 
    flock +
    AvgWind + 
    season 
  ,data = Deer_unimodal
)


summary(Deer_model_unimodal_AD)
signif(summary(Deer_model_unimodal_AD)$coefficients, 3)



# AD subset analysis using the human multimodal cue
Deer_multimodal <- subset(Deer, dog_visual == 0 & blinddog_visual == 0 &
                            dog_acoustic == 0 & noise_acoustic == 0)
View(Deer_multimodal)

Deer_model_multimodal_AD <- lm(
  AD ~ 
    human_acoustic +
    log_light +
    SD + 
    flock +
    AvgWind + 
    season 
  ,data = Deer_multimodal
)


summary(Deer_model_multimodal_AD)
signif(summary(Deer_model_unimodal_AD)$coefficients, 3)



# AD subset analysis using the dog unimodal cue
Deer_unimodal_dog <- subset(Deer, dog_visual == 1 & blinddog_visual == 0 &
                              human_acoustic == 0 & dog_acoustic == 0 & noise_acoustic == 0)
View(Deer_unimodal_dog)

Deer_model_unimodal_dog_AD <- lm(
  AD ~ 
    log_light +
    SD + 
    flock +
    AvgWind + 
    season 
  ,data = Deer_unimodal_dog
)


summary(Deer_model_unimodal_dog_AD)
signif(summary(Deer_model_unimodal_dog_AD)$coefficients, 3)



# AD subset analysis using the dogs multimodal cue
Deer_multimodal_dog <- subset(Deer, dog_visual == 1 & blinddog_visual == 0 &
                                human_acoustic == 0 & noise_acoustic == 0)
View(Deer_multimodal_dog)

Deer_model_multimodal_dog_AD <- lm(
  AD ~ 
    dog_acoustic +
    log_light +
    SD + 
    flock +
    AvgWind + 
    season,
  data = Deer_multimodal_dog
)


summary(Deer_model_multimodal_dog_AD)
signif(summary(Deer_model_multimodal_dog_AD)$coefficients, 3)



# Plot distributions of explanatory variables ####
ggplot(data = Deer, aes(x = cues, fill = day_or_night)) +
  geom_bar(stat = "count") +
  xlab(NULL) +
  ylab("Counts") +
  theme_classic() +
  labs(fill = NULL) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) 


ggplot(data = Deer, aes(x=cues, y=FID)) +
  geom_boxplot(outlier.colour = NA) +
  geom_jitter(width = 0.2) +
  xlab(NULL) +
  ylab("FID (m)") +
  theme_classic() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggplot(data = Deer, aes(x=cues, y=AD)) +
  geom_boxplot(outlier.colour = NA) +
  geom_jitter(width = 0.2) +
  xlab(NULL) +
  ylab("AD (m)") +
  theme_classic() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggplot(data = Deer, aes(x=cues, y=light)) +
  geom_boxplot(outlier.colour = NA) +
  geom_jitter(width = 0.2) +
  xlab(NULL) +
  ylab("Ambient light level (lx)") +
  theme_classic() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))


ggplot(data = Deer, aes(x = cues, y = flock)) +
  geom_boxplot(outlier.colour = NA) +
  geom_jitter(width = 0.2) +
  xlab(NULL) +
  ylab("Group size") +
  theme_classic() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggplot(data = Deer, aes(x = cues, y = noise)) +
  geom_boxplot(outlier.colour = NA) +
  geom_jitter(width = 0.2) +
  xlab(NULL) +
  ylab("Ambient noise level (dBA)") +
  theme_classic() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))


ggplot(data = Deer, aes(x = cues, y = SD)) +
  geom_boxplot(outlier.colour = NA) +
  geom_jitter(width = 0.2) +
  xlab(NULL) +
  ylab("Starting distance (SD) (m)") +
  theme_classic() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggplot(data = Deer, aes(x = cues, fill = season)) +
  geom_bar(stat = "count")+
  xlab(NULL) +
  ylab("Season (rutting vs non-rutting)") +
  theme_classic() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggplot(data = Deer, aes(x = cues, y = AvgWind)) +
  geom_boxplot(outlier.colour = NA) +
  geom_jitter(width = 0.2) +
  xlab(NULL) +
  ylab("Mean wind speed (m/s)") +
  theme_classic() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggplot(data = Deer, aes(x = cues, y = MaxWind)) +
  geom_boxplot(outlier.colour = NA) +
  geom_jitter(width = 0.2) +
  xlab(NULL) +
  ylab("Maximum wind speed (m/s)") +
  theme_classic() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

d <- density(Deer$FID)
op <- par(mar = c(4.5, 4.5, 1.5, 1), las = 1)  
plot(d,
     main = NULL,
     xlab = "FID (m)",
     ylab = "Density",
     lwd  = 2,
     col  = "black")

d2 <- density(Deer$AD)
op <- par(mar = c(4.5, 4.5, 1.5, 1), las = 1)  
plot(d2,
     main = NULL,
     xlab = "AD (m)",
     ylab = "Density",
     lwd  = 2,
     col  = "black")
