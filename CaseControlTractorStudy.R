# ==============================================================================
# TRACTOR ROLLOVER CASE-CONTROL ANALYSIS
# ==============================================================================


library(dplyr)
library(tidyr)
library(lubridate)
library(survival)

tractor_sample <- read.csv("Desktop/College/Bhalla Lab/tractor_sample_data.csv")


# ==============================================================================
# DATA PREP
# ==============================================================================

# copy crash date/time from case to control
tractor_sample <- tractor_sample %>%
  mutate(
    pair     = paste(State, Crash_ID, sep = "_"),
    land_div = paste(Landuse, Division, sep = "_")
  ) %>%
  group_by(pair) %>%
  mutate(across(
    c(Date_Of_Crash, Time_Of_Crash),
    ~ ifelse(is.na(.x) | trimws(.x) == "",
             first(.x[!is.na(.x) & trimws(.x) != ""]),
             .x)
  )) %>%
  ungroup()


# sunrise/sunset times - New Delhi, used as a proxy for all crashes
sun_times <- tibble(
  Month   = 1:12,
  Sunrise = c("07:13 am", "06:58 am", "06:29 am", "05:54 am", "05:29 am", "05:21 am",
              "05:31 am", "05:49 am", "06:04 am", "06:20 am", "06:42 am", "07:04 am"),
  Sunset  = c("05:47 pm", "06:12 pm", "06:30 pm", "06:47 pm", "07:05 pm", "07:21 pm",
              "07:22 pm", "07:02 pm", "06:27 pm", "05:53 pm", "05:28 pm", "05:27 pm")
) %>%
  mutate(
    Sunrise = format(strptime(Sunrise, "%I:%M %p"), "%H:%M:%S"),
    Sunset  = format(strptime(Sunset,  "%I:%M %p"), "%H:%M:%S")
  )

# Classify each crash as daytime (1) or nighttime (0)
tractor_sample <- tractor_sample %>%
  mutate(Month = month(parse_date_time(Date_Of_Crash, orders = c("dmy", "ymd")))) %>%
  left_join(sun_times, by = "Month") %>%
  mutate(Daytime = ifelse(Time_Of_Crash >= Sunrise & Time_Of_Crash <= Sunset, 1, 0))

daytime_included <- filter(tractor_sample, Daytime == 1)

# Check daytime coding, and every pair should be exactly 1 case + 1 control
table(tractor_sample$Daytime, useNA = "ifany")

tractor_sample %>%
  group_by(pair) %>%
  summarise(n_case = sum(Case), n_ctrl = sum(Case == 0), .groups = "drop") %>%
  count(n_case, n_ctrl)

# Analysis subsets
subsets <- list(
  "All crashes" = tractor_sample,
  "Divided road" = filter(tractor_sample, Division == "Yes"),
  "Undivided road" = filter(tractor_sample, Division == "No"),
  "Urban" = filter(tractor_sample, Landuse == "Urban"),
  "Rural" = filter(tractor_sample, Landuse == "Rural"),
  "Daytime: all" = daytime_included,
  "Daytime: divided" = filter(daytime_included, Division == "Yes"),
  "Daytime: undivided" = filter(daytime_included, Division == "No"),
  "Daytime: urban" = filter(daytime_included, Landuse == "Urban"),
  "Daytime: rural" = filter(daytime_included, Landuse == "Rural")
)


# ==============================================================================
# DESCRIPTIVE TABLES
# ==============================================================================

# Vehicle type distribution, cases vs. controls
vehicle_table <- function(dat) {
  dat %>%
    count(Vehicle_Type, Group) %>%
    pivot_wider(names_from = Group, values_from = n, values_fill = 0) %>%
    mutate(
      Case_pct = round(100 * Case / sum(Case), 1),
      Control_pct = round(100 * Control / sum(Control), 1)
    )
}

vehicle_table(tractor_sample)
vehicle_table(daytime_included)

# Tractor vs. non-tractor counts within a classification variable
exposure_counts <- function(dat, var) {
  dat %>%
    group_by(.data[[var]]) %>%
    summarise(
      Case_Tractor        = sum(Tractor == 1 & Case == 1),
      Case_Nontractor     = sum(Tractor == 0 & Case == 1),
      Control_Tractor     = sum(Tractor == 1 & Case == 0),
      Control_Nontractor  = sum(Tractor == 0 & Case == 0),
      .groups = "drop"
    )
}

exposure_counts(tractor_sample,   "Division")
exposure_counts(tractor_sample,   "Landuse")
exposure_counts(tractor_sample,   "land_div")
exposure_counts(daytime_included, "Division")
exposure_counts(daytime_included, "Landuse")


# ==============================================================================
# CONDITIONAL LOGISTIC REGRESSION
# ==============================================================================

run_clogit <- function(dat, label) {
  fit <- summary(clogit(Case ~ Tractor + strata(pair), data = dat))
  data.frame(
    Subset = label,
    OR     = fit$conf.int["Tractor", "exp(coef)"],
    lower  = fit$conf.int["Tractor", "lower .95"],
    upper  = fit$conf.int["Tractor", "upper .95"],
    p      = fit$coefficients["Tractor", "Pr(>|z|)"]
  )
}

clogit_table <- bind_rows(Map(run_clogit, subsets, names(subsets)))
clogit_table %>% mutate(across(where(is.numeric), ~ round(.x, 3)))

model_glm <- glm(Case ~ Tractor + State, data = tractor_sample, family = binomial)
exp(cbind(OR = coef(model_glm), confint.default(model_glm)))["Tractor", ]


# ==============================================================================
# FIRTH-PENALIZED CONDITIONAL LOGISTIC REGRESSION
# ==============================================================================

firth_clr <- function(dat, label) {
  pairs_df <- dat %>%
    group_by(pair) %>%
    filter(n() == 2, sum(Case) == 1) %>%
    summarise(
      case_exposed = Tractor[Case == 1],
      ctrl_exposed = Tractor[Case == 0],
      .groups = "drop"
    )
  
  case_only <- sum(pairs_df$case_exposed == 1 & pairs_df$ctrl_exposed == 0)
  ctrl_only <- sum(pairs_df$case_exposed == 0 & pairs_df$ctrl_exposed == 1)
  
  log_or <- log((case_only + 0.5) / (ctrl_only + 0.5))
  prob   <- (case_only + 0.5) / (case_only + ctrl_only + 1)
  se     <- sqrt(1 / ((case_only + ctrl_only) * prob * (1 - prob)))
  
  data.frame(
    Subset       = label,
    Pairs        = nrow(pairs_df),
    Case_only    = case_only,
    Control_only = ctrl_only,
    OR_clogit    = ifelse(ctrl_only > 0, case_only / ctrl_only, Inf),
    OR_firth     = exp(log_or),
    lower        = exp(log_or - 1.96 * se),
    upper        = exp(log_or + 1.96 * se),
    p            = 2 * pnorm(-abs(log_or / se))
  )
}

firth_table <- bind_rows(Map(firth_clr, subsets, names(subsets)))
firth_table %>% mutate(across(where(is.numeric), ~ round(.x, 3)))
