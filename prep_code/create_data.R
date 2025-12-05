#___________________________________________________
# Synthetic Data Generator for a Duolingo-style App
# Two years of data with seasonality & growth trends
# Uses dplyr + SQLite for Shiny/SQL integration
#___________________________________________________

set.seed(42)

library(dplyr)
library(lubridate)
library(DBI)
library(RSQLite)
library(lubridate)

library(DBI)
library(duckdb)

library(purrr)

# Parameters
n_users <- 5000 #50000       # larger user base
n_days <- 730          # two years
channels <- c("Organic", "Paid Search", "Social", "Referral")
devices <- c("iOS", "Android")
today <- Sys.Date() # 2025-11-14

#___________________________
# 1- USERS TABLE ----
#___________________________

type_base_prob <- c(power = 0.60, regular = 0.30, casual = 0.10) # type of users
type_lambda_ls <- c(power = 5, regular = 3, casual = 2)        # avg lessons started per active day
type_complete_prob <- c(power = 0.90, regular = 0.75, casual = 0.65) # completion probability 
weekend_boost <- c(power = 1.3, regular = 1.5, casual = 1.2)
country_mult <- c(IN = 1.25, US = 0.90, UK = 0.90) # others default 1.0
min_sessions_for_new_user <- 1  # ensure at least one active day

country_monetization_mult <- c(US = 1.5, ES = 0.9, 
                               BR = 0.6, DE = 1.2, 
                               IN = 0.4, UK = 1.3, 
                               FR = 1.0)

users <- tibble(
  user_id = 1:n_users,
  # country = sample(c("US", "ES", "BR", "DE", "IN", "UK", "FR"), 
  #                  n_users, TRUE, 
  #                  prob = c(0.25,0.1,0.1,0.1,0.25,0.1,0.1)),
  channel = sample(channels, n_users, TRUE, c(0.5,0.25,0.15,0.1)),
  device = sample(devices, n_users, TRUE, c(0.6,0.4))
)

users <- users %>%
  mutate(
    user_type = sample(
      c('power', 'regular', 'casual'),
      size = n(),
      replace = TRUE,
      prob = c(0.15, 0.6, 0.25)
    )
  )


# Per-user noise / sensitivity (keeps heterogeneity) ----------
users <- users %>%
  mutate(
    user_noise = pmax(0.5, rnorm(n(), mean = 1, sd = 0.28)), # per-user variability in activity probability
    sens_for_experiments = pmax(0.2, rnorm(n(), mean = case_when(
      user_type == "power" ~ 1.2,
      user_type == "regular" ~ 1.0,
      user_type == "casual" ~ 0.7
    ), sd = 0.18)),
    user_sensitivity = pmax(0.2, rnorm(n(), mean = 1, sd = 0.25))
  )


if(!all(c("user_id","country","user_type") %in% names(users))) {
  stop("users must contain columns: user_id,  country, user_type")
}

users <- users %>%
  mutate(
    # country = as.character(country),
    user_type = factor(user_type, levels = c("power","regular","casual"))
  )


# helper to get country multiplier
get_country_mult <- function(country, mult_vector) {
  if(is.na(country)) return(1.0)
  if(country %in% names(mult_vector)) return(mult_vector[[country]])
  1.0
}



#___________________________
# 2- MARKETING TABLE (daily data) ----
#___________________________
dates <- seq(today - n_days, today, by = "day")

marketing <- expand.grid(date = dates, channel = channels) %>%
  mutate(
    impressions = round(runif(n(), 10000, 250000)),
    base_ctr = case_when(
      channel == "Paid Search" ~ 0.05,
      channel == "Social"      ~ 0.03,
      channel == "Display"     ~ 0.01,
      channel == "Referral"    ~ 0.04,
      channel == "Organic"     ~ 0.06
    ),
    clicks = round(impressions * rnorm(n(), base_ctr, 0.005)),
    installs = round(clicks * runif(n(), 0.15, 0.35)),
    day_index = as.numeric(date - min(date)),
    
    # --- seasonality and trend ----
    season_factor = 1 + 0.15 * sin(2 * pi * day_index / 7),   # weekly cycles
    trend_factor  = 1 + 0.0008 * day_index,                    # long-term growth
    
    # --- channel-based spend (CPC / CPM / CPA) ----
    base_spend = case_when(
      channel == "Paid Search" ~ clicks * runif(n(), 0.5, 1.5),
      channel == "Social"      ~ (impressions / 1000) * runif(n(), 3, 10),
      channel == "Display"     ~ (impressions / 1000) * runif(n(), 1, 6),
      channel == "Referral"    ~ clicks * runif(n(), 0.1, 0.5),
      channel == "Organic"     ~ 0
    ),
    
    # ---- paid search/referral installs higher quality
    base_ltv_dollars <- case_when(
      channel = 'Paid Search' ~ 35 + runif(n(), 0, 15),
      channel = 'Referral' ~ 30 + runif(n(), 0, 10),
      TRUE ~ 20 + runif(n(), 0, 5)
    ),
    
    # --- apply the temporal effects ----
    impressions = round(impressions * season_factor * trend_factor),
    clicks      = round(clicks      * season_factor * trend_factor),
    installs    = round(installs    * season_factor * trend_factor),
    spend       = base_spend        * season_factor * trend_factor*runif(n(), 0.9, 1.1),
    
    # --- derived KPIs ----
    ltv = installs*base_ltv_dollars,
    ctr = clicks / impressions,
    cpc = if_else(clicks > 0, spend / clicks, NA_real_),
    cpi = if_else(installs > 0, spend / installs, NA_real_)
  )


# For safety: ensure date columns are Date
#users <- users %>% mutate(signup_date = as.Date(signup_date))
marketing <- marketing %>% mutate(date = as.Date(date))

#___________________________
# 3- TESTS METADATA ----
#___________________________

experiments_meta <- tibble::tribble(
  ~experiment_id, ~category,    ~name,                          ~metric,             ~base_lift, ~start_date,   ~duration_days, ~user_share,
  "M1",           "marketing", "New homepage creative",         "CTR",               0.10,       as.Date("2024-06-01"), 30,           0.50,
  "M2",           "marketing", "Shorter onboarding",            "conversion_rate",   0.07,       as.Date("2024-09-01"), 30,           0.50,
  "M3",           "marketing", "Personalized recommendations",  "LTV",               0.12,       as.Date("2024-11-01"), 30,           0.50,
  "M4",           "marketing", "Weekly engagement push",        "retention",         0.08,       as.Date("2025-02-15"), 30,           0.50,
  "M5",           "marketing", "New UI",                        "session_time",      0.05,       as.Date("2024-04-15"), 30,           0.50,
  "A1",           "app",       "Double points promo",           "time_spent_min",    0.15,       as.Date("2024-07-15"), 15,           0.50,
  "A2",           "app",       "Streak reminder",               "retention",         0.10,       as.Date("2024-09-01"), 20,           0.50,
  "A3",           "app",       "Social features",               "lessons_completed", 0.12,       as.Date("2024-10-15"), 25,           0.50,
  "A4",           "app",       "Lesson difficulty tuning",      "retention",         0.07,       as.Date("2025-01-15"), 30,           0.50,
  "A5",           "app",       "Lesson variety",                "xp_earned",         0.09,       as.Date("2025-03-15"), 20,           0.50
) %>%
  mutate(end_date = start_date + duration_days)

#___________________________
# 4 - ASSIGN USERS to TESTS ----
# Assign users to control/variant 
# for each experiment 
#___________________________

#  expanding user x experiments ----
assignments <- tidyr::crossing(
  user_id = users$user_id,
  experiment_id = experiments_meta$experiment_id) %>%
  left_join(experiments_meta %>% select(experiment_id, user_share), by = 'experiment_id') %>%
  rowwise() %>%
  mutate(
    # sample assignment: user_share fraction are aligible/part of experiment (split 50/50)
    # binary assignment: not_in_experiment / contro/ variant
    in_experiment = runif(1) < user_share,
    variant = ifelse(in_experiment, sample(c('control', 'variant'), 1), 'not_assigned')
  ) %>%
  ungroup() %>%
  select(user_id, experiment_id, variant)

# check
assignments %>% group_by(experiment_id, variant) %>% summarise(n = n()) %>% summary(n)



#___________________________
# 5 - MARKETING TESTS ----
#___________________________


# First, disaggregate marketing Installs by Country and apply ltv multiplier
install_country_prop <- c("US" = 0.25, "ES" = 0.1, 
                          "BR" = 0.1, "DE" = 0.1, "IN" = 0.25, 
                          "UK" = 0.1, "FR" = 0.1)

# Function to distribute and multiply ltv
distribute_and_multiply_ltv <- function(marketing_row){
  # Distribute total installs and ltv across countries
  country_installs <- round(marketing_row$installs*install_country_prop)
  
  country_data <- tibble(
    date = marketing_row$date,
    channel = marketing_row$channel,
    country = names(install_country_prop),
    installs_country = country_installs,
    # apply the ltv multiplier
    ltv_country = (marketing_row$ltv/marketing_row$installs)*installs_country*get_country_mult(country, country_monetization_mult)
  )
  return(countr_data)
}

# Apply to all rows of the original marketing table
marketing_country <- marketing %>%
  rowwise() %>%
  filter(installs > 0) %>%
  do(distribute_and_multiply_ltv(.)) %>%
  ungroup() %>%
  select(date, channel, country, installs_country, ltv_country)


# NOTE: future steps that relay on ltv should use marketing_country

# Ensure ltv column exists
if(!"ltv" %in% names(marketing)) marketing$ltv <- NA_real_

marketing_exps <- experiments_meta %>% filter(category == 'marketing')

for (i in seq_len(nrow(marketing_exps))){
  exp_i <- marketing_exps[i,]
  eid <- exp_i$experiment_id
  metric <- tolower(exp_i$metric)
  lift <- exp_i$base_lift
  sdate <- exp_i$start_date
  edate <- exp_i$end_date
  duration <- exp_i$duration_days
  
  affected_idx <- which(marketing$date >= sdate
                        & marketing$date <= edate)
  
  if(length(affected_idx) == 0) next
  
  # Decay in marketing lift effect
  days_into_exp <- as.numeric(marketing$date[affected_idx] - sdate)
  # Lift decay linearly to 80% of max lift by end of test
  decay_factor <- 1 - 0.2*(days_into_exp/duration)
  
  # total multiplier: base effect + noise*decay
  residual_noise <- rnorm(length(affected_idx), mean = 1, sd = 0.15)
  multiplier <- 1+lift*residual_noise*decay_factor
  
  if (metric %in% c('ctr')){
    marketing$clicks[affected_idx] <- round(marketing$clicks[affected_idx] * multiplier)
  } else if (metric %in% c('conversion_rate')){
    marketing$installs[affected_idx] <- round(marketing$installs[affected_idx] * multiplier)
  } else if(metric %in% c("ltv")){
    # if NA, set baseline as (revenue/installs) or arbitrary
    if(all(is.na(marketing$ltv[affected_idx]))){
      # create a sythetic baseline ltv proportional to installs and impressions
      marketing$ltv[affected_idx] <- (marketing$clicks[affected_idx]*0.05)+runif(length(affected_idx), 5, 25)
    }
    marketing$ltv[affected_idx] <- marketing$ltv[affected_idx]*multiplier
    
  }else if(metric %in% c('retention', 'session_time')){
    # proxy: slightly increase installs (makes marketing claims improved retention via better quality installs)
    #proxy: increase installs or reduce cpi
    marketing$installs[affected_idx] <- round(marketing$installs[affected_idx]*multiplier)
  } 
}

# recompute derived KPIs
marketing <- marketing %>%
  mutate(
    ctr = if_else(impressions > 0, clicks / impressions, NA_real_),
    cpc = if_else(clicks > 0, spend / clicks, NA_real_),
    cpi = if_else(installs > 0, spend / installs, NA_real_)
  )






# Sign up data considering:
# more sign ups as the app is more known, until getting stable
# more sign up when running certain experiments
installs_daily <- marketing %>%
  group_by(date) %>%
  summarise(installs = sum(installs), .groups = 'drop')

# K country (max signups per day)
K_country <- c('US' = 8000, 'UK' = 4000, 'IN' = 10000, 
               'ES' = 2000, 'BR' = 3000, 'FR' = 3500,
               'DE' = 4000)

# conversion rate from installs to sign ups
conv_rate_country <- c('US' = 0.70, 'UK' = 0.85, 'IN' = 0.90, 
                       'ES' = 0.90, 'BR' = 0.75, 'FR' = 0.88,
                       'DE' = 0.90)

# growth rate
growth_rate_country <- c('US' = 0.012, 'UK' = 0.015, 'IN' = 0.017, 
                         'ES' = 0.015, 'BR' = 0.013, 'FR' = 0.015,
                         'DE' = 0.016)

# Proportion of users per country
users_country <- c("US" = 0.25, "ES" = 0.1, "BR" = 0.1, 
                   "DE" = 0.1, "IN" = 0.25, "UK" = 0.1, 
                   "FR" = 0.1)


dates <- seq(today - n_days, today-1, by = 'day')

daily <- tibble(date = dates) %>%
  left_join(installs_daily, by = 'date') %>%
  mutate(installs = ifelse(is.na(installs), 0, installs))


# prepare container to store daily signup weights for each country
daily_signups_country <- list()

# seasonality
weekday_factor <- ifelse(wday(daily$date) %in% c(1,7), 1, 0.8)
annual <- 1 + 0.1*sin(2*pi*yday(daily$date)/365)

# A/B tests
campaigns1 <- rep(1, length(daily$date))
campaigns1[daily$date %in% c(seq(experiments_meta[experiments_meta$experiment_id == 'M2',]$start_date,
                                 experiments_meta[experiments_meta$experiment_id == 'M2',]$end_date,
                                 by ='day'))] <- 1.6

campaigns2 <- rep(1, length(daily$date))
campaigns2[daily$date %in% c(seq(experiments_meta[experiments_meta$experiment_id == 'M5',]$start_date,
                                      experiments_meta[experiments_meta$experiment_id == 'M5',]$end_date,
                                      by ='day'))] <- 1.4

t <- as.numeric(daily$date - min(daily$date))
t0 <- 200 # midpoint when the app hits half of it's long-term level (50% of capacity)



for (cc in names(K_country)){
  
  K <- K_country[cc]
  conv <- conv_rate_country[cc]
  r <- growth_rate_country[cc]
  
  # ---- logistic trend for this country
  mu_trend <- K/(1+exp(-r*(t - t0)))
  
  # ---- demand: logistic*seasonablity*campaigns
  mu_demand <- mu_trend*weekday_factor*annual*campaigns1*campaigns2
  
  # ---- supply: installs limit
  mu_supply <- daily$installs*conv
  
  # ---- Final expected signups
  mu_day <- pmin(mu_demand, mu_supply)
  
  # ---- Avoid 0
  mu_day <- pmax(mu_day, 0.1)
  
  # ---- Get the proportions
  p_vec <- mu_day/sum(mu_day)
  # get the signup days according to the proportions
  counts_us <- as.vector(rmultinom(1, size = n_users*users_country[cc], prob = p_vec))
  
  # ---- Actual signups for negative binomial
  # size_nb <- 0.2
  # n_signups <- rnbinom(length(mu_day), mu = mu_day, size = size_nb)
  
  daily_signups_country[[cc]] <- tibble(
    date = daily$date,
    country = cc,
    n_signups = counts_us
  )
}

# Combine all countries
signup_plan <- bind_rows(daily_signups_country)

# Expand to user level - as many rows as user signed up on that date, for that country
users_by_country <- signup_plan %>%
  tidyr::uncount(n_signups) %>%
  mutate(signup_date = date,
         user_id = row_number()) %>%
  select(signup_date, country)

# Attach to existing users table
users <- users %>%
  select(-country) %>%
  bind_cols(users_by_country) 
users$user_id <- 1:nrow(users)
  


# Retention
# Helper: which experiments are retention-type to influence day weights
retention_exps <- experiments_meta %>% filter(metric == 'retention') %>%
  select(experiment_id, base_lift, start_date, end_date, duration_days)

# create an index of user assignments to retention experiments for fast look up
assign_ret <- assignments %>%
  filter(experiment_id %in% retention_exps$experiment_id & variant == 'variant') %>%
  left_join(retention_exps, by = 'experiment_id') %>%
  select(user_id, experiment_id, base_lift, start_date, end_date, duration_dates)

 

# Lessons/Points
# Helper: which experiments influence time spent and lessons completed, or xp earned
lessons_exps <- experiments_meta %>% filter(metric %in% c('time_spent_min', 'lessons_completed', 'xp_earned')) %>%
  select(experiment_id, metric, base_lift, start_date, end_date, duration_days)

# create an index of user assignments to retention experiments for fast look up
assign_les <- assignments %>%
  filter(experiment_id %in% lessons_exps$experiment_id & variant == 'variant') %>%
  left_join(lessons_exps, by = 'experiment_id') %>%
  select(user_id, experiment_id, metric, base_lift, start_date, end_date, duration_days)


# country specific lesson count
country_lesson_mult <- c(US = 0.95, ES = 1.05, BR = 0.85, 
                        DE = 1.1, IN = 0.75, UK = 1.1, 
                        FR = 1.0)


simulate_user_sessions <- function(user_row){
  
  cat(sprintf('%i\n', user_row$user_id))
  
  uid <- user_row$user_id
  signup <- as.Date(user_row$signup_date)
  country <- user_row$country
  utype <- as.character(user_row$user_type)
  user_noise <- user_row$user_noise
  user_sensitivity <- user_row$user_sensitivity
  exp_sensitivity <- user_row$sens_for_experiments
  
  c_lesson_mult <- country_lesson_mult[[country]]
  
  time_mult_utype <- case_when(
    utype == 'power' ~ 0.9, # more efficient
    utype == 'casual' ~ 1.1, # some struggle
    TRUE = 1.0
  )
  
  xp_mult_utype <- case_when(
    utype == 'power' ~ 1.15,
    utype == 'casual' ~ 0.85,
    TRUE ~ 1.0
  )
  
  days <- seq(signup, today, by = 'day')
  n_days <- length(days)
  if(n_days <= 0) return(tibble())
  
  # base probability and weekend multiplier
  base_p <- type_base_prob[[utype]]
  wd <- wday(days)

  weekend_boost_user <- rnorm(1, mean = weekend_boost[[utype]], sd = .12)
  weekday_multiplier <- ifelse(wd %in% c(1, 7), 
                               weekend_boost_user*runif(n_days, 0.85, 1.15), 
                               runif(n_days, 0.9, 1.05))

  # annual seasonality
  #month_weights <- 1+0.05*sin(2*pi*yday(days)/365)
  
  # country multiplier
  c_mult <- get_country_mult(country, country_mult)
  
  # retention experiment multipliers: multiply weights for days >= experiment
  # start (for variant users)
  exp_multiplier <- rep(1, n_days)
  user_ret_assigns <- assign_ret %>% filter(user_id == uid)
  
  if(nrow(user_ret_assigns) > 0){
    for(rj in seq_len(nrow(user_ret_assigns))){
      rowr <- user_ret_assigns[rj,]
      # days affected (effect from start date through end date plus a short tail)
      affected_days_idx <- which(days >= rowr$start_date 
                                 & days <= rowr$end_date + 14)
      
      if(length(affected_days_idx) > 0){
        # multiplier: 1 + base_lift * user_sensitivity (fixed per user)
        lift_value <- rowr$base_lift*user_sensitivity*exp_sensitivity
        # slight decay within experiment period
        days_into_exp <- as.numeric(days[affected_days_idx] - rowr$start_date)
        
        # Decay: linear decay to 90% of max effect by the end date
        max_lift_period <- rowr$duration_days
        decay_factor <- 1 - 0.5*pmin(days_into_exp/max_lift_period, 1)
        
        exp_multiplier[affected_days_idx] <- exp_multiplier[affected_days_idx]*(1+lift_value*decay_factor)
      }
    }
  }
  
  # per day probability (no long-term decay)
  day_index <- seq_len(n_days)-1
  

  # decay: strong first week, decays later
  
  decay_initial <- case_when(
    utype == 'power' ~ 0.15, # slower initial drop for power
    utype == 'regular' ~ 0.25,
    TRUE ~ 0.35
  )
  
  decay_long_term <- case_when(
    utype == 'power' ~ 0.005,
    utype == 'casual' ~ 0.015,
    TRUE ~ 0.035
  )
  
  floor_activity <- case_when(
    utype == 'power' ~ rbeta(1, 2, 10), # higher floor, ~10-25%
    utype == 'casual' ~ rbeta(1, 1, 15), # ~5-15%
    TRUE ~ rbeta(1, 0.5, 20) # low floor ~1-5 %
  )
  
  phase1 <- exp(-decay_initial*pmin(day_index, 7))

  phase2 <- exp(-decay_long_term*pmax(day_index - 7, 0))
  
  # long tail
  floor_activity <- rbeta(1, 1, 20) # around 0-10%
  
  retention_curve <- pmax(floor_activity, phase1*phase2)
  
  # per day probability
  p_day <- base_p*weekday_multiplier*exp_multiplier*c_mult*user_noise*retention_curve
  
  # daily shock
  daily_shock <- rnorm(n_days, mean = 1, sd = 0.08)
  # month noise
  month_factor <- 1 + 0.05*sin(2*pi*yday(days)/365)+rnorm(n_days, 0, 0.03)

  p_day <- p_day*daily_shock*month_factor
  
  p_day <- pmin(0.999, p_day)
    
  # daily decay
  # decay_rate <- runif(1, 0.001, 0.006)
  #age_decay <- exp(-decay_rate*day_index)
  # to no make the decay so lineal
  #noise_decay <- rnorm(n_days, mean = 1, sd = 0.1)
  #p_day <- p_day*age_decay*noise_decay
  
  # dd <- data.table(a = seq_len(n_days), b = p_day)
  # ggplot(data = dd, aes(x = a, y = b))+geom_point()
  
  # introduce zero-inflation and burstiness so not all users are regularly active
  # active_propensity <- rbeta(1, 1.5, 3) # many low, some high
  # p_day <- pmin(0.99, p_day*active_propensity)
  
 
  
  p_day[1] <- pmax(p_day[1], 0.6)  # many users are active the signup day
  
  # Bernoulli trials: was user active that day?
  is_active <- rbinom(n_days, size = 1, prob = p_day)
  
  # enforce at least one active day (signup or nearest)
  if(sum(is_active, na.rm = TRUE) < min_sessions_for_new_user) {
    is_active[1] <- 1
  }
  
  

  active_days <- days[is_active == 1]
  if(length(active_days) == 0) return(tibble())
  
  n_active <- length(active_days)
  
  
  # Lessons and time spent 
  
  ls_xp_mult <- rep(1, n_active)
  ls_comp_mult <- rep(1, n_active)
  time_mult <- rep(1, n_active)
  

  # investment experiment multipliers: multiply weights for days >= experiment
  # start (for variant users)

  user_less_assigns <- assign_les %>% filter(user_id == uid)
  
  if(nrow(user_less_assigns) > 0){
    for(ri in seq_len(nrow(user_less_assigns))){
      rowe <- user_less_assigns[ri,]
      # days affected (effect from start date through end date plus a short tail)
      affected_days_idx <- which(active_days >= rowe$start_date 
                                 & active_days <= rowe$end_date + 5)
      # HERE MAKE SURE ALL THE NAMES ARE CORRECT FOR LESSONS EXP NO RETENTION
      if(length(affected_days_idx) > 0){
        # multiplier: 1 + base_lift * user_sensitivity (fixed per user)
        lift_value <- rowe$base_lift*user_sensitivity
        days_into_exp <- as.numeric(active_days[affected_days_idx]-rowe$start_date)
        
        # Decay the A/B test lift to 50% by end of test
        max_lift_period <- rowe$duration_days
        decay_factor <- 1 - 0.5*pmin(days_into_exp/max_lift_period, 1)
        effect <- 1+lift_value*decay_factor
        
        if(rowe$metric == 'lessons_completed'){
          ls_comp_mult[affected_days_idx] <- ls_comp_mult[affected_days_idx]*effect
        }
        
        if (rowe$metric == 'time_spent_min'){
          time_mult[affected_days_idx] <- time_mult[affected_days_idx]*effect
        }
        
        if(rowe$metric == 'xp_earned'){
          ls_xp_mult[affected_days_idx] <- ls_xp_mult[affected_days_idx]*effect
        }
        
      }
    }
  }
  
  
  # per active day behaviour, country-specific
  c_lesson_mult <- get_country_mult(country, country_lesson_mult)
  lambda <- type_lambda_ls[[utype]]*runif(n_active, 0.7, 1.3)*c_lesson_mult # some per day variability
  #lessons_started <- rpois(n_active, lambda = pmax(0.5, lambda))
  
  disp <- case_when(
    utype == "power"   ~ 3,
    utype == "regular" ~ 1.8,
    TRUE                   ~ 1
  )
  
  lessons_started <- rnbinom(n_active, mu = lambda, size = disp) 
  # smaller size => more variance
  

  # apply the tests effects
  lessons_started <- round(lessons_started*ls_comp_mult*weekday_multiplier[is_active == 1]*user_noise)
  
  
  # completion probability
  # use base probability, adding noise
  comp_prob_base <- type_complete_prob[[utype]]
  lessons_completed <- rbinom(n_active, size = lessons_started, prob = comp_prob_base)
  lessons_completed <- pmin(lessons_started, lessons_completed*ls_comp_mult)
  # lambda_ls_c <- type_complete_prob[[utype]]*runif(n_active, 
  #                                                  min(0.7, quantile(lessons_started, 0.75, na.rm = TRUE), na.rm = TRUE), 
  #                                                  quantile(lessons_started, 0.75, na.rm = TRUE))
  # lessons_completed <-  rpois(n_active, lambda_ls_c)
  # lessons_completed <- pmin(lessons_started, lessons_completed*ls_comp_mult)
  

  # time spent
  time_spent_min <- (lessons_started*runif(n_active, 2.5, 6.5)+lessons_completed*runif(n_active, 1.5, 4.0))
  # with test effect# with test effectn_days
  time_spent_min <- time_spent_min*time_mult*time_mult_utype
  
  # xp earned
  xp_earned <- round(lessons_completed*runif(n_active, 8, 28)*xp_mult_utype)
  xp_earned <- round(xp_earned*ls_xp_mult)
  
  tibble(
    user_id = uid,
    country = country,
    user_type = utype,
    date = active_days,
    lessons_started = lessons_started,
    lessons_completed = lessons_completed,
    time_spent_min = time_spent_min,
    xp_earned = xp_earned
      )
  
  }

# Run simulation for all users
session_list <- pmap(
  list(
       user_id = users$user_id,
       signup_date = users$signup_date,
       country = users$country,
       user_type = users$user_type,
       user_noise = users$user_noise,
       user_sensitivity = users$user_sensitivity,
       sens_for_experiments = users$sens_for_experiments
       ),
  function(user_id, signup_date, country, user_type, user_noise, user_sensitivity, sens_for_experiments) {
    # pack into a single-row list to reuse function
    user_row <- list(user_id = user_id, signup_date = signup_date, country = country,
                     user_type = user_type, user_noise = user_noise, 
                     user_sensitivity = user_sensitivity, sens_for_experiments = sens_for_experiments)
    simulate_user_sessions(user_row)
  }
)

sessions_new <- bind_rows(session_list) %>%
  arrange(user_id, date) %>%
  mutate(
    date = as.Date(date),
    lessons_started = as.integer(lessons_started),
    lessons_completed = as.integer(lessons_completed),
    xp_earned = as.integer(xp_earned),
    time_spent_min = as.numeric(time_spent_min)
  )








# -----------------------------
# SAVE TO SQLITE DATABASE
# -----------------------------
setwd('C:\\Users\\bimoreno\\Documents\\Other\\Shiny Projects\\duolingo_like\\data')

sessions_new$date <- as.Date(sessions_new$date)
users$signup_date <- as.Date(users$signup_date)
marketing$date <- as.Date(marketing$date)

con <- dbConnect(duckdb(), "app_data_DUO_duck.db")
dbWriteTable(con, "users", users, overwrite = TRUE)
dbWriteTable(con, "sessions", sessions_new, overwrite = TRUE)
dbWriteTable(con, "marketing", marketing, overwrite = TRUE)

dbWriteTable(con, "experiments", experiments_meta, overwrite = TRUE)
dbWriteTable(con, "assignments", assignments, overwrite = TRUE)
#dbWriteTable(con, "ltv_metrics", ltv_table, overwrite = TRUE)
#dbDisconnect(con)

dbDisconnect(con, shutdown = TRUE)

cat("✅ Synthetic data (2 years) saved as 'app_data_v2.db'\n")
cat("Tables: users, marketing, sessions, experiments, ltv_metrics\n")


# check

# Number of sessions per user
sessions_new_t <- sessions_newDT[,
                               .(total_lessons = sum(lessons_started)),
                               by = .(user_id)]

ggplot(data = sessions_new_t, aes(x = total_lessons))+
  geom_histogram()
  

table(sessions_newDT[,.SD[1], by = .(user_id)]$lessons_started)
