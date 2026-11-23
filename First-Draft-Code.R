# Libraries used
#install.packages("tidyverse")
library(tidyverse)
library(dplyr)
library(zoo)
library(vars)
library(forecast)
library(MASS)
library(mvtnorm)
library(tsDyn)
# Also used via :: (must be installed): fitHeavyTail, knitr, kableExtra


# Load Data
#Loading the Toronto station observations (abbreviated as stn_d)
tor_dat1=read.csv("Station Observations/climate-daily_1.csv")
tor_dat2=read.csv("Station Observations/climate-daily_2.csv")
tor_dat3=read.csv("Station Observations/climate-daily_3.csv")
tor_dat = rbind(tor_dat1, tor_dat2, tor_dat3)
glimpse(tor_dat)
ahccd_data_tor = read.csv("AHCCD Daily Data/ahccd.csv")
glimpse(ahccd_data_tor)

tor_dat_ref1=read.csv("Station Observations/climate-daily_quant_ref.csv")
tor_dat_ref2=read.csv("Station Observations/climate-daily_quant_ref_2.csv")
tor_dat_ref = rbind(tor_dat_ref1, tor_dat_ref2)

#Loading the Regina station observations
reg_dat1=read.csv("Station Observations/regina_climate-daily_1.csv")
reg_dat2=read.csv("Station Observations/regina_climate-daily_2.csv")
reg_dat3=read.csv("Station Observations/regina_climate-daily_3.csv")
reg_dat = rbind(reg_dat1, reg_dat2, reg_dat3)
glimpse(reg_dat)
head(reg_dat)

#Loading the Vancouver station observations
van_dat1=read.csv("Station Observations/vancouver_climate-daily_1.csv")
van_dat2=read.csv("Station Observations/vancouver_climate-daily_2.csv")
van_dat3=read.csv("Station Observations/vancouver_climate-daily_3.csv")
van_dat = rbind(van_dat1, van_dat2, van_dat3)
glimpse(van_dat)


# Data Cleaning
tor_dat <- tor_dat %>%
  mutate(
    DATE = as.Date(
      paste(LOCAL_YEAR, LOCAL_MONTH, LOCAL_DAY, sep = "-")
    )
  ) %>%
  dplyr::select(
    DATE,
    MIN_TEMPERATURE,
    MAX_TEMPERATURE,
    TOTAL_RAIN,
    TOTAL_SNOW
  )
head(tor_dat)

reg_dat <- reg_dat %>%
  mutate(
    DATE = as.Date(
      paste(LOCAL_YEAR, LOCAL_MONTH, LOCAL_DAY, sep = "-")
    )
  ) %>%
  dplyr::select(
    DATE,
    MIN_TEMPERATURE,
    MAX_TEMPERATURE,
    TOTAL_RAIN,
    TOTAL_SNOW
  )
head(reg_dat)

van_dat <- van_dat %>%
  mutate(
    DATE = as.Date(
      paste(LOCAL_YEAR, LOCAL_MONTH, LOCAL_DAY, sep = "-")
    )
  ) %>%
  dplyr::select(
    DATE,
    MIN_TEMPERATURE,
    MAX_TEMPERATURE,
    TOTAL_RAIN,
    TOTAL_SNOW
  )
head(van_dat)


# Check Missing Dates, Duplicates and NAs
#Toronto data
all_dates <- data.frame(
  DATE = seq(
    from = min(tor_dat$DATE),
    to = max(tor_dat$DATE),
    by = "day"
  )
)

missing_dates <- all_dates %>%
  anti_join(tor_dat, by = "DATE")

# Check for missing dates, if any 
missing_dates

# Check for duplicated dates, if any
sum(duplicated(tor_dat$DATE))

# Check for missing values in each column
colSums(is.na(tor_dat))

# Regina data
reg_all_dates <- data.frame(
  DATE = seq(
    from = min(reg_dat$DATE),
    to = max(reg_dat$DATE),
    by = "day"
  )
)

reg_missing_dates <- reg_all_dates %>%
  anti_join(reg_dat, by = "DATE")

# Check for missing dates, if any 
reg_missing_dates

# Check for duplicated dates, if any
sum(duplicated(reg_dat$DATE))

# Check for missing values in each column
colSums(is.na(reg_dat))


# Vancouver data
van_all_dates <- data.frame(
  DATE = seq(
    from = min(van_dat$DATE),
    to = max(van_dat$DATE),
    by = "day"
  )
)

van_missing_dates <- van_all_dates %>%
  anti_join(van_dat, by = "DATE")

# Check for missing dates, if any 
van_missing_dates

# Check for duplicated dates, if any
sum(duplicated(van_dat$DATE))

# Check for missing values in each column
colSums(is.na(van_dat))


# Fill Missing Values
#Toronto Data
# Check the rows with missing values
tor_dat %>%
  filter(if_any(-DATE, is.na)) %>%
  dplyr::select(DATE, MIN_TEMPERATURE, MAX_TEMPERATURE,
                TOTAL_RAIN, TOTAL_SNOW)

# Fill in missing values with linear interpolation 
tor_dat_interp <- tor_dat %>%
  mutate(
    across(
      c(MIN_TEMPERATURE,
        MAX_TEMPERATURE,
        TOTAL_RAIN,
        TOTAL_SNOW),
      ~ na.approx(.x, maxgap = 7, na.rm = FALSE)
    )
  )

colSums(is.na(tor_dat_interp))

# Regina data
# Check the rows with missing values
reg_dat %>%
  filter(if_any(-DATE, is.na)) %>%
  dplyr::select(DATE, MIN_TEMPERATURE, MAX_TEMPERATURE,
                TOTAL_RAIN, TOTAL_SNOW)

# Fill in missing values with linear interpolation 
reg_dat_interp <- reg_dat %>%
  mutate(
    across(
      c(MIN_TEMPERATURE,
        MAX_TEMPERATURE,
        TOTAL_RAIN,
        TOTAL_SNOW),
      ~ na.approx(.x, maxgap = 14, na.rm = FALSE)
    )
  )

colSums(is.na(reg_dat_interp))


# Vancouver data
# Check the rows with missing values
van_dat %>%
  filter(if_any(-DATE, is.na)) %>%
  dplyr::select(DATE, MIN_TEMPERATURE, MAX_TEMPERATURE,
                TOTAL_RAIN, TOTAL_SNOW)

# Fill in missing values with linear interpolation 
van_dat_interp <- van_dat %>%
  mutate(
    across(
      c(MIN_TEMPERATURE,
        MAX_TEMPERATURE,
        TOTAL_RAIN,
        TOTAL_SNOW),
      ~ na.approx(.x, maxgap = 7, na.rm = FALSE)
    )
  )

colSums(is.na(van_dat_interp))


# Heatwave Identification
#Toronto Data
# Identify days that satisfy the heatwave temperature thresholds
heatwave_data_stn <- tor_dat_interp |>
  filter(
    MIN_TEMPERATURE >= 20,
    MAX_TEMPERATURE >= 31
  )

# Convert dates to numeric values so consecutive dates differ by 1
dates_num_stn <- as.numeric(heatwave_data_stn$DATE)

# Add a non-consecutive date at the end so the final run is checked
dates_num_stn <- append(
  dates_num_stn,
  dates_num_stn[length(dates_num_stn)] + 2
)

# Find heatwaves: at least 3 consecutive qualifying days
heatwaves_stn <- c()
j <- 0

for(i in 1:(length(dates_num_stn) - 1)) {
  
  if(dates_num_stn[i] + 1 == dates_num_stn[i + 1]) {
    
    j <- j + 1
    
  } else {
    
    # j >= 2 means at least 3 consecutive days
    if(j >= 2) {
      heatwaves_stn <- append(
        heatwaves_stn,
        dates_num_stn[i]
      )
    }
    
    j <- 0
  }
}

# Convert detected heatwave dates back to Date
heatwave_dates_stn <- as.Date(
  heatwaves_stn,
  origin = "1970-01-01"
)

heatwave_yearly <- data.frame(
  year = as.integer(format(heatwave_dates_stn, "%Y"))
) |>
  count(
    year,
    name = "heatwave_count"
  ) |>
  complete(
    year = 1970:2025,
    fill = list(heatwave_count = 0)
  )

heatwave_ts_yearly <- ts(
  heatwave_yearly$heatwave_count,
  start = min(heatwave_yearly$year),
  frequency = 1
)

heatwave_monthly <- data.frame(
  DATE = heatwave_dates_stn
) |>
  mutate(
    year = as.integer(format(DATE, "%Y")),
    month = as.integer(format(DATE, "%m"))
  ) |>
  count(
    year,
    month,
    name = "heatwave_count"
  ) |>
  complete(
    year = 1970:2025,
    month = 1:12,
    fill = list(heatwave_count = 0)
  ) |>
  arrange(year, month)


heatwave_ts_monthly <- ts(
  heatwave_monthly$heatwave_count,
  start = c(1970, 1),
  frequency = 12
)

# Regina data
# Identify days that satisfy the heatwave temperature thresholds
reg_heatwave_data_stn <- reg_dat_interp |>
  filter(
    MIN_TEMPERATURE >= 16,
    MAX_TEMPERATURE >= 32
  )

# Convert dates to numeric values so consecutive dates differ by 1
reg_dates_num_stn <- as.numeric(reg_heatwave_data_stn$DATE)

# Add a non-consecutive date at the end so the final run is checked
reg_dates_num_stn <- append(
  reg_dates_num_stn,
  reg_dates_num_stn[length(reg_dates_num_stn)] + 2
)

# Find heatwaves: at least 3 consecutive qualifying days
reg_heatwaves_stn <- c()
j <- 0

for(i in 1:(length(reg_dates_num_stn) - 1)) {
  
  if(reg_dates_num_stn[i] + 1 == reg_dates_num_stn[i + 1]) {
    
    j <- j + 1
    
  } else {
    
    # j >= 2 means at least 3 consecutive days
    if(j >= 2) {
      reg_heatwaves_stn <- append(
        reg_heatwaves_stn,
        reg_dates_num_stn[i]
      )
    }
    
    j <- 0
  }
}

# Convert detected heatwave dates back to Date
reg_heatwave_dates_stn <- as.Date(
  reg_heatwaves_stn,
  origin = "1970-01-01"
)

reg_heatwave_yearly <- data.frame(
  year = as.integer(format(reg_heatwave_dates_stn, "%Y"))
) |>
  count(
    year,
    name = "heatwave_count"
  ) |>
  complete(
    year = 1970:2025,
    fill = list(heatwave_count = 0)
  )

reg_heatwave_ts_yearly <- ts(
  reg_heatwave_yearly$heatwave_count,
  start = min(reg_heatwave_yearly$year),
  frequency = 1
)

reg_heatwave_monthly <- data.frame(
  DATE = reg_heatwave_dates_stn
) |>
  mutate(
    year = as.integer(format(DATE, "%Y")),
    month = as.integer(format(DATE, "%m"))
  ) |>
  count(
    year,
    month,
    name = "heatwave_count"
  ) |>
  complete(
    year = 1970:2025,
    month = 1:12,
    fill = list(heatwave_count = 0)
  ) |>
  arrange(year, month)


reg_heatwave_ts_monthly <- ts(
  reg_heatwave_monthly$heatwave_count,
  start = c(1970, 1),
  frequency = 12
)


# Vancouver data
# Identify days that satisfy the heatwave temperature thresholds
van_heatwave_data_stn <- van_dat_interp |>
  filter(
    MIN_TEMPERATURE >= 16,
    MAX_TEMPERATURE >= 29
  )

# Convert dates to numeric values so consecutive dates differ by 1
van_dates_num_stn <- as.numeric(van_heatwave_data_stn$DATE)

# Add a non-consecutive date at the end so the final run is checked
van_dates_num_stn <- append(
  van_dates_num_stn,
  van_dates_num_stn[length(van_dates_num_stn)] + 2
)

# Find heatwaves: at least 3 consecutive qualifying days
van_heatwaves_stn <- c()
j <- 0

for(i in 1:(length(van_dates_num_stn) - 1)) {
  
  if(van_dates_num_stn[i] + 1 == van_dates_num_stn[i + 1]) {
    
    j <- j + 1
    
  } else {
    
    # j >= 2 means at least 3 consecutive days
    if(j >= 2) {
      van_heatwaves_stn <- append(
        van_heatwaves_stn,
        van_dates_num_stn[i]
      )
    }
    
    j <- 0
  }
}

# Convert detected heatwave dates back to Date
van_heatwave_dates_stn <- as.Date(
  van_heatwaves_stn,
  origin = "1970-01-01"
)

van_heatwave_yearly <- data.frame(
  year = as.integer(format(van_heatwave_dates_stn, "%Y"))
) |>
  count(
    year,
    name = "heatwave_count"
  ) |>
  complete(
    year = 1970:2025,
    fill = list(heatwave_count = 0)
  )

van_heatwave_ts_yearly <- ts(
  van_heatwave_yearly$heatwave_count,
  start = min(van_heatwave_yearly$year),
  frequency = 1
)

van_heatwave_monthly <- data.frame(
  DATE = van_heatwave_dates_stn
) |>
  mutate(
    year = as.integer(format(DATE, "%Y")),
    month = as.integer(format(DATE, "%m"))
  ) |>
  count(
    year,
    month,
    name = "heatwave_count"
  ) |>
  complete(
    year = 1970:2025,
    month = 1:12,
    fill = list(heatwave_count = 0)
  ) |>
  arrange(year, month)


van_heatwave_ts_monthly <- ts(
  van_heatwave_monthly$heatwave_count,
  start = c(1970, 1),
  frequency = 12
)


# Summary Statistics
summary_monthly <- data.frame(
  Series = c("Toronto Heatwaves", "Regina Heatwaves", "Vancouver Heatwaves"),
  
  Mean = c(
    mean(heatwave_ts_monthly),
    mean(reg_heatwave_ts_monthly),
    mean(van_heatwave_ts_monthly)
  ),
  
  Median = c(
    median(heatwave_ts_monthly),
    median(reg_heatwave_ts_monthly),
    median(van_heatwave_ts_monthly)
  ),
  
  SD = c(
    sd(heatwave_ts_monthly),
    sd(reg_heatwave_ts_monthly),
    sd(van_heatwave_ts_monthly)
  ),
  
  Min = c(
    min(heatwave_ts_monthly),
    min(reg_heatwave_ts_monthly),
    min(van_heatwave_ts_monthly)
  ),
  
  Max = c(
    max(heatwave_ts_monthly),
    max(reg_heatwave_ts_monthly),
    max(van_heatwave_ts_monthly)
  )
)

summary_monthly

#extra stats for us for reference for meeting tomorrow:
# Summary: heatwave counts for selected years
years_keep <- c(seq(1970, 2010, by = 10), 2020:2024)

counts <- rbind(
  heatwave_yearly$heatwave_count[match(years_keep, heatwave_yearly$year)],
  reg_heatwave_yearly$heatwave_count[match(years_keep, reg_heatwave_yearly$year)],
  van_heatwave_yearly$heatwave_count[match(years_keep, van_heatwave_yearly$year)]
)
colnames(counts) <- years_keep

summary_yearly <- data.frame(
  Series = c("Toronto Heatwaves", "Regina Heatwaves", "Vancouver Heatwaves"),
  counts
)

summary_yearly


# Remove Leap Days and Build Time Series
# Replace leap year's Feb 28 value with the average of 28 and 29, then remove Feb 29 to keep time series regularly spaced.
remove_leap_day <- function(dat) {
  
  dat <- dat[order(dat$DATE), ]
  
  # Find all February 29 observations
  leap_idx <- which(
    format(dat$DATE, "%m-%d") == "02-29"
  )
  
  for (i in leap_idx) {
    
    # Find February 28 of the same year
    prev_idx <- which(dat$DATE == dat$DATE[i] - 1)
    
    # Average February 28 and 29
    dat$MIN_TEMPERATURE[prev_idx] <- mean(c(
      dat$MIN_TEMPERATURE[prev_idx],
      dat$MIN_TEMPERATURE[i]
    ))
    
    dat$MAX_TEMPERATURE[prev_idx] <- mean(c(
      dat$MAX_TEMPERATURE[prev_idx],
      dat$MAX_TEMPERATURE[i]
    ))
  }
  
  # Remove February 29
  dat <- dat[-leap_idx, ]
  
  return(dat)
}

tor_temp <- remove_leap_day(tor_dat_interp)
reg_temp <- remove_leap_day(reg_dat_interp)
van_temp <- remove_leap_day(van_dat_interp)

# Toronto
tor_min_ts <- ts(tor_temp$MIN_TEMPERATURE,
                 start = c(1970, 1), frequency = 365)
tor_max_ts <- ts(tor_temp$MAX_TEMPERATURE,
                 start = c(1970, 1), frequency = 365)

# Regina
reg_min_ts <- ts(reg_temp$MIN_TEMPERATURE,
                 start = c(1970, 1), frequency = 365)
reg_max_ts <- ts(reg_temp$MAX_TEMPERATURE,
                 start = c(1970, 1), frequency = 365)

# Vancouver
van_min_ts <- ts(van_temp$MIN_TEMPERATURE,
                 start = c(1970, 1), frequency = 365)
van_max_ts <- ts(van_temp$MAX_TEMPERATURE,
                 start = c(1970, 1), frequency = 365)


# Exploratory Plots
# TS Plots (fig.width=8, fig.height=4 in the Rmd)
par(mfrow=c(2,3))
plot(tor_max_ts, xlim = c(1970, 1973))
plot(reg_max_ts, xlim = c(1970, 1973))
plot(van_max_ts, xlim = c(1970, 1973))
plot(tor_min_ts, xlim = c(1970, 1973))
plot(reg_min_ts, xlim = c(1970, 1973))
plot(van_min_ts, xlim = c(1970, 1973))
par(mfrow=c(1,1))

#ACF and PACF plots
par(mfrow=c(2,3))
acf(tor_max_ts, lag.max=730)
acf(reg_max_ts, lag.max=730)
acf(van_max_ts, lag.max=730)
acf(tor_min_ts, lag.max=730)
acf(reg_min_ts, lag.max=730)
acf(van_min_ts, lag.max=730)
pacf(tor_max_ts, lag.max=100)
pacf(reg_max_ts, lag.max=100)
pacf(van_max_ts, lag.max=100)
pacf(tor_min_ts, lag.max=100)
pacf(reg_min_ts, lag.max=100)
pacf(van_min_ts, lag.max=100)
par(mfrow=c(1,1))

tor_max_decomp = decompose(tor_max_ts)
reg_max_decomp = decompose(reg_max_ts)
van_max_decomp = decompose(van_max_ts)

tor_min_decomp = decompose(tor_min_ts)
reg_min_decomp = decompose(reg_min_ts)
van_min_decomp = decompose(van_min_ts)

plot(tor_max_decomp)
plot(reg_max_decomp)
plot(van_max_decomp)

plot(tor_min_decomp)
plot(reg_min_decomp)
plot(van_min_decomp)


# Train/Validation Split and VAR Order Selection
# Training: 1970-1999
tor_train_min <- window(tor_min_ts, end = c(1999, 365))
tor_train_max <- window(tor_max_ts, end = c(1999, 365))
reg_train_min <- window(reg_min_ts, end = c(1999, 365))
reg_train_max <- window(reg_max_ts, end = c(1999, 365))
van_train_min <- window(van_min_ts, end = c(1999, 365))
van_train_max <- window(van_max_ts, end = c(1999, 365))

# Validation: 2000-2025
tor_val_min <- window(tor_min_ts, start = c(2000, 1))
tor_val_max <- window(tor_max_ts, start = c(2000, 1))
reg_val_min <- window(reg_min_ts, start = c(2000, 1))
reg_val_max <- window(reg_max_ts, start = c(2000, 1))
van_val_min <- window(van_min_ts, start = c(2000, 1))
van_val_max <- window(van_max_ts, start = c(2000, 1))

# Fourier series seasonality
X = forecast::fourier(tor_train_max, K = 10)
Y = forecast::fourier(reg_train_max, K = 10)
Z = forecast::fourier(van_train_max, K = 10)

tor_temp = cbind(
  min = as.numeric(tor_train_min),
  max = as.numeric(tor_train_max)
)

reg_temp = cbind(
  min = as.numeric(reg_train_min),
  max = as.numeric(reg_train_max)
)

van_temp = cbind(
  min = as.numeric(van_train_min),
  max = as.numeric(van_train_max)
)

tor_select <- vars::VARselect(
  tor_temp,
  lag.max = 90,
  type = "both",
  exogen = X
)
tor_select$selection

reg_select <- vars::VARselect(
  reg_temp,
  lag.max = 90,
  type = "both",
  exogen = Y
)
reg_select$selection

van_select <- vars::VARselect(
  van_temp,
  lag.max = 90,
  type = "both",
  exogen = Z
)
van_select$selection


# Model Fitting and Diagnostics Functions
# Model fitting and selection function
fit_city_var <- function(min_ts, max_ts, p, K = 10) {
  # Combine minimum and maximum temperatures
  temp <- cbind(
    min = as.numeric(min_ts),
    max = as.numeric(max_ts)
  )
  
  stopifnot(
    length(min_ts) == length(max_ts),
    all(is.finite(temp)),
    p >= 1
  )
  
  # Fourier seasonality
  X <- forecast::fourier(max_ts, K = K)
  
  # Fit bivariate VAR
  fit <- vars::VAR(
    temp,
    p = p,
    type = "both",
    exogen = X
  )
  
  # Bivariate residuals
  res <- as.matrix(resid(fit))
  
  # Multivariate Gaussian
  mu_gauss <- colMeans(res)
  centered <- sweep(res, 2, mu_gauss, "-")
  Sigma_gauss <- crossprod(centered) / nrow(res)
  ll_gauss <- sum(mvtnorm::dmvnorm(
    res,
    mean = mu_gauss,
    sigma = Sigma_gauss,
    log = TRUE
  ))
  
  # Multivariate Student-t
  t_fit <- fitHeavyTail::fit_mvt(
    res,
    nu = "iterative",
    nu_iterative_method = "ECME",
    max_iter = 1000
  )
  
  if (!isTRUE(t_fit$converged)) {
    warning("Student-t fitting did not converge.")
  }
  
  ll_t <- sum(mvtnorm::dmvt(
    res,
    delta = t_fit$mu,
    sigma = t_fit$scatter,
    df = t_fit$nu,
    log = TRUE
  ))
  
  # Compare distributions
  AIC_values <- c(
    Gaussian = -2 * ll_gauss + 2 * 5,
    Student_t = -2 * ll_t + 2 * 6
  )
  best_distribution <- names(which.min(AIC_values))
  
  # Return everything in one object
  list(
    fit = fit,
    min_ts = min_ts,
    max_ts = max_ts,
    K = K,
    residuals = res,
    gaussian = list(
      mu = mu_gauss,
      Sigma = Sigma_gauss,
      logLik = ll_gauss
    ),
    student_t = t_fit,
    AIC = AIC_values,
    best_distribution = best_distribution
  )
}


# Model diagnostics function
diagnose_city_var <- function(model, lags.pt = 30, plot_start = 1970, plot_end = 2025) {
  fit <- model$fit
  res <- model$residuals
  
  # Numerical diagnostics
  cat("\nVAR order:", fit$p, "\n")
  
  cat(
    "Stable VAR:",
    all(Mod(vars::roots(fit)) < 1),
    "\n"
  )
  
  cat("\nPortmanteau test:\n")
  print(vars::serial.test(
    fit,
    lags.pt = lags.pt,
    type = "PT.asymptotic"
  ))
  
  cat("\nNormality test:\n")
  print(vars::normality.test(fit))
  
  cat("\nResidual distribution AIC:\n")
  print(model$AIC)
  
  cat("\nPreferred by AIC:\n")
  print(model$best_distribution)
  
  cat("\nStudent-t degrees of freedom:\n")
  print(model$student_t$nu)
  
  # Observed vs fitted
  oldpar <- par(no.readonly = TRUE)
  on.exit(par(oldpar))
  
  Y <- as.matrix(fit$y)
  fitted_Y <- fitted(fit)
  
  times <- as.numeric(time(model$max_ts))
  fitted_times <- times[(fit$p + 1):nrow(Y)]
  
  par(mfrow = c(2, 1))
  
  for (variable in c("min", "max")) {
    
    plot(
      times, Y[, variable],
      type = "l",
      xlim = c(plot_start, plot_end),
      xlab = "Year",
      ylab = "Temperature (°C)",
      main = paste(variable, "Observed vs Fitted")
    )
    
    lines(
      fitted_times,
      fitted_Y[, variable],
      col = "red"
    )
  }
  
  # Bivariate residual ACF
  par(mfrow = c(1, 1))
  
  acf(res, lag.max = 90)
  
  # Joint residual diagnostics
  par(mfrow = c(1, 3))
  plot(
    res[, "min"], res[, "max"],
    pch = 16, cex = 0.3,
    xlab = "Min residual",
    ylab = "Max residual",
    main = "Joint Residuals"
  )
  
  # Multivariate Gaussian QQ
  d2_gauss <- mahalanobis(
    res,
    center = model$gaussian$mu,
    cov = model$gaussian$Sigma
  )
  
  qqplot(
    qchisq(ppoints(nrow(res)), df = 2),
    sort(d2_gauss),
    main = "Gaussian QQ",
    xlab = "Theoretical",
    ylab = "Observed"
  )
  
  abline(0, 1, col = "red")
  
  # Multivariate Student-t QQ
  d2_t <- mahalanobis(
    res,
    center = model$student_t$mu,
    cov = model$student_t$scatter
  )
  
  qqplot(
    2 * qf(
      ppoints(nrow(res)),
      df1 = 2,
      df2 = model$student_t$nu
    ),
    sort(d2_t),
    main = "Student-t QQ",
    xlab = "Theoretical",
    ylab = "Observed"
  )
  
  abline(0, 1, col = "red")
  
  invisible(model)
}


# Fit Models and Run Diagnostics
tor_model <- fit_city_var(
  tor_train_min, tor_train_max, p = 5
)

reg_model <- fit_city_var(
  reg_train_min, reg_train_max, p = 9
)

van_model <- fit_city_var(
  van_train_min, van_train_max, p = 4
)

diagnose_city_var(tor_model, plot_start = 1970, plot_end = 1975)
diagnose_city_var(reg_model)
diagnose_city_var(van_model)


# Helper Functions
count_heatwaves <- function(
    sim, dates, min_cut, max_cut, history = NULL, min_days = 3
) {
  
  # Include enough history to detect heatwaves crossing the training boundary
  n_history <- 0
  if (!is.null(history) && min_days > 1) {
    n_history <- min(nrow(history), min_days - 1)
    sim <- rbind(tail(history, n_history), sim)
  }
  
  n_history <- nrow(sim) - length(dates)
  
  hot <- sim[, "min"] >= min_cut &
    sim[, "max"] >= max_cut
  
  runs <- rle(hot)
  
  # End positions of runs lasting at least min_days days
  ends <- cumsum(runs$lengths)[
    runs$values & runs$lengths >= min_days
  ]
  
  # Convert to simulated-day indices
  ends <- ends - n_history
  ends <- ends[ends >= 1 & ends <= length(dates)]
  
  years <- unique(format(dates, "%Y"))
  
  as.integer(table(factor(
    format(dates[ends], "%Y"),
    levels = years
  )))
}

future_dates_365 <- function(last_date, H) {
  
  dates <- seq.Date(
    as.Date(last_date) + 1,
    by = "day",
    length.out = H + ceiling(H / 365) + 5
  )
  
  dates <- dates[
    format(dates, "%m-%d") != "02-29"
  ]
  
  head(dates, H)
}


# Simulation Function
simulate_city_var <- function(
    model,
    last_date,
    H = 365,
    M = 1000,
    min_cut,
    max_cut,
    min_days = 3,
    innovation = c(
      "selected", "student_t", "gaussian", "bootstrap"
    ),
    seed = 42
) {
  
  set.seed(seed)
  innovation <- match.arg(innovation)
  
  if (innovation == "selected") {
    innovation <- if (
      model$best_distribution == "Student_t"
    ) "student_t" else "gaussian"
  }
  
  fit <- model$fit
  Y <- as.matrix(fit$y)
  res <- model$residuals
  
  p <- fit$p
  k <- fit$K
  
  # Future Fourier seasonality
  X_future <- forecast::fourier(
    model$max_ts,
    K = model$K,
    h = H
  )
  
  # Convert vars coefficients to tsDyn ordering
  B <- vars::Bcoef(fit)
  
  lag_cols <- seq_len(k * p)
  det_cols <- k * p + seq_len(2)
  exo_cols <- seq.int(k * p + 3, ncol(B))
  
  B_sim <- B[, c(det_cols, lag_cols, exo_cols),
             drop = FALSE]
  
  stopifnot(ncol(X_future) == length(exo_cols))
  
  # Last p observed temperature pairs
  Ystart <- tail(Y, p)
  
  # Date indices for simulation
  dates <- future_dates_365(last_date, H)
  years <- unique(format(dates, "%Y"))
  
  counts <- matrix(
    0L,
    nrow = length(years),
    ncol = M,
    dimnames = list(years, NULL)
  )
  
  example_path <- NULL
  
  # Center observed residuals for bootstrap simulation
  centered_res <- sweep(res, 2, colMeans(res), "-")
  
  for (m in seq_len(M)) {
    
    # Generate new bivariate innovations
    eps <- switch(
      innovation,
      
      student_t = mvtnorm::rmvt(
        H,
        delta = rep(0, k),
        sigma = model$student_t$scatter,
        df = model$student_t$nu
      ),
      
      gaussian = mvtnorm::rmvnorm(
        H,
        mean = rep(0, k),
        sigma = model$gaussian$Sigma
      ),
      
      bootstrap = centered_res[
        sample.int(nrow(res), H, replace = TRUE),
        ,
        drop = FALSE
      ]
    )
    
    # Generate joint min/max temperatures
    sim <- tsDyn::VAR.sim(
      B = B_sim,
      n = H,
      lag = p,
      include = "both",
      starting = Ystart,
      innov = eps,
      exogen = as.matrix(X_future),
      trendStart = nrow(Y) + 1
    )
    
    colnames(sim) <- colnames(Y)
    
    # Count annual heatwave episodes
    counts[, m] <- count_heatwaves(
      sim,
      dates,
      min_cut,
      max_cut,
      history = Y,
      min_days = min_days
    )
    
    if (m == 1) {
      example_path <- sim
    }
  }
  
  summary <- data.frame(
    year = as.integer(years),
    mean = rowMeans(counts),
    # 95% predictive intervals
    lower = apply(counts, 1, quantile, 0.025),
    upper = apply(counts, 1, quantile, 0.975)
  )
  
  list(
    summary = summary,
    counts = counts,
    example_path = example_path,
    future_dates = dates,
    innovation = innovation,
    min_days = min_days
  )
}


# Run Simulations
tor_sim <- simulate_city_var(
  tor_model,
  last_date = "1999-12-31",
  min_cut = 20,
  max_cut = 31,
  H = 9490
)

reg_sim <- simulate_city_var(
  reg_model,
  last_date = "1999-12-31",
  min_cut = 16,
  max_cut = 32,
  H = 9490
)

van_sim <- simulate_city_var(
  van_model,
  last_date = "1999-12-31",
  min_cut = 16,
  max_cut = 29,
  H = 9490
)


tor_sim$summary
reg_sim$summary
van_sim$summary

matplot(
  tor_sim$example_path,
  type = "l",
  lty = 1,
  col = c("blue", "red"),
  xlab = "Simulated day",
  ylab = "Temperature (°C)",
  main = "Toronto Simulated Temperatures"
)

legend(
  "topright",
  legend = c("Minimum", "Maximum"),
  col = c("blue", "red"),
  lty = 1
)


# Evaluate Observed Heatwave Counts
evaluate_city_var <- function(
    simulation,
    model,
    test_min,
    test_max,
    min_cut,
    max_cut,
    min_days = simulation$min_days
) {
  stopifnot(min_days == simulation$min_days)
  
  observed <- cbind(
    min = as.numeric(test_min),
    max = as.numeric(test_max)
  )
  
  stopifnot(
    nrow(observed) == length(simulation$future_dates)
  )
  
  observed_counts <- count_heatwaves(
    observed,
    dates = simulation$future_dates,
    min_cut = min_cut,
    max_cut = max_cut,
    min_days = min_days,
    history = model$fit$y
  )
  
  comparison <- simulation$summary
  comparison$observed <- observed_counts
  
  years <- comparison$year
  
  observed_slope <- unname(coef(
    lm(observed_counts ~ years)
  )[2])
  
  simulated_slopes <- apply(
    simulation$counts, 2,
    function(x) unname(coef(lm(x ~ years))[2])
  )
  
  observed_total <- sum(observed_counts)
  simulated_totals <- colSums(simulation$counts)
  
  metrics <- list(
    observed_total = observed_total,
    expected_total = mean(simulated_totals),
    total_interval = quantile(
      simulated_totals, c(0.025, 0.975)
    ),
    total_upper_tail = mean(
      simulated_totals >= observed_total
    ),
    observed_slope = observed_slope,
    simulated_slope_interval = quantile(
      simulated_slopes, c(0.025, 0.975)
    ),
    slope_upper_tail = mean(
      simulated_slopes >= observed_slope
    )
  )
  
  list(
    comparison = comparison,
    metrics = metrics
  )
}

tor_eval <- evaluate_city_var(
  simulation = tor_sim,
  model = tor_model,
  test_min = tor_val_min,
  test_max = tor_val_max,
  min_cut = 20,
  max_cut = 31
)

tor_eval$comparison
tor_eval$metrics

reg_eval <- evaluate_city_var(
  simulation = reg_sim,
  model = reg_model,
  test_min = reg_val_min,
  test_max = reg_val_max,
  min_cut = 16,
  max_cut = 32
)

reg_eval$comparison
reg_eval$metrics


van_eval <- evaluate_city_var(
  simulation = van_sim,
  model = van_model,
  test_min = van_val_min,
  test_max = van_val_max,
  min_cut = 16,
  max_cut = 29
)

van_eval$comparison
van_eval$metrics


# Regina Monthly Residual Diagnostics
res <- reg_model$residuals
reg_dates <- remove_leap_day(reg_dat_interp)$DATE

# Keep training dates (1970–1999)
reg_dates <- reg_dates[
  reg_dates >= as.Date("1970-01-01") &
    reg_dates <= as.Date("1999-12-31")
]

# Verify dates match the training series
stopifnot(length(reg_dates) == length(reg_train_min))

# Align dates with residuals (first p observations are lost)
dates_res <- tail(reg_dates, nrow(res))
stopifnot(length(dates_res) == nrow(res))

# Extract month
month <- as.integer(format(dates_res, "%m"))

# Estimate monthly covariance matrices
monthly_cov <- lapply(1:12, function(m) {
  cov(res[month == m, , drop = FALSE])
})

# January covariance matrix
monthly_cov[[1]]

# Monthly standard deviations
monthly_sd <- t(sapply(monthly_cov, function(S) {
  sqrt(diag(S))
}))

# Plot
matplot(
  1:12, monthly_sd,
  type = "b", pch = 1:2, lty = 1,
  xlab = "Month",
  ylab = "Residual standard deviation"
)

legend(
  "topright",
  legend = c("Minimum", "Maximum"),
  col = 1:2, pch = 1:2, lty = 1
)


# Prediction Training: 1970–2019
tor_pred_train_min <- window(tor_min_ts, end = c(2019, 365))
tor_pred_train_max <- window(tor_max_ts, end = c(2019, 365))
reg_pred_train_min <- window(reg_min_ts, end = c(2019, 365))
reg_pred_train_max <- window(reg_max_ts, end = c(2019, 365))
van_pred_train_min <- window(van_min_ts, end = c(2019, 365))
van_pred_train_max <- window(van_max_ts, end = c(2019, 365))

# Prediction Validation: 2020–2025
tor_pred_val_min <- window(tor_min_ts, start = c(2020, 1))
tor_pred_val_max <- window(tor_max_ts, start = c(2020, 1))
reg_pred_val_min <- window(reg_min_ts, start = c(2020, 1))
reg_pred_val_max <- window(reg_max_ts, start = c(2020, 1))
van_pred_val_min <- window(van_min_ts, start = c(2020, 1))
van_pred_val_max <- window(van_max_ts, start = c(2020, 1))

tor_pred_model <- fit_city_var(
  tor_pred_train_min, tor_pred_train_max, p = 19
)

reg_pred_model <- fit_city_var(
  reg_pred_train_min, reg_pred_train_max, p = 10
)

van_pred_model <- fit_city_var(
  van_pred_train_min, van_pred_train_max, p = 13
)

diagnose_city_var(tor_pred_model)
diagnose_city_var(reg_pred_model)
diagnose_city_var(van_pred_model)


# Number of steps to predict ahead
n=365*6

# Forecast n observations of min and max temperatures for a specific city
city_predict <- function(model,n){
  X_future <- forecast::fourier(
    model$max_ts,
    K = model$K,
    h = n
  )
  colnames(X_future) <- gsub("-",".",colnames(X_future))
  
  pred <- predict(model$fit,n.ahead=n,dumvar=X_future)
  
  list(
    pred = pred,
    min_ts = ts(pred$fcst$min[, "fcst"],start=2020,frequency=365),
    max_ts = ts(pred$fcst$max[, "fcst"],start=2020,frequency=365),
    min_lower = ts(pred$fcst$min[, "lower"],start=2020,frequency=365),
    max_lower = ts(pred$fcst$max[, "lower"],start=2020,frequency=365),
    min_upper = ts(pred$fcst$min[, "upper"],start=2020,frequency=365),
    max_upper = ts(pred$fcst$max[, "upper"],start=2020,frequency=365)
  )
}

# Forecast using fitted models
tor_pred <- city_predict(tor_pred_model,n)
reg_pred <- city_predict(reg_pred_model,n)
van_pred <- city_predict(van_pred_model,n)


# Helper function for plotting forecasts
year_to_index <- function(k){
  which(seq(1970,2026,1/365) %in% k)
}


plot_city_pred <- function(pred,city,type,n){
  if(type != "min" && type != "max"){
    warning("Invalid temperature parameter, must be \"min\" or \"max\"")
    stop()
  }
  
  type_2 = "Minimum"
  if(type == "max"){
    type_2 = "Maximum"
  }
  plot(
    pred$pred,
    names=type,
    main = paste(city, type_2, "Temperature Forecast"),
    xlim = year_to_index(c(2019+((365-n)/365),2020+(n/365))),
    ylim = c(-40,40),
    xlab = "Number of Observations",
    ylab = "Temperature (°C)"
  )
}

# Plot forecasts with 95% prediction intervals
par(mfrow=c(2,3))
plot_city_pred(tor_pred,"Toronto","min",n)
plot_city_pred(tor_pred,"Toronto","max",n)
plot_city_pred(reg_pred,"Regina","min",n)
plot_city_pred(reg_pred,"Regina","max",n)
plot_city_pred(van_pred,"Vancouver","min",n)
plot_city_pred(van_pred,"Vancouver","max",n)


plot_city_pred_compare <- function(pred,city_ts,city,type){
  if(type != "min" && type != "max"){
    warning("Invalid temperature parameter, must be \"min\" or \"max\"")
    stop()
  }
  
  if(type == "min"){
    x_actual = window(city_ts,start=start(pred$min_ts),end=end(pred$min_ts))
    plot(
      x_actual,
      ylim = range(c(pred$min_lower-10, pred$min_upper+10)),
      main = paste(city, "Minimum Temp"),
      xlab = "Year",
      ylab = "Temperature (°C)"
    )
    polygon(
      x = c(time(pred$min_ts), rev(time(pred$min_ts))),
      y = c(pred$min_lower, rev(pred$min_upper)),
      col = adjustcolor("lightblue", alpha.f = 0.5),
      border = NA
    )
    lines(pred$min_ts,col="steelblue",lty=2)
    lines(x_actual)
    
    legend(
      "topright",
      legend = c("Actual Temperature (°C)", "Predicted Temperature (°C)"),
      col = c("black", "steelblue"),
      lty = c(1, 2),
      lwd = 2,
      cex = 0.8
    )
  }
  
  if(type == "max"){
    x_actual = window(city_ts,start=start(pred$max_ts),end=end(pred$max_ts))
    plot(
      x_actual,
      ylim = range(c(pred$max_lower-10, pred$max_upper+10)),
      main = paste(city, "Maximum Temp"),
      xlab = "Year",
      ylab = "Temperature (°C)"
    )
    polygon(
      x = c(time(pred$max_ts), rev(time(pred$max_ts))),
      y = c(pred$max_lower, rev(pred$max_upper)),
      col = adjustcolor("lightblue", alpha.f = 0.5),
      border = NA
    )
    lines(pred$max_ts,col="steelblue",lty=2)
    lines(x_actual)
    
    legend(
      "topright",
      legend = c("Actual Temperature (°C)", "Predicted Temperature (°C)"),
      col = c("black", "steelblue"),
      lty = c(1, 2),
      lwd = 2,
      cex = 0.8
    )
  }
}
par(mfrow=c(2,3))
plot_city_pred_compare(tor_pred,tor_min_ts,"Toronto","min")
plot_city_pred_compare(tor_pred,tor_max_ts,"Toronto","max")
plot_city_pred_compare(reg_pred,reg_min_ts,"Regina","min")
plot_city_pred_compare(reg_pred,reg_max_ts,"Regina","max")
plot_city_pred_compare(van_pred,van_min_ts,"Vancouver","min")
plot_city_pred_compare(van_pred,van_max_ts,"Vancouver","max")


# Gets MSE and RMSE of prediction
evaluate_city_pred <- function(pred,city_min_ts,city_max_ts){
  city_min_ts_w <- window(city_min_ts, start=start(pred$min_ts),end=end(pred$min_ts))
  city_max_ts_w <- window(city_max_ts, start=start(pred$max_ts),end=end(pred$max_ts))
  
  RMSE_min <- sqrt(mean((city_min_ts_w-pred$min_ts)^2))
  RMSE_max <-  sqrt(mean((city_max_ts_w-pred$max_ts)^2))
  RMSE <- cbind(RMSE_min,RMSE_max)
  
  MAE_min <- mean(abs(city_min_ts_w-pred$min_ts))
  MAE_max <- mean(abs(city_max_ts_w-pred$max_ts))
  MAE <- cbind(MAE_min, MAE_max)
  MAPE_min = round(mean(abs((city_min_ts_w-pred$min_ts)/city_min_ts_w))*100,3)
  MAPE_max = round(mean(abs((city_max_ts_w-pred$max_ts)/city_max_ts_w))*100,3)
  MAPE = cbind(paste0(as.character(MAPE_min),"%"), paste0(as.character(MAPE_max),"%"))
  
  obs_in_PI_min <- sum((city_min_ts_w > pred$min_lower & city_min_ts_w < pred$min_upper))
  obs_in_PI_max <- sum((city_max_ts_w > pred$max_lower & city_max_ts_w < pred$max_upper))
  obs_in_PI <- cbind(obs_in_PI_min, obs_in_PI_max)*100/length(pred$min_ts)
  
  list(
    RMSE = round(RMSE,3),
    MAE = round(MAE,3),
    obs_in_PI = obs_in_PI,
    MAPE = MAPE
  )
}

tor_pred_eval <- evaluate_city_pred(tor_pred,tor_min_ts,tor_max_ts)
reg_pred_eval <- evaluate_city_pred(reg_pred,reg_min_ts,reg_max_ts)
van_pred_eval <- evaluate_city_pred(van_pred,van_min_ts,van_max_ts)

# Prediction accuracy metrics
pred_eval <- rbind(cbind(tor_pred_eval$RMSE,reg_pred_eval$RMSE,van_pred_eval$RMSE),
                   cbind(tor_pred_eval$MAE,reg_pred_eval$MAE,van_pred_eval$MAE),
                   cbind(tor_pred_eval$obs_in_PI,reg_pred_eval$obs_in_PI,van_pred_eval$obs_in_PI),
                   cbind(tor_pred_eval$MAPE,reg_pred_eval$MAPE,van_pred_eval$MAPE))

colnames(pred_eval) <- c("Toronto Min",
                         "Toronto Max",
                         "Regina Min",
                         "Regina Max",
                         "Vancouver Min",
                         "Vancouver Max"
)
rownames(pred_eval) <- c("RMSE","MAE","Obs. in PI (%)","MAPE")
pred_eval


RMSE_steps <- function(pred,city_ts,type){
  if(type != "min" && type != "max"){
    warning("Invalid temperature parameter, must be \"min\" or \"max\"")
    stop()
  }
  
  sq_errors <- c()
  city_ts_w <- window(city_ts, start=start(pred$min_ts),end=end(pred$min_ts))
  for(i in seq(1:length(pred$min_ts))){
    if(type=="min"){
      sq_errors <- append(sq_errors,((city_ts_w[i]-pred$min_ts[i])^2))
    }
    if(type=="max"){
      sq_errors <- append(sq_errors,((city_ts_w[i]-pred$max_ts[i])^2))
    }
  }
  sqrt(cumsum(sq_errors)/seq_along(sq_errors))
}


par(mfrow=c(2,3))
plot(RMSE_steps(tor_pred,tor_min_ts,"min"),
     type="l",
     ylim=c(0,10),
     main = "Toronto Min Temp. Pred. RMSE",
     xlab = "Number of steps ahead",
     ylab = "RMSE")

plot(RMSE_steps(reg_pred,reg_min_ts,"min"),
     type="l",
     ylim=c(0,10),
     main = "Regina Min Temp. Predic. RMSE",
     xlab = "Number of steps ahead",
     ylab = "RMSE")

plot(RMSE_steps(van_pred,van_min_ts,"min"),
     type="l",
     ylim=c(0,10),
     main = "Vancouver Min Temp. Pred. RMSE",
     xlab = "Number of steps ahead",
     ylab = "RMSE")

plot(RMSE_steps(tor_pred,tor_max_ts,"max"),
     type="l",
     ylim=c(0,10),
     main = "Toronto Max Temp. Pred. RMSE",
     xlab = "Number of steps ahead",
     ylab = "RMSE")

plot(RMSE_steps(reg_pred,reg_max_ts,"max"),
     type="l",
     ylim=c(0,10),
     main = "Regina Max Temp. Pred. RMSE",
     xlab = "Number of steps ahead",
     ylab = "RMSE")

plot(RMSE_steps(van_pred,van_max_ts,"max"),
     type="l",
     ylim=c(0,10),
     main = "Vancouver Max Temp. Pred. RMSE",
     xlab = "Number of steps ahead",
     ylab = "RMSE")


# Monthly Heatwave Plots and ACF/PACF
# (fig.width=8, fig.height=4 in the Rmd)
par(mfrow=c(1,3))
plot(heatwave_ts_monthly)
plot(reg_heatwave_ts_monthly)
plot(van_heatwave_ts_monthly)
par(mfrow=c(1,1))

# ACF and PACF of monthly heatwave counts, up to 48 months of lag
# (fig.width=6, fig.height=4 in the Rmd)
par(mfrow = c(2, 3))
acf(
  heatwave_ts_monthly,
  lag.max = 48,
  main = "ACF: Heatwaves - Toronto"
)

acf(
  reg_heatwave_ts_monthly,
  lag.max = 48,
  main = "ACF: Heatwaves - Regina"
)

acf(
  van_heatwave_ts_monthly,
  lag.max = 48,
  main = "ACF: Heatwaves - Vancouver"
)

pacf(
  heatwave_ts_monthly,
  lag.max = 48,
  main = "PACF: Heatwaves - Toronto"
)

pacf(
  reg_heatwave_ts_monthly,
  lag.max = 48,
  main = "PACF: Heatwaves - Regina"
)

pacf(
  van_heatwave_ts_monthly,
  lag.max = 48,
  main = "PACF: Heatwaves - Vancouver"
)
par(mfrow = c(1, 1))