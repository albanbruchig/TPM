## -----------------------------------------------------------------------------
##
## Title: "4. Causal inference": SEM of the yearly distance travelled by car
##
## Group E, Transport Planning Methods 2026
## Built on the course template by Katja Schimohr, updated by Jerome Laviolette
## (IVT, ETHZ), 2026-11-27. The sections follow the template:
##   0) Packages, paths and settings
##   1) Load SMP wave 4
##   2) Explore variables
##   3) Prepare variables
##   4) Subset, NAs and outliers
##   5) Check assumptions (normality)
##   6) CFA of the latent variable
##   7) SEM
##   8) Results: table and figures
##   9) Robustness checks
##   10) Numbers for the report
##
## Research question (assignment): "Which factors are related to the yearly
## distance travelled by car among individuals in the Swiss Mobility Panel?"
## The SEM is a cross-sectional association model: it does not identify causal
## effects, and the results are interpreted as conditional associations.
##
## Conceptual model (figure 4.1, written in section 8):
##   background variables (age, gender, education, employment, income,
##   children, single-family house, local car-sharing supply)
##     -> environmental concern ENV (latent, 5 items w4_q68x1-x5)
##     -> mobility tools (cars in the household, GA travelcard)
##     -> car km per year (w4_q20)
##   Every background variable has a path to every endogenous variable, ENV has
##   paths to both mobility tools and to car km, and the two mobility tools have
##   a residual covariance (joint ownership decision).
##
## Data protection: the SMP data are course data. They are read directly from
## the password-protected SMP_data_PWD.zip into memory (do not unzip the file);
## the password is asked when the script runs (or read from the environment
## variable SMP_ZIP_PASSWORD) and is never written in the script. The script
## writes only aggregated results (estimates, descriptive statistics, frequency
## tables, figures), never individual records.
## -----------------------------------------------------------------------------


### 0) Packages, paths and settings ---------------------------------------------

options(max.print = 99999) # Set the max lines to be printed in the console
options(width = 160)       # wide console output, so that the tables are not wrapped

pkgs <- c("data.table", "ggplot2", "MASS", "lavaan", "semTools", "psych",
          "tidyverse", "labelled", "patchwork", "archive", "askpass")
to_install <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(to_install) > 0) install.packages(to_install)

library(data.table)   # Extension of `data.frame`
library(ggplot2)      # Create Elegant Data Visualisations Using the Grammar of Graphics
library(MASS)         # Support Functions and Datasets for Venables and Ripley's MASS
library(lavaan)       # Latent Variable Analysis
library(semTools)     # Useful Tools for Structural Equation Modeling
library(psych)        # Procedures for Psychological, Psychometric, and Personality Research
library(tidyverse)    # tidyverse: Easily Install and Load the 'Tidyverse'
library(labelled)     # Manipulating Labelled Data
library(patchwork)    # Combine the two panels of the results figure
# MASS::select and dplyr::select clash: dplyr:: is written explicitly below.
has_summarytools <- requireNamespace("summarytools", quietly = TRUE) # optional (hard to install on Mac)

# ADJUST: folder that contains SMP_data_PWD.zip (directly or in a sub-folder)
path_data   <- "/Users/albanbruchig/Documents/School/ETHZ/Fall/Transport Planning Methods/"
smp_zip     <- NULL   # NULL = search path_data and its sub-folders for SMP_data_PWD.zip
out_dir     <- file.path(path_data, "output", "assignment_4")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

# Settings
survey_year     <- 2022    # age = survey_year - year of birth (as in the template)
estimator       <- "MLR"   # robust ML: non-normal indicators and outcome (section 5)
drop_weak_items <- TRUE    # drop ENV indicators with a standardized loading below loading_min
loading_min     <- 0.40
run_robustness  <- TRUE    # section 9: WLSMV with ordinal items, survey weights

find_input <- function(file, name) {
  if (!is.null(file)) {
    if (file.exists(file)) return(file)
    stop("File not found: ", file)
  }
  direct <- file.path(path_data, name)
  if (file.exists(direct)) return(direct)
  hits <- list.files(path_data, pattern = paste0("^", gsub(".", "\\.", name, fixed = TRUE), "$"),
                     recursive = TRUE, full.names = TRUE)
  hits <- hits[!grepl("/output/", hits, fixed = TRUE)]
  if (length(hits) == 0) stop(name, " not found in ", path_data, " or its sub-folders: set the path by hand.")
  if (length(hits) > 1) message("Several copies of ", name, " found, using: ", hits[1])
  hits[1]
}
smp_zip <- find_input(smp_zip, "SMP_data_PWD.zip")

# Small helpers
valid <- function(x) {                     # SMP missing codes are negative (-9, -22 ... -99)
  x <- suppressWarnings(as.numeric(x))
  replace(x, x < 0, NA)
}
stars <- function(p) dplyr::case_when(p < 0.001 ~ "***", p < 0.01 ~ "**", p < 0.05 ~ "*", TRUE ~ "")
sig_level <- function(p) factor(dplyr::case_when(p < 0.001 ~ "p < 0.001", p < 0.01 ~ "p < 0.01",
                                                 p < 0.05 ~ "p < 0.05", TRUE ~ "not significant"),
                                levels = c("p < 0.001", "p < 0.01", "p < 0.05", "not significant"))
save_csv <- function(x, name) write.csv(x, file.path(out_dir, name), row.names = FALSE)
fit_table <- function(fit) {
  wanted <- c("npar", "chisq", "df", "pvalue", "chisq.scaled", "df.scaled", "pvalue.scaled",
              "chisq.scaling.factor", "rmsea", "rmsea.ci.lower", "rmsea.ci.upper",
              "rmsea.robust", "rmsea.ci.lower.robust", "rmsea.ci.upper.robust",
              "rmsea.scaled", "cfi", "cfi.robust", "cfi.scaled", "tli", "tli.robust", "tli.scaled", "srmr", "aic", "bic")
  fm <- fitMeasures(fit)
  fm <- fm[intersect(wanted, names(fm))]
  data.frame(measure = names(fm), value = round(as.numeric(fm), 4))
}


### 1) Load SMP wave 4 -----------------------------------------------------------

# Read the data and the labels from the protected ZIP into memory (no file is extracted)
read_protected_smp <- function(zfile) {
  password <- Sys.getenv("SMP_ZIP_PASSWORD", unset = "")
  if (!nzchar(password)) password <- askpass::askpass("Password for SMP_data_PWD.zip")
  if (is.null(password) || !nzchar(password)) stop("No ZIP password entered.")
  members <- archive::archive(zfile, password = password)$path
  members <- members[!grepl("^__MACOSX/|/\\._", members)]
  cat("Files in the ZIP:", paste(members, collapse = ", "), "\n")
  pick <- function(pattern) {
    hit <- members[grepl(pattern, basename(members), ignore.case = TRUE)]
    if (length(hit) == 0) NA_character_ else hit[1]
  }
  smp_member <- pick("^smp_w4_tpm\\.(csv|parquet)$")
  if (is.na(smp_member)) smp_member <- pick("smp.*\\.(csv|parquet)$")
  if (is.na(smp_member)) stop("No SMP data file (csv/parquet) found in the ZIP.")
  lab_member <- pick("label.*\\.csv$")
  read_member <- function(name) {
    con <- archive::archive_read(zfile, file = name, mode = if (grepl("parquet$", name)) "rb" else "r",
                                 password = password)
    on.exit(try(close(con), silent = TRUE), add = TRUE)
    if (grepl("parquet$", name, ignore.case = TRUE)) {   # parquet: read the bytes, then parse in memory
      bytes <- raw(0)
      repeat { chunk <- readBin(con, "raw", 1e7); if (length(chunk) == 0) break; bytes <- c(bytes, chunk) }
      return(as.data.frame(arrow::read_parquet(arrow::BufferReader$create(bytes))))
    }
    read.csv(con, stringsAsFactors = FALSE)
  }
  list(smp = read_member(smp_member), labels = if (!is.na(lab_member)) read_member(lab_member) else NULL)
}
smp_in <- read_protected_smp(smp_zip)
smp    <- smp_in$smp                                             # Swiss Mobility Panel, wave 4
labels <- smp_in$labels                                          # variable labels
rm(smp_in)
cat("SMP extract:", nrow(smp), "respondents,", ncol(smp), "columns\n")

# combine labels with colnames (matched by name, so the order does not matter)
if (!is.null(labels)) {
  if (!all(c("variable", "label") %in% names(labels))) names(labels)[1:2] <- c("variable", "label")
  cat("Column names identical to the label file:", identical(colnames(smp), labels$variable), "\n")
  lab_idx <- match(colnames(smp), labels$variable)
  for (i in seq_along(smp)) {
    if (!is.na(lab_idx[i])) attr(smp[[i]], "label") <- labels$label[lab_idx[i]]
  }
} else {
  message("No label file in the ZIP: variable labels are taken from the codebook only.")
}

# Variables of the conceptual model (see the codebook)
raw_needed <- c(
  birth_year   = "w4_q1",    gender      = "w4_q2",    education   = "w4_q3",
  emp_public   = "w4_q4x1",  emp_private = "w4_q4x2",  emp_self    = "w4_q4x3",
  licence      = "w4_q10",   ga          = "w4_q12x1", car_use     = "w4_q13",
  no_car_acc   = "w4_q14x7", cars_hh     = "w4_q15",   car_km      = "w4_q20",
  env1 = "w4_q68x1", env2 = "w4_q68x2", env3 = "w4_q68x3", env4 = "w4_q68x4", env5 = "w4_q68x5",
  children     = "w4_q85",   dwelling    = "w4_q86",   income      = "w4_q87")
raw_optional <- c(carsharing_local = "w4_q47x1", weight = "w4_weight")

missing_cols <- raw_needed[!raw_needed %in% names(smp)]
if (length(missing_cols) > 0) {
  stop("These variables are not in the extract: ", paste(missing_cols, collapse = ", "),
       "\nCheck names(smp) and adapt raw_needed and the model in sections 3 and 7.")
}
use_cs_local <- "w4_q47x1" %in% names(smp)
use_weight   <- "w4_weight" %in% names(smp)
if (!use_cs_local) message("w4_q47x1 (car-sharing near home) is not in the extract: the model runs without it.")
raw_used <- c(raw_needed, raw_optional[raw_optional %in% names(smp)])


### 2) Explore variables ---------------------------------------------------------

# Labels of the variables used (template: look_for)
try(print(labelled::look_for(smp[, raw_used])))

# Missing codes per variable (codebook: -88 = missing by filter, -9/-99 = don't know / no answer ...)
miss_codes <- sapply(smp[, raw_used], function(x) {
  x <- suppressWarnings(as.numeric(x)); c(negative_code = sum(x < 0, na.rm = TRUE), NA_in_file = sum(is.na(x)))
})
print(t(miss_codes))

# Filters of the questionnaire that decide the recoding in section 3
cat("\nw4_q13 car use frequency (6 = never; w4_q20 is only asked if != 6):\n"); print(table(smp$w4_q13, useNA = "ifany"))
cat("\nw4_q10 driving licence (w4_q14/w4_q15 are only asked to licence holders):\n"); print(table(smp$w4_q10, useNA = "ifany"))
cat("\nw4_q14x7 no car access (w4_q15 is only asked with car access):\n"); print(table(smp$w4_q14x7, useNA = "ifany"))
cat("\nw4_q15 cars in household:\n"); print(table(smp$w4_q15, useNA = "ifany"))
cat("\nw4_q20 car km per year (slider 0-50,000 in steps of 2,500):\n"); print(table(smp$w4_q20, useNA = "ifany"))

# Environmental attitudes w4_q68x1-x5 (5-point agreement, -9 = don't know)
for (v in raw_needed[paste0("env", 1:5)]) { cat("\n", v, ":", attr(smp[[v]], "label"), "\n"); print(table(smp[[v]], useNA = "ifany")) }
# All five items are worded in the same direction (agreement = stronger concern),
# so no item has to be reversed.
env_raw <- sapply(smp[, raw_needed[paste0("env", 1:5)]], valid)
cat("\nCorrelations of the environmental items (pairwise complete):\n")
print(round(cor(env_raw, use = "pairwise.complete.obs"), 3))

# Other model variables
for (v in c("w4_q2", "w4_q3", "w4_q12x1", "w4_q85", "w4_q86", "w4_q87", raw_optional["carsharing_local"])) {
  if (v %in% names(smp)) { cat("\n", v, ":", attr(smp[[v]], "label"), "\n"); print(table(smp[[v]], useNA = "ifany")) }
}
if (has_summarytools && interactive()) summarytools::view(summarytools::dfSummary(smp[, raw_used]))


### 3) Prepare variables ---------------------------------------------------------

# Categorical variables in SEM must be dummy coded: 0/1
income_mid <- c(1, 3, 5, 7, 9, 11, 13, 15, 17, 20)  # w4_q87 class midpoints, 1,000 CHF per month
# (top class "above 18,000" set to 20)
emp <- cbind(valid(smp$w4_q4x1), valid(smp$w4_q4x2), valid(smp$w4_q4x3))

smp <- smp %>%
  mutate(
    # outcome: car km per year in 1,000 km. Respondents who never use a car
    # (w4_q13 = 6) did not get w4_q20 (filter code -88): they drive 0 km.
    car_use_freq = valid(w4_q13),
    car_km = case_when(car_use_freq == 6 ~ 0,
                       !is.na(valid(w4_q20)) ~ valid(w4_q20) / 1000,
                       TRUE ~ NA_real_),
    # sociodemographics
    age    = survey_year - valid(w4_q1),
    age10  = age / 10,                                   # per 10 years (scale close to the other variables)
    female = case_when(valid(w4_q2) == 1 ~ 1, valid(w4_q2) == 2 ~ 0, TRUE ~ NA_real_), # 3 = not specified -> NA
    uni    = case_when(valid(w4_q3) %in% 6:7 ~ 1,        # University of Applied Sciences / University, ETH
                       valid(w4_q3) %in% 1:5 ~ 0,        # up to higher vocational training
                       TRUE ~ NA_real_),                 # 8 = other (not classifiable) -> NA
    employed = ifelse(rowSums(!is.na(emp)) == 0, NA,     # employed in the public or private sector or self-employed
                      as.numeric(rowSums(emp == 1, na.rm = TRUE) > 0)),
    income = income_mid[ifelse(valid(w4_q87) %in% 1:10, valid(w4_q87), NA)], # -9 = no answer -> NA
    kids   = as.numeric(valid(w4_q85) > 0),              # at least one person under 18 in the household
    # residential location (no urban/rural type in the extract, two proxies)
    house  = as.numeric(valid(w4_q86) == 1),             # lives in an own single-family house
    cs_local = if (use_cs_local) valid(w4_q47x1) else NA_real_, # "Where I live, I have the opportunity
    #  to use car-sharing" (1-5), urban proxy
    # mobility tools
    licence = valid(w4_q10),
    ga      = valid(w4_q12x1),                           # GA travelcard
    # cars in the household: w4_q15 was only asked with car access; without
    # access (w4_q14x7 = 1) the household is taken to have no car available
    cars = case_when(valid(w4_q14x7) == 1 ~ 0, TRUE ~ valid(w4_q15)),
    # indicators of environmental concern (same direction, no reversal needed)
    env1 = valid(w4_q68x1), env2 = valid(w4_q68x2), env3 = valid(w4_q68x3),
    env4 = valid(w4_q68x4), env5 = valid(w4_q68x5)
  )

var_labels <- c(
  car_km   = "Car km per year (1,000 km)",
  age10    = "Age (per 10 years)",
  female   = "Female",
  uni      = "University degree",
  employed = "Employed",
  income   = "Household income (1,000 CHF/month)",
  kids     = "Children in household",
  house    = "Owns single-family house",
  cs_local = "Car-sharing available near home",
  cars     = "Cars in household",
  ga       = "GA travelcard",
  ENV      = "Environmental concern (ENV)",
  env1     = "env1: worried about future conditions",
  env2     = "env2: heading for a catastrophe",
  env3     = "env3: outraged by media reports",
  env4     = "env4: limits to growth reached",
  env5     = "env5: population not conscious")
var_short <- c(car_km = "Car km", age10 = "Age", female = "Female", uni = "University", employed = "Employed",
               income = "Income", kids = "Children", house = "Single-family house",
               cs_local = "Car-sharing near home", cars = "Cars in HH", ga = "GA", ENV = "ENV")


### 4) Subset, NAs and outliers --------------------------------------------------

x_vars    <- c("age10", "female", "uni", "employed", "income", "kids", "house", if (use_cs_local) "cs_local")
env_items <- paste0("env", 1:5)
model_vars <- c("car_km", x_vars, "cars", "ga", env_items)

clean_log <- data.frame(step = "Respondents in the SMP wave 4 extract", removed = NA, remaining = nrow(smp))
add_log <- function(log, step, before, after) rbind(log, data.frame(step = step, removed = before - after, remaining = after))

# Analysis population: driving licence holders. w4_q14 (car access) and w4_q15
# (cars in household) were only asked to licence holders, so the mobility-tool
# variables are not defined for the others.
lic <- smp %>% filter(licence == 1)
clean_log <- add_log(clean_log, "No driving licence (or licence not reported)", nrow(smp), nrow(lic))

# Missing values per model variable among licence holders (overlapping)
na_by_var <- data.frame(variable = c("age", model_vars),
                        n_missing = colSums(is.na(lic[, c("age", model_vars)])))
print(na_by_var, row.names = FALSE)
save_csv(na_by_var, "missing_by_variable.csv")

# Subset containing only the variables of the analysis, listwise deletion
sem_subset <- lic %>% dplyr::select(all_of(c("age", model_vars)))
n_before <- nrow(sem_subset)
sem_subset <- sem_subset[complete.cases(sem_subset), ]
clean_log <- add_log(clean_log, "At least one missing value in a model variable (listwise deletion)", n_before, nrow(sem_subset))

# Outliers and implausible values
#  - car km: the slider only allowed 0-50,000 km, so there are no extreme values;
#    50,000 km is a top code (">= 50,000") and is kept
#  - cars: 5 = "5 or more"; income: top class open-ended (midpoint assumption)
#  - age: a licence holder must be at least 18; ages above 100 are taken as errors
cat("\nCar km: share at 0 km =", round(mean(sem_subset$car_km == 0), 4),
    ", share at the 50,000 km top code =", round(mean(sem_subset$car_km == 50), 4), "\n")
q <- quantile(sem_subset$car_km, c(0.25, 0.75)); iqr <- diff(q)
cat("Car km above Q3 + 3 IQR (extreme by the boxplot rule):", sum(sem_subset$car_km > q[2] + 3 * iqr), "\n")
cat("Age range:", range(sem_subset$age), "\n")
n_before <- nrow(sem_subset)
sem_subset <- sem_subset %>% filter(age >= 18, age <= 100)
clean_log <- add_log(clean_log, "Implausible age (< 18 or > 100 years)", n_before, nrow(sem_subset))

print(clean_log, row.names = FALSE)
save_csv(clean_log, "cleaning_log.csv")
n_final <- nrow(sem_subset)
cat("\nAnalysis sample: n =", n_final, "of", nrow(smp), "respondents\n")

if (has_summarytools && interactive()) summarytools::view(summarytools::dfSummary(sem_subset))


### 5) Check assumptions (normality) ---------------------------------------------

# ML estimation assumes multivariate normality (MVN) of the endogenous variables:
# here car km, the two mobility tools and the five ENV indicators.
desc <- psych::describe(sem_subset)
desc_out <- data.frame(variable = rownames(desc), round(desc[, c("n", "mean", "sd", "median", "min", "max", "skew", "kurtosis")], 3))
print(desc_out, row.names = FALSE)
save_csv(desc_out, "descriptives_analysis_sample.csv")

# Thresholds for severe non-normality: |skewness| > 3, |kurtosis| > 10 (Kline)
endo_obs <- c("car_km", "cars", "ga", env_items)
norm_check <- desc_out %>%
  filter(variable %in% endo_obs) %>%
  transmute(variable, skew, kurtosis, severe = abs(skew) > 3 | abs(kurtosis) > 10)
print(norm_check, row.names = FALSE)
cat("Car km: skewness =", round(psych::skew(sem_subset$car_km), 3),
    ", excess kurtosis =", round(psych::kurtosi(sem_subset$car_km), 3), "\n")

# Multivariate normality (Mardia). semTools::mardiaSkew forms an n x n matrix and is
# very slow for n > 5,000; the same statistics are computed here in blocks.
mardia_test <- function(X, block = 500) {
  X <- as.matrix(X); n <- nrow(X); p <- ncol(X)
  Z <- scale(X, center = TRUE, scale = FALSE)
  S <- crossprod(Z) / n                        # ML covariance matrix
  Y <- Z %*% solve(chol(S))                    # y_i' y_j = z_i' S^-1 z_j
  b1 <- 0
  for (s in seq(1, n, by = block)) {
    idx <- s:min(n, s + block - 1)
    b1 <- b1 + sum((Y[idx, , drop = FALSE] %*% t(Y))^3)
  }
  b1 <- b1 / n^2
  b2 <- mean(rowSums(Y^2)^2)
  df <- p * (p + 1) * (p + 2) / 6
  skew_stat <- n * b1 / 6
  kurt_z <- (b2 - p * (p + 2)) / sqrt(8 * p * (p + 2) / n)
  data.frame(statistic = c("Mardia skewness b1p", "Mardia kurtosis b2p"),
             value = round(c(b1, b2), 3),
             expected_under_MVN = c(0, p * (p + 2)),
             test = c(sprintf("chi2(%d) = %.1f", df, skew_stat), sprintf("z = %.2f", kurt_z)),
             p_value = signif(c(pchisq(skew_stat, df, lower.tail = FALSE), 2 * pnorm(-abs(kurt_z))), 3))
}
mardia_vars <- sem_subset %>% dplyr::select(all_of(endo_obs))
mardia_out <- mardia_test(mardia_vars)
print(mardia_out, row.names = FALSE)
save_csv(mardia_out, "mardia_test.csv")
print(tryCatch(semTools::mardiaKurtosis(mardia_vars), error = function(e) conditionMessage(e))) # template check
# The ENV items are 5-point ordinal and GA is binary, so MVN cannot hold exactly.
# We therefore use MLR: ML point estimates with robust (Huber-White) standard
# errors and the Yuan-Bentler scaled chi2 test (and robust RMSEA/CFI).


### 6) CFA of the latent variable ------------------------------------------------

# https://lavaan.ugent.be/tutorial/cfa.html
run_cfa <- function(items) {
  model <- paste0("# definition of latent variables\nENV =~ ", paste(items, collapse = " + "))
  cfa(model, data = sem_subset, estimator = estimator)
}
env_cfa.fit <- run_cfa(env_items)
summary(env_cfa.fit, standardized = TRUE, fit.measures = TRUE, rsquare = TRUE)
cat("CFA converged:", lavInspect(env_cfa.fit, "converged"), "\n")

cfa_loadings <- function(fit) {
  standardizedSolution(fit) %>% filter(op == "=~") %>%
    transmute(indicator = rhs, label = var_labels[rhs], std_loading = round(est.std, 3),
              se = round(se, 3), p = signif(pvalue, 3), r2 = round(est.std^2, 3))
}
loadings_all <- cfa_loadings(env_cfa.fit)
print(loadings_all, row.names = FALSE)

# Drop weak indicators (standardized loading < loading_min), then refit
weak <- loadings_all$indicator[loadings_all$std_loading < loading_min]
env_items_used <- env_items
if (drop_weak_items && length(weak) > 0 && length(weak) <= 2) {
  env_items_used <- setdiff(env_items, weak)
  cat("Dropped from ENV (standardized loading <", loading_min, "):", paste(weak, collapse = ", "), "\n")
  env_cfa.fit <- run_cfa(env_items_used)
  summary(env_cfa.fit, standardized = TRUE, fit.measures = TRUE, rsquare = TRUE)
} else {
  cat("All ENV indicators kept (no standardized loading below", loading_min, ")\n")
}
loadings_final <- cfa_loadings(env_cfa.fit)
save_csv(loadings_all, "cfa_loadings_all_items.csv")
save_csv(loadings_final, "cfa_loadings_final.csv")
cfa_fit <- fit_table(env_cfa.fit)
print(cfa_fit, row.names = FALSE)
save_csv(cfa_fit, "cfa_fit.csv")

# Internal consistency of the latent variable
omega_semtools <- tryCatch(as.numeric(semTools::compRelSEM(env_cfa.fit)), error = function(e) NA) # composite reliability
ave_semtools   <- tryCatch(as.numeric(semTools::AVE(env_cfa.fit)), error = function(e) NA)        # average variance extracted
print(lavInspect(env_cfa.fit, "cor.lv"))   # factor correlation (one factor: 1)
lam <- loadings_final$std_loading
omega_manual <- sum(lam)^2 / (sum(lam)^2 + sum(1 - lam^2))
ave_manual   <- mean(lam^2)
alpha_raw    <- psych::alpha(sem_subset[, env_items_used])$total$raw_alpha
reliability  <- data.frame(measure = c("Composite reliability omega (semTools::compRelSEM)",
                                       "Composite reliability omega (from std. loadings)",
                                       "AVE (semTools::AVE)", "AVE (mean squared std. loading)",
                                       "Cronbach's alpha"),
                           value = round(c(omega_semtools, omega_manual, ave_semtools, ave_manual, alpha_raw), 3),
                           threshold = c(">= 0.70", ">= 0.70", ">= 0.50", ">= 0.50", ">= 0.70"))
print(reliability, row.names = FALSE)
save_csv(reliability, "cfa_reliability.csv")
cat("\nLargest modification indices of the CFA (diagnostic only, nothing is added):\n")
print(head(modindices(env_cfa.fit, sort. = TRUE), 5))


### 7) SEM ------------------------------------------------------------------------

# Reference: https://lavaan.ugent.be/tutorial/sem.html
# Every path gets a label (<equation>_<predictor>) so that indirect and total
# effects can be defined with ":=".
term <- function(eq, preds) paste0(eq, "_", preds, "*", preds, collapse = " + ")
ind_x <- function(v) paste0("cars_", v, "*km_cars + ga_", v, "*km_ga + env_", v,
                            "*(km_ENV + cars_ENV*km_cars + ga_ENV*km_ga)")
car_sem <- paste0(
  "# measurement model\n",
  "ENV =~ ", paste(env_items_used, collapse = " + "), "\n\n",
  "# structural model\n",
  "ENV    ~ ", term("env",  x_vars), "\n",
  "cars   ~ ", term("cars", c(x_vars, "ENV")), "\n",
  "ga     ~ ", term("ga",   c(x_vars, "ENV")), "\n",
  "car_km ~ ", term("km",   c(x_vars, "ENV", "cars", "ga")), "\n\n",
  "# cars and the GA are chosen jointly: residual covariance\n",
  "cars ~~ ga\n\n",
  "# indirect and total effects on car km\n",
  "ind_ENV := cars_ENV*km_cars + ga_ENV*km_ga\n",
  "tot_ENV := km_ENV + ind_ENV\n",
  paste0("ind_", x_vars, " := ", vapply(x_vars, ind_x, ""), "\n", collapse = ""),
  paste0("tot_", x_vars, " := km_", x_vars, " + ind_", x_vars, "\n", collapse = ""))
cat(car_sem)

car_sem.fit <- sem(car_sem, data = sem_subset, estimator = estimator)
summary(car_sem.fit, standardized = TRUE, fit.measures = TRUE, rsquare = TRUE)
cat("SEM converged:", lavInspect(car_sem.fit, "converged"), "\n")

sem_fit <- fit_table(car_sem.fit)
print(sem_fit, row.names = FALSE)
save_csv(sem_fit, "sem_fit.csv")
r2 <- lavInspect(car_sem.fit, "rsquare")
print(round(r2, 3))

cat("\nLargest modification indices of the SEM (diagnostic only, nothing is added):\n")
print(head(modindices(car_sem.fit, sort. = TRUE), 10))


### 8) Results: table and figures ------------------------------------------------

std_sol <- standardizedSolution(car_sem.fit, type = "std.all", level = 0.95)
raw_sol <- parameterEstimates(car_sem.fit)

# (a) Fully standardized regression effects with significance levels
regs <- std_sol %>% filter(op == "~") %>%
  left_join(raw_sol %>% filter(op == "~") %>% dplyr::select(lhs, rhs, b = est, b_se = se), by = c("lhs", "rhs")) %>%
  transmute(dependent = lhs, predictor = rhs, beta_std_all = round(est.std, 3), se_std = round(se, 3),
            ci_lower = round(ci.lower, 3), ci_upper = round(ci.upper, 3), p = signif(pvalue, 3),
            sig = stars(pvalue), b_unstd = round(b, 4), se_unstd = round(b_se, 4))
save_csv(regs, "sem_regressions_std_all.csv")

effects <- std_sol %>% filter(op == ":=") %>%
  transmute(parameter = lhs, beta_std_all = round(est.std, 3), se = round(se, 3), p = signif(pvalue, 3), sig = stars(pvalue))
save_csv(effects, "sem_indirect_total_effects_std_all.csv")
print(effects, row.names = FALSE)

loadings_sem <- std_sol %>% filter(op == "=~") %>%
  transmute(indicator = rhs, label = var_labels[rhs], std_loading = round(est.std, 3), p = signif(pvalue, 3))
covs <- std_sol %>% filter(op == "~~", lhs != rhs, !(lhs %in% x_vars & rhs %in% x_vars)) %>%
  transmute(lhs, rhs, r_std = round(est.std, 3), p = signif(pvalue, 3))
print(loadings_sem, row.names = FALSE); print(covs, row.names = FALSE)
save_csv(loadings_sem, "sem_loadings.csv")

# Wide table for the report: rows = predictors, columns = equations
fmt <- function(b, p) ifelse(is.na(b), "", paste0(formatC(b, format = "f", digits = 3), stars(p)))
pred_order <- c(x_vars, "ENV", "cars", "ga")
dep_order  <- c("ENV", "cars", "ga", "car_km")
wide <- expand.grid(predictor = pred_order, dependent = dep_order, stringsAsFactors = FALSE) %>%
  left_join(regs %>% dplyr::select(dependent, predictor, beta_std_all, p), by = c("dependent", "predictor")) %>%
  mutate(cell = fmt(beta_std_all, p)) %>%
  dplyr::select(predictor, dependent, cell) %>%
  pivot_wider(names_from = dependent, values_from = cell)
tot <- effects %>% filter(grepl("^tot_", parameter)) %>%
  transmute(predictor = sub("^tot_", "", parameter), car_km_total = fmt(beta_std_all, p))
tot <- bind_rows(tot, regs %>% filter(dependent == "car_km", predictor %in% c("cars", "ga")) %>%
                   transmute(predictor, car_km_total = fmt(beta_std_all, p)))
wide <- wide %>% left_join(tot, by = "predictor") %>%
  mutate(predictor = var_labels[predictor]) %>%
  bind_rows(data.frame(predictor = "R2", ENV = sprintf("%.3f", r2["ENV"]), cars = sprintf("%.3f", r2["cars"]),
                       ga = sprintf("%.3f", r2["ga"]), car_km = sprintf("%.3f", r2["car_km"]), car_km_total = ""))
names(wide) <- c("Predictor", "ENV", "Cars in HH", "GA", "Car km (direct)", "Car km (total)")
wide[is.na(wide)] <- ""
cat("\nTable: fully standardized effects (std.all); *** p < 0.001, ** p < 0.01, * p < 0.05\n")
print(as.data.frame(wide), row.names = FALSE)
save_csv(wide, "table_sem_std_all.csv")

# LaTeX version of the table (needs \usepackage{booktabs})
tex_rows <- apply(wide, 1, function(r) paste0(paste(gsub("(\\*+)", "$^{\\1}$", r), collapse = " & "), " \\\\"))
tex_rows <- gsub("%", "\\%", tex_rows, fixed = TRUE)
tex_rows <- gsub("(^|[^0-9])-([0-9])", "\\1$-$\\2", tex_rows)   # minus signs
writeLines(c("\\begin{tabular}{lccccc}", "\\toprule",
             "Predictor & ENV & Cars in HH & GA & Car km (direct) & Car km (total) \\\\", "\\midrule",
             head(tex_rows, -1), "\\midrule", tail(tex_rows, 1), "\\bottomrule", "\\end{tabular}"),
           file.path(out_dir, "table_sem_std_all.tex"))

# ---- Figures: shared drawing helpers ----
# Both diagrams use the same layout: background variables (left), ENV with its
# indicators (top), the two mobility tools (middle) and car km (right).
ink <- "#191919"; ink2 <- "#666666"; c_pos <- "#257de0"; c_neg <- "#ec4647"; c_ns <- "#a8a8a8"
ell_pts <- function(x, y, a, b, n = 120) { t <- seq(0, 2 * pi, length.out = n); data.frame(x = x + a * cos(t), y = y + b * sin(t)) }
border_pt <- function(nd, tx, ty) {          # point on the border of node nd towards (tx, ty)
  dx <- tx - nd$x; dy <- ty - nd$y
  t <- if (nd$shape == "ellipse") 1 / sqrt((dx / (nd$w / 2))^2 + (dy / (nd$h / 2))^2) else
    min(abs((nd$w / 2) / dx), abs((nd$h / 2) / dy))
  c(nd$x + t * dx, nd$y + t * dy)
}
edge_coords <- function(nodes, edges) {     # edges: from, to; optional y0 = start height on the right edge of `from`
  out <- lapply(seq_len(nrow(edges)), function(i) {
    f <- nodes[nodes$id == edges$from[i], ]; t <- nodes[nodes$id == edges$to[i], ]
    if (!is.null(edges$y0) && !is.na(edges$y0[i])) {
      s <- c(f$x + f$w / 2, edges$y0[i]); e <- border_pt(t, s[1], s[2])
    } else {
      s <- border_pt(f, t$x, t$y); e <- border_pt(t, f$x, f$y)
    }
    data.frame(x = s[1], y = s[2], xend = e[1], yend = e[2])
  })
  cbind(edges, do.call(rbind, out))
}
node <- function(id, x, y, w, h, label, shape = "rect", size = 3.1, face = "plain", fill = "white", hjust = 0.5)
  data.frame(id, x, y, w, h, label, shape, size, face, fill, hjust)
layout_nodes <- function(bg_label, env_label, ga_label, cars_label, km_label, items, item_labels = items) {
  k <- length(items)
  rbind(
    node("bg",   1.5, 3.9, 2.8, 4.6, bg_label, size = 2.7),
    node("ENV",  5.4, 7.6, 2.4, 1.1, env_label, shape = "ellipse", size = 3.0, face = "bold"),
    node("ga",   8.0, 5.0, 1.9, 0.8, ga_label, size = 2.9),
    node("cars", 8.0, 2.2, 1.9, 0.8, cars_label, size = 2.9),
    node("km",  11.3, 3.6, 2.2, 1.0, km_label, size = 3.0, face = "bold", fill = "#f9f9f9"),
    do.call(rbind, lapply(seq_len(k), function(i)
      node(paste0("i", i), seq(3.6, 7.2, length.out = k)[i], 9.25, 0.85, 0.45, item_labels[i], size = 2.6))))
}
bg_edges <- data.frame(from = "bg", to = c("ENV", "ga", "cars", "km"), y0 = c(5.9, 4.8, 2.4, 3.6))
core_edges <- data.frame(from = c("ENV", "ENV", "ENV", "ga", "cars"), to = c("ga", "cars", "km", "km", "km"),
                         dep = c("ga", "cars", "car_km", "car_km", "car_km"), pred = c("ENV", "ENV", "ENV", "ga", "cars"),
                         pos = c(0.5, 0.4, 0.42, 0.45, 0.5))
draw_diagram <- function(nodes, bg_e, core_e, ind_e, cov_label) {
  rects <- nodes %>% filter(shape == "rect"); ells <- nodes %>% filter(shape == "ellipse")
  ell_df <- do.call(rbind, lapply(seq_len(nrow(ells)), function(i)
    cbind(ell_pts(ells$x[i], ells$y[i], ells$w[i] / 2, ells$h[i] / 2), id = ells$id[i])))
  ggplot() +
    geom_segment(data = bg_e, aes(x, y, xend = xend, yend = yend), colour = c_ns, linewidth = 0.45, arrow = arrow_head) +
    geom_segment(data = ind_e, aes(x, y, xend = xend, yend = yend), colour = ink2, linewidth = 0.35, arrow = arrow_head) +
    { if (!is.null(ind_e$lab)) geom_label(data = ind_e, aes(x + 0.55 * (xend - x), y + 0.55 * (yend - y), label = lab),
                                          size = 2.4, colour = ink2, fill = "white", label.size = 0,
                                          label.padding = unit(0.3, "mm")) } +
    geom_segment(data = core_e, aes(x, y, xend = xend, yend = yend), colour = core_e$colour,
                 linewidth = core_e$lw, linetype = core_e$lty, arrow = arrow_head) +
    annotate("segment", x = 8.6, y = 4.55, xend = 8.6, yend = 2.65, colour = ink2, linewidth = 0.45, linetype = "22",
             arrow = arrow(length = unit(1.8, "mm"), ends = "both", type = "closed")) +
    annotate("text", x = 8.5, y = 3.15, label = cov_label, size = 2.5, colour = ink2, hjust = 1, lineheight = 0.9) +
    geom_label(data = core_e, aes(x + pos * (xend - x), y + pos * (yend - y), label = label), size = core_e$lsize,
               colour = ink, fill = "white", label.size = 0, label.padding = unit(0.6, "mm")) +
    geom_rect(data = rects, aes(xmin = x - w / 2, xmax = x + w / 2, ymin = y - h / 2, ymax = y + h / 2),
              fill = rects$fill, colour = ink, linewidth = 0.4) +
    geom_polygon(data = ell_df, aes(x, y, group = id), fill = "#eef5fd", colour = ink, linewidth = 0.5) +
    geom_text(data = nodes, aes(x, y, label = label), size = nodes$size, colour = ink,
              lineheight = 0.92, fontface = nodes$face, hjust = nodes$hjust) +
    coord_equal(xlim = c(0, 12.6), ylim = c(1.2, 9.6), expand = FALSE, clip = "off") +
    theme_void() +
    theme(plot.background = element_rect(fill = "white", colour = NA),
          plot.title = element_text(colour = ink, size = 11, face = "bold"),
          plot.subtitle = element_text(colour = ink2, size = 8.5),
          plot.caption = element_text(colour = ink2, size = 7.5, hjust = 0),
          plot.title.position = "plot", plot.caption.position = "plot",
          plot.margin = margin(6, 6, 6, 6))
}
arrow_head <- arrow(length = unit(2.2, "mm"), type = "closed")

# ---- Figure 4.1: conceptual model with expected signs ----
# Signs in brackets: expected direct association with car km (net of the other variables)
bg_conc <- paste(c("SOCIODEMOGRAPHICS", "Age (-)", "Female (-)", "University degree (?)", "Employed (+)",
                   "Household income (+)", "Children in household (+)", "",
                   "RESIDENTIAL LOCATION", "Owns single-family house (+)",
                   if (use_cs_local) "Car-sharing near home (-)"), collapse = "\n")
nodes_c <- layout_nodes(bg_conc, "Environmental\nconcern (ENV)", "GA travelcard", "Cars in household",
                        "Car km\nper year", env_items)
core_c <- edge_coords(nodes_c, core_edges) %>%
  mutate(label = c("+", "-", "-", "-", "+"), colour = ink, lw = 0.8, lty = "solid", lsize = 5)
p_conc <- draw_diagram(nodes_c, edge_coords(nodes_c, bg_edges), core_c,
                       edge_coords(nodes_c, data.frame(from = "ENV", to = paste0("i", seq_along(env_items)))),
                       "joint\nchoice\n(cov.)") +
  labs(title = "Conceptual model of the yearly car kilometres",
       subtitle = "Black arrows: expected sign of the core paths. Grey arrows: each background variable is linked to the target.",
       caption = paste0("Signs in brackets: expected direct association with car km. Dashed: residual covariance of the ",
                        "two mobility tools.\nAnalysis population: driving licence holders. ENV: latent, measured by the ",
                        "five environmental attitude items of question w4_q68 (env1 to env5)."))
ggsave(file.path(out_dir, "fig_4_1_conceptual_model.png"), p_conc, width = 9, height = 7.2, dpi = 300, bg = "white")

# ---- Figure 4.2: estimated SEM (std.all) ----
get_b <- function(dep, pred) regs[regs$dependent == dep & regs$predictor == pred, ]
nodes_r <- layout_nodes(
  paste(c("BACKGROUND", "VARIABLES", "(see panel b)", "", "Age", "Female", "University degree", "Employed",
          "Household income", "Children in household", "Single-family house", if (use_cs_local) "Car-sharing near home"),
        collapse = "\n"),
  paste0("ENV\nR\u00b2 = ", sprintf("%.2f", r2["ENV"])),
  paste0("GA travelcard\nR\u00b2 = ", sprintf("%.2f", r2["ga"])),
  paste0("Cars in household\nR\u00b2 = ", sprintf("%.2f", r2["cars"])),
  paste0("Car km per year\nR\u00b2 = ", sprintf("%.2f", r2["car_km"])),
  env_items_used)
core_r <- edge_coords(nodes_r, core_edges)
core_r$b <- mapply(function(d, p) get_b(d, p)$beta_std_all, core_r$dep, core_r$pred)
core_r$p <- mapply(function(d, p) get_b(d, p)$p, core_r$dep, core_r$pred)
core_r <- core_r %>%
  mutate(colour = ifelse(p >= 0.05, c_ns, ifelse(b > 0, c_pos, c_neg)),
         lty = ifelse(p >= 0.05, "22", "solid"), lw = 0.4 + 3 * abs(b), lsize = 3.0,
         label = paste0(formatC(b, format = "f", digits = 2), stars(p)))
cov_cg <- covs %>% filter((lhs == "cars" & rhs == "ga") | (lhs == "ga" & rhs == "cars"))
ind_r <- edge_coords(nodes_r, data.frame(from = "ENV", to = paste0("i", seq_along(env_items_used)))) %>%
  mutate(lab = sprintf("%.2f", loadings_sem$std_loading[match(env_items_used, loadings_sem$indicator)]))
p_res <- draw_diagram(nodes_r, edge_coords(nodes_r, bg_edges), core_r, ind_r,
                      if (nrow(cov_cg) > 0) paste0("r =\n", formatC(cov_cg$r_std[1], format = "f", digits = 2),
                                                   stars(cov_cg$p[1])) else "") +
  labs(title = "(a) Paths of ENV and the mobility tools (fully standardized, std.all)",
       subtitle = "Blue: positive, red: negative, grey dashed: not significant (p >= 0.05). Line width ~ |beta|.\n*** p < 0.001, ** p < 0.01, * p < 0.05",
       caption = "Numbers on the ENV items: standardized loadings. Dashed double arrow: residual correlation r of the two mobility tools.")

# Panel (b): effects of the background variables on each endogenous variable
dep_lab <- c(ENV = "ENV", ga = "GA travelcard", cars = "Cars in household", car_km = "Car km per year")
eff_bg <- regs %>% filter(predictor %in% x_vars) %>%
  mutate(dep_f = factor(dep_lab[dependent], levels = dep_lab),
         pred_f = factor(var_labels[predictor], levels = rev(var_labels[x_vars])),
         level = sig_level(p))
p_eff <- ggplot(eff_bg, aes(beta_std_all, pred_f)) +
  geom_vline(xintercept = 0, colour = "#c2c2c2", linewidth = 0.4) +
  geom_errorbarh(aes(xmin = ci_lower, xmax = ci_upper), height = 0, colour = ink2, linewidth = 0.4) +
  geom_point(aes(fill = level), shape = 21, size = 2.6, colour = ink, stroke = 0.4) +
  geom_text(aes(label = sig), nudge_y = 0.33, size = 2.6, colour = ink) +
  facet_wrap(~dep_f, nrow = 1) +
  scale_fill_manual(values = c("p < 0.001" = "#0e3d7e", "p < 0.01" = "#2370cd", "p < 0.05" = "#84b9f3",
                               "not significant" = "white"), drop = FALSE, name = NULL) +
  labs(x = "Standardized effect (std.all) with 95% confidence interval", y = NULL,
       title = "(b) Paths from the background variables") +
  theme_minimal(base_size = 9) +
  theme(panel.grid.minor = element_blank(), panel.grid.major.y = element_blank(),
        panel.grid.major.x = element_line(colour = "#e7e7e7", linewidth = 0.3),
        axis.text = element_text(colour = ink2), axis.title = element_text(colour = ink2),
        strip.text = element_text(colour = ink, face = "bold"),
        plot.title = element_text(colour = ink, size = 11, face = "bold"), plot.title.position = "plot",
        legend.position = "bottom", plot.background = element_rect(fill = "white", colour = NA))
fig_res <- wrap_elements(full = p_res) / p_eff + plot_layout(heights = c(6.9, 4.4))
ggsave(file.path(out_dir, "fig_4_2_sem_results.png"), fig_res, width = 9, height = 11.3, dpi = 300, bg = "white")
ggsave(file.path(out_dir, "fig_4_2a_sem_core_paths.png"), p_res, width = 9, height = 7.2, dpi = 300, bg = "white")
ggsave(file.path(out_dir, "fig_4_2b_sem_background_paths.png"), p_eff, width = 9, height = 4.4, dpi = 300, bg = "white")


### 9) Robustness checks -----------------------------------------------------------

if (run_robustness) {
  key <- function(fit, spec) {
    standardizedSolution(fit) %>% filter(op %in% c("~", "=~")) %>%
      transmute(lhs, op, rhs, spec = spec, value = paste0(formatC(est.std, format = "f", digits = 3), stars(pvalue)))
  }
  rob <- list(key(car_sem.fit, "MLR (main)"))
  
  # (a) ENV items treated as ordinal and GA as binary: WLSMV (polychoric/probit).
  #     Effects on GA are then on the scale of the latent propensity behind GA.
  fit_wlsmv <- tryCatch(sem(car_sem, data = sem_subset, estimator = "WLSMV", ordered = c(env_items_used, "ga")),
                        error = function(e) { message("WLSMV failed: ", conditionMessage(e)); NULL })
  if (!is.null(fit_wlsmv)) {
    rob[[length(rob) + 1]] <- key(fit_wlsmv, "WLSMV ordinal")
    print(fit_table(fit_wlsmv) %>% filter(measure %in% c("chisq.scaled", "df.scaled", "rmsea.robust", "cfi.robust", "srmr",
                                                         "rmsea.scaled", "cfi.scaled")), row.names = FALSE)
  }
  
  # (b) survey weights of the SMP (pseudo-ML with robust standard errors)
  if (use_weight) {
    lic$w4_weight_num <- valid(lic$w4_weight)
    sub_w <- lic %>% dplyr::select(all_of(c("age", model_vars, "w4_weight_num"))) %>%
      filter(complete.cases(.), age >= 18, age <= 100)
    fit_w <- tryCatch(sem(car_sem, data = sub_w, estimator = "MLR", sampling.weights = "w4_weight_num"),
                      error = function(e) { message("Weighted SEM failed: ", conditionMessage(e)); NULL })
    if (!is.null(fit_w)) rob[[length(rob) + 1]] <- key(fit_w, "MLR weighted")
  }
  robustness <- bind_rows(rob) %>%
    pivot_wider(names_from = spec, values_from = value) %>%
    mutate(lhs = factor(lhs, levels = c("ENV", "cars", "ga", "car_km"))) %>% arrange(op, lhs)
  print(as.data.frame(robustness), row.names = FALSE)
  save_csv(robustness, "robustness_std_all.csv")
}


### 10) Numbers for the report -----------------------------------------------------

fm <- fitMeasures(car_sem.fit)
g <- function(n) if (n %in% names(fm)) unname(fm[n]) else NA
cat("\n================ SUMMARY FOR THE REPORT ================\n")
cat("lavaan", as.character(packageVersion("lavaan")), "| estimator", estimator, "\n")
cat("Sample: n =", n_final, "of", nrow(smp), "respondents\n")
cat("ENV indicators used:", paste(env_items_used, collapse = ", "), "\n")
cat(sprintf("CFA: scaled chi2(%d) = %.1f, p = %.3g; robust RMSEA = %.3f; robust CFI = %.3f; SRMR = %.3f\n",
            as.integer(fitMeasures(env_cfa.fit, "df")), fitMeasures(env_cfa.fit, "chisq.scaled"),
            fitMeasures(env_cfa.fit, "pvalue.scaled"),
            if ("rmsea.robust" %in% names(fitMeasures(env_cfa.fit))) fitMeasures(env_cfa.fit, "rmsea.robust") else NA,
            if ("cfi.robust" %in% names(fitMeasures(env_cfa.fit))) fitMeasures(env_cfa.fit, "cfi.robust") else NA,
            fitMeasures(env_cfa.fit, "srmr")))
cat(sprintf("Reliability: omega = %.3f, AVE = %.3f, alpha = %.3f\n", omega_manual, ave_manual, alpha_raw))
cat(sprintf("SEM: chi2(%d) = %.1f (ML), scaled chi2 = %.1f, scaling factor = %.3f, p = %.3g\n",
            as.integer(g("df")), g("chisq"), g("chisq.scaled"), g("chisq.scaling.factor"), g("pvalue.scaled")))
cat(sprintf("     robust RMSEA = %.3f [%.3f, %.3f]; robust CFI = %.3f; robust TLI = %.3f; SRMR = %.3f\n",
            g("rmsea.robust"), g("rmsea.ci.lower.robust"), g("rmsea.ci.upper.robust"),
            g("cfi.robust"), g("tli.robust"), g("srmr")))
cat("R2:", paste(names(r2), sprintf("%.3f", r2), collapse = "; "), "\n")
cat("Outputs written to:", out_dir, "\n")