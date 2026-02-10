# remove
rm(list = ls())

# load 
library(magrittr)
library(dplyr)
library(haven)
library(here)
library(estimatr)
library(AER)

# Young (2024) stability checks

# set the data set
data <-
  haven::read_dta(
    file = here::here("output/data.dta")
  )

# create cohort dummies
for (year in 1937:1965) {
  dummy_variable_name <- paste0("yearat14_", year)
  data[, dummy_variable_name] <- ifelse(data$yearat14 == year, 1, 0)
}
yearat14_dummy_variables <- grep("^yearat14_", names(data), value = TRUE)

data <- data %>%
  dplyr::select(
    yearat14, agelfted, drop15, learn, nireland,
    all_of(yearat14_dummy_variables)
  )

# baseline TWFEIV estimate
formula_text <- paste(
  "learn ~ agelfted +",
  paste(yearat14_dummy_variables, collapse = "+"),
  "+ nireland |",
  paste(yearat14_dummy_variables, collapse = "+"),
  "+ nireland + drop15"
)

TWFEIV <- estimatr::iv_robust(
  as.formula(formula_text),
  data = data
)

summary(TWFEIV)

# Young (2024) stability checks
set.seed(123)
B <- 200

# (1) column-order shuffle test (IV regression)
beta_hat <- numeric(B)

for (b in 1:B) {
  shuffled_dummies <- sample(yearat14_dummy_variables)
  fml <- paste(
    "learn ~ agelfted +",
    paste(shuffled_dummies, collapse = "+"),
    "+ nireland |",
    paste(shuffled_dummies, collapse = "+"),
    "+ nireland + drop15"
  )
  est <- estimatr::iv_robust(as.formula(fml), data = data)
  beta_hat[b] <- coef(est)["agelfted"]
}

summary(beta_hat)
range(beta_hat)
sd(beta_hat)

# (2) column-order shuffle test (1st stage)
fs_coef_col <- numeric(B)

for (b in 1:B) {
  shuffled_dummies <- sample(yearat14_dummy_variables)
  fml_fs <- paste(
    "agelfted ~",
    paste(shuffled_dummies, collapse = "+"),
    "+ nireland + drop15"
  )
  fs <- lm(as.formula(fml_fs), data = data)
  fs_coef_col[b] <- coef(fs)["drop15"]
}

range(fs_coef_col)
sd(fs_coef_col)

# (3) row-order shuffle test (IV regression)
beta_row <- numeric(B)

for (b in 1:B) {
  idx <- sample.int(nrow(data))
  est <- estimatr::iv_robust(
    as.formula(formula_text),
    data = data[idx, , drop = FALSE]
  )
  beta_row[b] <- coef(est)["agelfted"]
}

summary(beta_row)
range(beta_row)
sd(beta_row)

# (4) row-order shuffle test (1st stage) 
fs_coef_row <- numeric(B)

for (b in 1:B) {
  idx <- sample.int(nrow(data))
  fs <- lm(
    as.formula(paste(
      "agelfted ~",
      paste(yearat14_dummy_variables, collapse = "+"),
      "+ nireland + drop15"
    )),
    data = data[idx, , drop = FALSE]
  )
  fs_coef_row[b] <- coef(fs)["drop15"]
}

range(fs_coef_row)
sd(fs_coef_row)

# (5) R-squared max diagnostic among cohort dummies
R2_vals <- numeric(length(yearat14_dummy_variables))
names(R2_vals) <- yearat14_dummy_variables

for (j in seq_along(yearat14_dummy_variables)) {
  yj <- yearat14_dummy_variables[j]
  xj <- setdiff(yearat14_dummy_variables, yj)
  fml <- as.formula(paste(yj, "~", paste(xj, collapse = "+")))
  R2_vals[j] <- summary(lm(fml, data = data))$r.squared
}

max(R2_vals)

# (6) cross-package sensitivity check: AER::ivreg
fml_ivreg <- as.formula(paste0(
  "learn ~ agelfted + ",
  paste(yearat14_dummy_variables, collapse = " + "),
  " + nireland | ",
  paste(yearat14_dummy_variables, collapse = " + "),
  " + nireland + drop15"
))

est_ivreg <- AER::ivreg(fml_ivreg, data = data)

coef(est_ivreg)["agelfted"]
summary(est_ivreg)$coefficients["agelfted", ]
