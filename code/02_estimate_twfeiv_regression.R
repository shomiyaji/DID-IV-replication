# remove
rm(list = ls())
# load
library(magrittr)
library(AER)

# TWFEIV regression in oreopolous (2006)
# set the data set
data <- 
  haven::read_dta(
    file = here::here("output/data.dta")
  )

# create cohort dummies
for (year in 1937:1965) {
  dummy_variable_name <- paste("yearat14_", year, sep = "")
  data[, dummy_variable_name] <- ifelse(data$yearat14 == year, 1, 0)
}
yearat14_dummy_variables <- grep("^yearat14_", names(data), value = TRUE)

data <- data %>%  
  dplyr::select(yearat14, agelfted, drop15, learn, nireland, all_of(yearat14_dummy_variables))

# simple TWFEIV regression
formula_text <- paste("learn ~ agelfted +", paste(yearat14_dummy_variables, collapse = "+"), "+ nireland", "|", paste(yearat14_dummy_variables, collapse = "+"), "+ nireland + drop15")

TWFEIV <- estimatr::iv_robust(as.formula(paste(formula_text)), data = data)

summary(TWFEIV)