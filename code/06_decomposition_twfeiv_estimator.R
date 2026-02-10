# remove
rm(list = ls())
# load
library(magrittr)
library(ggplot2)

# decompose the TWFEIV estimator

# set the data set
data <- 
  haven::read_dta(
    file = here::here("output/data.dta")
  )

# create mean data
mean_data <- data %>%
  dplyr::group_by(yearat14, nireland) %>%
  dplyr::summarize(mean_agelfted = mean(agelfted),
                   mean_learn = mean(learn))

# calculate DID in the first stage
DID_first_stage <- data.frame()
for (year in 1936:1965) {
  DID_first_stage <- dplyr::bind_rows(
    DID_first_stage,
    data.frame(
      DID_agelfted = (
        mean_data %>% dplyr::filter(yearat14 == year, nireland == 0) %>% dplyr::pull(mean_agelfted) -
        mean_data %>% dplyr::filter(yearat14 == 1946, nireland == 0) %>% dplyr::pull(mean_agelfted) -
        mean_data %>% dplyr::filter(yearat14 == year, nireland == 1) %>% dplyr::pull(mean_agelfted) +
        mean_data %>% dplyr::filter(yearat14 == 1946, nireland == 1) %>% dplyr::pull(mean_agelfted)
      ),
      yearat14 = year
    )
  )
}

# calculate Wald-DID
Wald_DID <- data.frame()
for (year in 1936:1965){
  DID_agelfted = (
      mean_data %>% dplyr::filter(yearat14 == year, nireland == 0) %>% dplyr::pull(mean_agelfted) -
      mean_data %>% dplyr::filter(yearat14 == 1946, nireland == 0) %>% dplyr::pull(mean_agelfted) -
      mean_data %>% dplyr::filter(yearat14 == year, nireland == 1) %>% dplyr::pull(mean_agelfted) +
      mean_data %>% dplyr::filter(yearat14 == 1946, nireland == 1) %>% dplyr::pull(mean_agelfted)
  )
  DID_learn = (
      mean_data %>% dplyr::filter(yearat14 == year, nireland == 0) %>% dplyr::pull(mean_learn) -
      mean_data %>% dplyr::filter(yearat14 == 1946, nireland == 0) %>% dplyr::pull(mean_learn) -
      mean_data %>% dplyr::filter(yearat14 == year, nireland == 1) %>% dplyr::pull(mean_learn) +
      mean_data %>% dplyr::filter(yearat14 == 1946, nireland == 1) %>% dplyr::pull(mean_learn)
  )
  Wald_DID <- dplyr::bind_rows(Wald_DID, data.frame(
    Wald_DID_estimate = DID_learn / DID_agelfted,
    yearat14 = year
  ))
}

# create cohort dummy 
for (year in 1937:1965) {
  dummy_variable_name <- paste("yearat14_", year, sep = "")
  data[, dummy_variable_name] <- ifelse(data$yearat14 == year, 1, 0)
}

# regression from the instrument on cohort and north ireland fixed effects
regression_data <- data %>% 
  dplyr::select(starts_with("yearat14_"), nireland, drop15)
regression_twfe <- lm(drop15 ~ ., data = regression_data)

# calculate residuals
data <- data %>% 
  dplyr::mutate(residuals = residuals(regression_twfe))
residuals <- data %>%
  dplyr::group_by(yearat14, nireland) %>%
  dplyr::summarize(mean_residuals = mean(residuals)) %>%
  dplyr::filter(nireland == 0) %>%
  dplyr::select(yearat14, mean_residuals)

# calculate sample size by cohort and region
sample_sizes <- data %>%
  dplyr::group_by(yearat14, nireland) %>%
  dplyr::summarize(sample_size = dplyr::n()) %>%
  dplyr::filter(nireland == 0) %>%
  dplyr::select(yearat14, sample_size)

# calculate weights
weight <- data.frame()
for (year in 1936:1965){
  weight <- dplyr::bind_rows(
    weight,
    data.frame(
      weight_numerator = as.numeric(
          residuals[residuals$yearat14 == year, "mean_residuals"]*
          sample_sizes[sample_sizes$yearat14 == year, "sample_size"]*
          DID_first_stage[DID_first_stage$yearat14 == year, "DID_agelfted"]
      ),
      yearat14 = year
    )
  )
}
total_weight <- sum(weight$weight_numerator)
weight <- weight %>% 
  dplyr::mutate(relative_weight = weight_numerator / total_weight)

# confirm that the sum of the products between the Wald-DID estimate and its corresponding weight equals to the TWFEIV estimate
combined_data <- dplyr::left_join(Wald_DID, weight, by = "yearat14")

decomposition_result <- combined_data %>%
  dplyr::summarise(product_Wald_DID_weight = sum(Wald_DID_estimate * relative_weight, na.rm = TRUE)) %>%
  dplyr::pull(product_Wald_DID_weight)

print(decomposition_result)
