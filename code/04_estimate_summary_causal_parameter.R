# remove
rm(list = ls())
# load
library(magrittr)
library(ggplot2)

# estimate the summary causal parameter \theta

# set the data set
data <- 
  haven::read_dta(
    file = here::here("output/data.dta")
  )

# create dummy variable that takes one if yearat14 == 1946
data$yearat14_1946 <- ifelse(data$yearat14 == 1946, 1, 0)

data<- data %>%  
  dplyr::select(yearat14, agelfted, learn, drop15, nireland, yearat14_1946)

# estimate each CACRT
CACRT <- data.frame()
for (year in 1947:1956){
  regression_data <- data %>%
    dplyr::filter(yearat14 == 1946 | yearat14 == year) 
  
  CACRT_result <- estimatr::iv_robust(learn ~ yearat14_1946 + nireland + agelfted| yearat14_1946 + nireland + drop15, data = regression_data)

  CACRT <- dplyr::bind_rows(
    CACRT,
    data.frame(
      yearat14 = year,
      estimate_CACRT = coef(CACRT_result)["agelfted"]
    )
  )
}
CACRT_1936_1946 <- data.frame(yearat14 = 1936:1946, estimate_CACRT = 0)
CACRT_1957_1965 <- data.frame(yearat14 = 1957:1965, estimate_CACRT = 0)
CACRT <- rbind(CACRT, CACRT_1936_1946, CACRT_1957_1965)

# estimate CAET in the first stage
CAET <- data.frame()
for (year in 1947:1956) {
  regression_data <- data %>%
    dplyr::filter(yearat14 == 1946 | yearat14 == year)

  CAET_result <- estimatr::lm_robust(agelfted ~ yearat14_1946 + nireland + drop15, data = regression_data)

  CAET <- dplyr::bind_rows(
    CAET,
    data.frame(
      yearat14 = year,
      estimate_CAET = coef(CAET_result)["drop15"]
    )
  )
}
CAET_1936_1946 <- data.frame(yearat14 = 1936:1946, estimate_CAET = 0)
CAET_1957_1965 <- data.frame(yearat14 = 1957:1965, estimate_CAET = 0)
CAET <- rbind(CAET, CAET_1936_1946, CAET_1957_1965)

# calculate the standard error for \theta

# calculate the influence function for theta except for yearat14 == 1946
# create the CAET_weight assigned to \psi in supplemental document
estimate_CAET_sum <- sum(CAET$estimate_CAET)
CAET <- CAET %>%
  dplyr::mutate(CAET_weight = ifelse(yearat14 >= 1947, estimate_CAET/estimate_CAET_sum, 0)) %>%
  dplyr::mutate(estimate_CAET_sum = estimate_CAET_sum) %>%
  dplyr::select(yearat14, estimate_CAET, CAET_weight, estimate_CAET_sum)

data <- data %>%
  dplyr::left_join(CAET, by = "yearat14") %>%
  dplyr::left_join(CACRT, by = "yearat14")

# calculate the influence function for CACRT (\psi in supplemental document)
data <- data %>%
  dplyr::group_by(yearat14, nireland) %>%
  dplyr::mutate(samplesize = dplyr::n()) %>%
  dplyr::ungroup()
total_sample_size <- nrow(data)
data <- data %>%
  dplyr::mutate(weight = samplesize/total_sample_size)
data <- data %>%
  dplyr::group_by(yearat14, nireland) %>%
  dplyr::mutate(mean_agelfted = mean(agelfted),
         mean_learn = mean(learn)) %>%
  dplyr::ungroup() 
data <- data %>% 
  dplyr::mutate(influence_function_CACRT = ifelse(estimate_CAET == 0, 0, (1/estimate_CAET)*((learn-estimate_CACRT*agelfted-(mean_learn-estimate_CACRT*mean_agelfted))/weight)))

# calculate the influence function for the weight (\Delta in supplemental document)
data <- data %>% 
  dplyr::mutate(influence_function_weight = ((1-CAET_weight)*((agelfted-mean_agelfted)/weight))/estimate_CAET_sum)

# calculate the influence function for theta except for yearat14 == 1946
data <- data %>% 
  dplyr::mutate(influence_function_theta = CAET_weight*influence_function_CACRT + influence_function_weight*estimate_CACRT)

data_influence_function_theta_except_for_1946 <- data %>%
  dplyr::filter(yearat14 != 1946) %>%
  dplyr::select(yearat14, influence_function_theta)

# calculate the influence function for theta at yearat14 == 1946
# calculate the influence function for the weight (\Delta for each t in supplemental document)
data_yearat14_1946 <- data %>% 
  dplyr::filter(yearat14 == 1946)

# note: e in supplemental document is constant over time (from yearat14 == 1947 to yearat14 == 1956)
for (year in 1947:1956) {
  data_yearat14_1946 <- data_yearat14_1946 %>%
    dplyr::mutate(!!sym(paste0("Delta_", year)) :=
             ((agelfted - mean_agelfted) / weight) * (1 - CAET$CAET_weight[CAET$yearat14 == year] * 10) / estimate_CAET_sum)
}

# calculate the influence function for CACRT (\psi for each t in supplemental document)
for (year in 1947:1956) {
  data_yearat14_1946 <- data_yearat14_1946 %>%
    dplyr::mutate(!!sym(paste0("psi_", year)) :=
             (1/CAET$estimate_CAET[CAET$yearat14 == year])*((learn-CACRT$estimate_CACRT[CACRT$yearat14==year]*agelfted-(mean_learn-CACRT$estimate_CACRT[CACRT$yearat14==year]*mean_agelfted))/weight))
}

# calculate \phi in supplemental document
for (year in 1947:1956) {
  data_yearat14_1946 <- data_yearat14_1946 %>%
    dplyr::mutate(!!sym(paste0("phi_", year)) :=
             CAET$CAET_weight[CAET$yearat14==year]*data_yearat14_1946[[paste0("psi_", year)]]+data_yearat14_1946[[paste0("Delta_", year)]]*CACRT$estimate_CACRT[CACRT$yearat14==year])}

# calculate influence function for theta at yearat14 == 1946
data_yearat14_1946 <- data_yearat14_1946 %>%
  dplyr::mutate(influence_function_theta = rowSums(dplyr::select(., starts_with("phi_"))))
data_influence_function_theta_1946 <- data_yearat14_1946 %>% 
  dplyr::select(yearat14, influence_function_theta)

# combine data_influence_function__theta_except_for_1946 with data_influence_function_theta_1946
data_influence_function_theta <- dplyr::bind_rows(data_influence_function_theta_except_for_1946, data_influence_function_theta_1946)

# calculate the standard error for the summary causal parameter \theta
variance_theta <- mean(data_influence_function_theta$influence_function_theta^2, na.rm = TRUE)
sqrt_sample_size <- sqrt(total_sample_size)

SE_theta <- sqrt(variance_theta)/sqrt_sample_size

# estimate \theta
estimate_theta_data <- dplyr::inner_join(CAET, CACRT, by = "yearat14")
theta <- weighted.mean(estimate_theta_data$estimate_CACRT, w = estimate_theta_data$CAET_weight)
lower_CI_theta = theta - 1.96*SE_theta
upper_CI_theta = theta + 1.96*SE_theta









