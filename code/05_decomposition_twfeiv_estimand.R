# remove
rm(list = ls())
# load
library(magrittr)
library(ggplot2)

# decompose the TWFEIV estimand (figure 3)
# note: we decompose the TWFEIV estimand (not estimator)
# we estimate CACRTs, bias terms, and their corresponding weights in the TWFEIV estimand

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
for (year in 1947:1965) {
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

# calculate DID in the reduced form
DID_reduced_form <- data.frame()
for (year in 1947:1965){
 DID_reduced_form <- dplyr::bind_rows(
    DID_reduced_form,
    data.frame(
      DID_learn = (
        mean_data %>% dplyr::filter(yearat14 == year, nireland == 0) %>% dplyr::pull(mean_learn) -
        mean_data %>% dplyr::filter(yearat14 == 1946, nireland == 0) %>% dplyr::pull(mean_learn) -
        mean_data %>% dplyr::filter(yearat14 == year, nireland == 1) %>% dplyr::pull(mean_learn) +
        mean_data %>% dplyr::filter(yearat14 == 1946, nireland == 1) %>% dplyr::pull(mean_learn)
      ),
      yearat14 = year
    )
  )
}

# calculate CACRT in the reduced form
CACRT <- data.frame()
for (year in 1947:1965){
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
  CACRT <- dplyr::bind_rows(CACRT, data.frame(
    Wald_DID = DID_learn / DID_agelfted,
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
data<- data %>% 
  dplyr::mutate(residuals = residuals(regression_twfe))
residuals <- data %>%
  dplyr::group_by(yearat14, nireland) %>%
  dplyr::summarize(mean_residuals = mean(residuals)) %>%
  dplyr::filter(nireland == 0 & yearat14 >= 1947) %>%
  dplyr::select(yearat14, mean_residuals)


# calculate relative sample share
total_sample_size <- nrow(data)

sample_sizes <- data %>%
  dplyr::group_by(yearat14, nireland) %>%
  dplyr::summarize(sample_size = dplyr::n()) %>%
  dplyr::mutate(relative_sample_size = sample_size / total_sample_size) %>%
  dplyr::filter(nireland == 0 & yearat14 >= 1947) %>%
  dplyr::select(yearat14, relative_sample_size)

# calculate weights
weight <- data.frame()
for (year in 1947:1965){
  weight <- dplyr::bind_rows(
    weight,
    data.frame(
      weight_numerator = as.numeric(
        residuals[residuals$yearat14 == year, "mean_residuals"]*
        sample_sizes[sample_sizes$yearat14 == year, "relative_sample_size"]*
        DID_first_stage[DID_first_stage$yearat14 == year, "DID_agelfted"]
      ),
    yearat14 = year
    )
  )
}
total_weight <- sum(weight$weight_numerator)
weight <- weight %>% 
  dplyr::mutate(relative_weight = weight_numerator / total_weight)

# plot the weights and the corresponding Wald-DID estimates
plot_data <- dplyr::left_join(CACRT, weight, by = "yearat14")
plot_data <- plot_data %>% 
  dplyr::mutate(group = ifelse(yearat14 <= 1956, 1, 0))

plot_decomposition <- ggplot(plot_data, aes(x = relative_weight, y = Wald_DID)) +
  geom_point(aes(color = factor(group), shape = factor(group)), size = 7) +
  scale_shape_manual(values = c("0" = 17, "1" = 15), labels = c("Bias term", "CACRT")) +
  scale_color_manual(values = c("0" = "#2b8cbe", "1" = "#fec44f"), labels = c("Bias term", "CACRT")) +
  labs(
    x = "Weight",
    y = "Estimate",
    color = "",
    shape = ""
  ) +
  theme_minimal(base_size = 28) +  
  theme(
    legend.position = "bottom",
    legend.box = "horizontal",
    axis.line = element_line(color = "black", size = 0.5),
    axis.ticks = element_line(color = "black"),
    panel.border = element_blank(),
    panel.grid.major.x = element_blank(),  
    panel.grid.minor.x = element_blank(),  
    panel.grid.major.y = element_line(color = "gray85", size = 0.5),  
    panel.grid.minor.y = element_blank()
  ) +
  expand_limits(y = c(min(plot_data$Wald_DID) * 2, NA)) +  
  geom_hline(yintercept = 0, color = "gray70") +  
  geom_vline(xintercept = 0, color = "gray70")  

plot_decomposition

ggsave(
  filename = here::here("figure","decomposition_twfeiv_estimand.jpg"),
  plot = plot_decomposition,
  width = 12, height = 12
)






