# remove
rm(list = ls())
# load
library(magrittr)
library(ggplot2)

# stacked two stage least square regression

# set the data set
data <- 
  haven::read_dta(
    file = here::here("output/data.dta")
  )

# create cohort dummies 
for (year in 1936:1965) {
  dummy_variable_name <- paste("yearat14_", year, sep = "")
  data[, dummy_variable_name] <- ifelse(data$yearat14 == year, 1, 0)
}
dummynames <- grep("^yearat14_", names(data), value = TRUE)

data<- data %>%  
  dplyr::select(yearat14, agelfted, learn, drop15, nireland, all_of(dummynames))

# calculate the average of agelfted and learn by yearat14 and nireland
data <- data %>%
  dplyr::group_by(yearat14, nireland) %>%
  dplyr::mutate(mean_agelfted = mean(agelfted),
         mean_learn = mean(learn)) %>%
  dplyr::ungroup() 

# calculate the sample share by yearat14 and nireland
data <- data %>%
  dplyr::group_by(yearat14, nireland) %>%
  dplyr::mutate(samplesize = dplyr::n()) %>%
  dplyr::ungroup()
total_sample_size <- nrow(data)
data <- data %>%
  dplyr::mutate(sample_share = samplesize / total_sample_size)

# stacked two stage least square regression 
# estimate each CACRT
CACRT <- data.frame()
for (year in 1947:1956){
  regression_data <- data %>%
    dplyr::filter(yearat14 == 1946 | yearat14 == year) 
  
  STS <- estimatr::iv_robust(learn ~ yearat14_1946 + nireland + agelfted| yearat14_1946 + nireland + drop15, data = regression_data)
  DID_first_stage <- estimatr::lm_robust(agelfted ~ yearat14_1946 + nireland + drop15, data = regression_data)
  estimate_STS <- coef(STS)["agelfted"]
  estimate_DID_first_stage <- coef(DID_first_stage)["drop15"]

# calculate the influence function for each CACRT
# the value of influence function is equal to 0 if (yearat14 \neq 1946) and (yearat14 \neq year)
  influence_function_var_name <- paste("influence_", year, sep = "") 
  data <- data %>% 
    dplyr::mutate(
      !!sym(influence_function_var_name) := ifelse(yearat14 != 1946 & yearat14 != year, 0, (1 / estimate_DID_first_stage) * ((learn - estimate_STS * agelfted - (mean_learn - estimate_STS * mean_agelfted)) / sample_share))
    )
 
  influence_squared_mean <- mean(data[[influence_function_var_name]]^2)
  sqrt_total_sample_size <- sqrt(total_sample_size)
  CACRT_SE <- sqrt(influence_squared_mean)/sqrt_total_sample_size
  
  STS_result <- data.frame(
    yearat14 = year,
    Estimate_CACRT = estimate_STS,
    Lower_CI_CACRT = estimate_STS - 1.96*(CACRT_SE),
    Upper_CI_CACRT = estimate_STS + 1.96*(CACRT_SE)
  )
  CACRT <- dplyr::bind_rows(CACRT, STS_result)
}

# plot CACRTs
CACRT_1946 <- data.frame(yearat14 = 1946, Estimate_CACRT = 0, Lower_CI_CACRT = 0, Upper_CI_CACRT = 0)
CACRT <- rbind(CACRT, CACRT_1946)
plot_CACRT <- ggplot(CACRT, aes(x = yearat14-1947, y = Estimate_CACRT)) +
  geom_linerange(aes(ymin = Lower_CI_CACRT, ymax = Upper_CI_CACRT), color = "#f03b20", linewidth = 1) +
  geom_point(aes(y = Estimate_CACRT), color = "#f03b20", size = 3) +
  labs(
    x = "Periods since the event",                
    y = "Estimate (std. dev.)",                
  ) +
  scale_x_continuous(breaks = seq(-1, 9, by = 1))+
  geom_hline(yintercept = 0, color = "gray70", linetype = "solid")+
  theme_minimal() + 
  theme(
    text = element_text(size = 28),
    legend.text = element_text(size = 28),
    axis.text.x = element_text(size = 28),
    axis.text.y = element_text(size = 28),
    plot.title = element_text(size = 28, hjust = 0.5)  
  ) +
  ggtitle("Stacked two stage least square estimates")

plot_CACRT <- plot_CACRT +
  theme(
    panel.grid.major.x = element_blank(),  
    panel.grid.minor.x = element_blank(),  
    panel.grid.major.y = element_line(color = "gray85", size = 0.5),  
    panel.grid.minor.y = element_blank()   
  ) +
  geom_hline(yintercept = 0, color = "gray70", size = 0.5)  
plot_CACRT <- plot_CACRT +
  theme(
    panel.border = element_blank(),  
    axis.line.x = element_line(color = "black", size = 0.5),  
    axis.line.y = element_line(color = "black", size = 0.5),  
    axis.ticks.x = element_line(color = "black"),  
    axis.ticks.y = element_line(color = "black")   
  )

plot_CACRT

ggsave(
  filename = here::here("figure","sts_result.jpg"),
  plot = plot_CACRT,
  width = 12, height = 12
)



