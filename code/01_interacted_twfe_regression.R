# remove
rm(list = ls())
# load
library(magrittr)
library(ggplot2)

# interacted two-way fixed effects regression (figure 1)

# set the data set
data <- 
  haven::read_dta(
    file = here::here("output/data.dta")
  )

# select variables
data<- data %>% 
  dplyr::select(yearat14, agelfted, learn, nireland)

# create new variables
data<- data %>% 
  dplyr::mutate(year_exposed = ifelse(nireland == 1, 1957, 1947))

# drop already exposed observations
data<- data %>% 
  dplyr::filter(yearat14 <= 1956)

# first stage
first_stage_interacted <- fixest::feols(agelfted ~ sunab(year_exposed, yearat14)| nireland + yearat14, data = data)
summary_first_stage_interacted <- summary(first_stage_interacted, vcov = "hetero")

# reduced form
reduced_form_interacted <- fixest::feols(learn ~ sunab(year_exposed, yearat14)| nireland + yearat14, data = data)
summary_reduced_form_interacted <- summary(reduced_form_interacted, vcov = "hetero")

# extract results
# first stage
coefficients_first_stage <- coef(summary_first_stage_interacted)
lower_ci_first_stage <- confint(summary_first_stage_interacted)[, 1]
upper_ci_first_stage <- confint(summary_first_stage_interacted)[, 2]

summary_first_stage_interacted_data <- data.frame(
  estimate_first_stage = coefficients_first_stage,
  lower_ci_first_stage = lower_ci_first_stage,
  upper_ci_first_stage = upper_ci_first_stage
)

relative_period <- setdiff(seq(-11, 9), -1)
summary_first_stage_interacted_data$relative_period <- relative_period
relative_period_before_school_reform_first_stage <- data.frame(relative_period = -1, estimate_first_stage = 0, lower_ci_first_stage = 0, upper_ci_first_stage = 0)
summary_first_stage_interacted_data <- rbind(summary_first_stage_interacted_data, relative_period_before_school_reform_first_stage)

# reduced form
coefficients_reduced_form <- coef(summary_reduced_form_interacted)
lower_ci_reduced_form <- confint(summary_reduced_form_interacted)[, 1]
upper_ci_reduced_form <- confint(summary_reduced_form_interacted)[, 2]

summary_reduced_form_interacted_data <- data.frame(
  estimate_reduced_form = coefficients_reduced_form,
  lower_ci_reduced_form = lower_ci_reduced_form,
  upper_ci_reduced_form = upper_ci_reduced_form
)

summary_reduced_form_interacted_data$relative_period <- relative_period
relative_period_before_school_reform_reduced_form <- data.frame(relative_period = -1, estimate_reduced_form = 0, lower_ci_reduced_form = 0, upper_ci_reduced_form = 0)
summary_reduced_form_interacted_data <- rbind(summary_reduced_form_interacted_data, relative_period_before_school_reform_reduced_form)

# plot
# first stage
plot_first_stage <- ggplot(summary_first_stage_interacted_data, aes(x = relative_period, y = estimate_first_stage)) +
  geom_linerange(aes(ymin = lower_ci_first_stage, ymax = upper_ci_first_stage, color = relative_period <= -1), linewidth = 1) +
  geom_point(aes(y = estimate_first_stage, color = relative_period <= -1), size = 3) +
  labs(
    title = "(a) First stage DID",
    x = "Periods since the event",                
    y = "Estimate (std. dev.)"                
  ) +
  scale_x_continuous(breaks = seq(-11, 9, by = 1))+
  geom_hline(yintercept = 0, color = "gray70", linewidth = 0.5)+
  scale_color_manual(values = c("TRUE" = "#2b8cbe", "FALSE" = "#f03b20"))+
  theme_minimal() +
  theme(legend.position = "none")+
  theme(
    text = element_text(size = 28),
    legend.text = element_text(size = 28),
    plot.title = element_text(size = 28, hjust = 0.5),
    panel.grid.major.x = element_blank(),  
    panel.grid.minor.x = element_blank(),  
    panel.grid.major.y = element_line(color = "gray85", size = 0.5),  
    panel.grid.minor.y = element_blank(),
    panel.border = element_blank(),  
    axis.line.x = element_line(color = "black", size = 0.5),  
    axis.line.y = element_line(color = "black", size = 0.5),  
    axis.ticks.x = element_line(color = "black"),  
    axis.ticks.y = element_line(color = "black")   
  )

# plot
# reduced form
plot_reduced_form <- ggplot(summary_reduced_form_interacted_data, aes(x = relative_period, y = estimate_reduced_form)) +
  geom_linerange(aes(ymin = lower_ci_reduced_form, ymax = upper_ci_reduced_form, color = relative_period <= -1), linewidth = 1) +
  geom_point(aes(y = estimate_reduced_form, color = relative_period <= -1), size = 3) +
  labs(
    title = "(a) Reduced form DID",
    x = "Periods since the event",                
    y = "Estimate (std. dev.)"                
  ) +
  scale_x_continuous(breaks = seq(-11, 9, by = 1))+
  geom_hline(yintercept = 0, color = "gray70", linewidth = 0.5)+
  scale_color_manual(values = c("TRUE" = "#2b8cbe", "FALSE" = "#f03b20"))+
  theme_minimal() +
  theme(legend.position = "none")+
  theme(
    text = element_text(size = 28),
    legend.text = element_text(size = 28),
    plot.title = element_text(size = 28, hjust = 0.5),
    panel.grid.major.x = element_blank(),  
    panel.grid.minor.x = element_blank(),  
    panel.grid.major.y = element_line(color = "gray85", size = 0.5),  
    panel.grid.minor.y = element_blank(),
    panel.border = element_blank(),  
    axis.line.x = element_line(color = "black", size = 0.5),  
    axis.line.y = element_line(color = "black", size = 0.5),  
    axis.ticks.x = element_line(color = "black"),  
    axis.ticks.y = element_line(color = "black")   
  )

combined_plot_interacted <- gridExtra::grid.arrange(plot_first_stage, plot_reduced_form, ncol = 2)

ggsave(
  filename = here::here("figure","combined_plot_interacted.jpg"),
  plot = combined_plot_interacted,
  width = 24, height = 12
)