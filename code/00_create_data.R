# remove
rm(list = ls())
# load
library(magrittr)

# create a data set 
# we follow the procedure in "make-cell-means-data-2008-08-21" in oreopoulos (2006)

# set the original data, "combined-general-household-survey.dta" in oreopoulos (2006)
original_data <-
  haven::read_dta(
  file = here::here("input/oreopolous/uk/combined-general-household-survey.dta")
  )

# create variables
data <- original_data %>% 
  dplyr::mutate(yearat14 = original_data$yobirth + 14) 

data <- data %>%
  dplyr::mutate(ageat47 = 47 - yobirth,
         ageat57 = 57 - yobirth)

data <- data %>%
  dplyr::mutate(drop15 = ifelse(nireland == 0, ageat47 < 15, ageat57 < 15))

data <- data %>% 
  dplyr::mutate(learn = log(earn))
                                                  
data$yearat14 <- 1900 + data$yearat14

# restrict the sample following "make-cell-means-data-2008-08-21"
data <- data %>% 
  dplyr::filter(age <=64 & agelfted >=10 & !is.na(agelfted) & !is.na(learn) & yearat14 >= 1936 & yearat14 <= 1965)

haven::write_dta(
  data,
  path = here::here(
    "output/data.dta"
  )
)


