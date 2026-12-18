#Power analysis on grazed BLTR samples

#Using height only for this test

library(pwr)
library(tidyverse)
#grazed sample heights
grazed_BLTR_height_cm <- c(66, 71, 56, 60, 75, 52, 66, 58, 80, 53, 49, 70, 49)
#standard deviation of heights
bltr_sd <- sd(grazed_BLTR_height_cm)
#margin of error I decided on 2.5 inches, or 5cm
margin_of_errror <- 5
effect_size <- margin_of_errror/bltr_sd
#leaving n as Null since we want to know the sample size
#significance and power level are standard
sample_size <- pwr.t.test(d = effect_size,
                          n = NULL,
                          sig.level = 0.05,
                          power = 0.8,
                          type = "one.sample",
                          alternative = "two.sided")
print(sample_size)
#According to this test we need 35 samples
#------------------------------------------------------------------------------
#Power analysis on PIFI samples, height only

PIFI_height <- read.csv("raw_data/PIFI.csv")
PIFI_sd <- PIFI_height %>% 
  summarize(sd_PIFI = sd(Height))
sd_PIFI <- 18.6
margin_of_errror <- 5
effect_size <- margin_of_errror/sd_PIFI
sample_size <- pwr.t.test(d = effect_size,
                          n = NULL,
                          sig.level = 0.05,
                          power = 0.8,
                          type = "one.sample",
                          alternative = "two.sided")
print(sample_size)

# n = 110
#--------------------------------------------------------------------------
#Let's separate by site to see what the sample size will be based on just
#the Alpine population and just the Madera Canyon population

PIFI_height_alpine <- filter(PIFI_height, Individual <= 15)
PIFI_height_madera<- filter(PIFI_height, Individual >=16)                          
PIFI_sd_alpine <- PIFI_height_alpine %>% 
  summarize(sd_PIFI_alpine = sd(Height))
sd_PIFI_alpine <- 9.45
margin_of_errror <- 5
effect_size <- margin_of_errror/sd_PIFI_alpine
sample_size <- pwr.t.test(d = effect_size,
                          n = NULL,
                          sig.level = 0.05,
                          power = 0.8,
                          type = "one.sample",
                          alternative = "two.sided")
print(sample_size)

# n = 30 for Alpine population
#--------------------------------------------------------------------------------
PIFI_sd_madera <- PIFI_height_madera %>% 
  summarize(sd_PIFI_madera = sd(Height))
sd_PIFI_madera <- 8.28
margin_of_errror <- 5
effect_size <- margin_of_errror/sd_PIFI_madera
sample_size <- pwr.t.test(d = effect_size,
                          n = NULL,
                          sig.level = 0.05,
                          power = 0.8,
                          type = "one.sample",
                          alternative = "two.sided")
print(sample_size)

# n = 23.5

#-------------------------------------------------------------------------------

#Let's compare the Lommassen and Jensen formula with these power tests

mean_alpine <- PIFI_height_alpine %>% 
  summarize(mean = mean(Height))
mean_alpine <- 64.93
alpine_SE <- mean_alpine*.05
alpine_squared <- sd_PIFI_alpine^2
alpine_sample <- alpine_squared/alpine_SE

# L/J N = 27.5
# power test N = 30

#--------------------------------------------------------------------------------

mean_madera <- PIFI_height_madera %>% 
  summarize(mean = mean(Height))
mean_madera <- 64.93
madera_SE <- mean_madera*.05
madera_squared <- sd_PIFI_madera^2
madera_sample <- madera_squared/madera_SE

# L/J N = 21.11
# power test N = 23.5

#------------------------------------------------------------------------------


