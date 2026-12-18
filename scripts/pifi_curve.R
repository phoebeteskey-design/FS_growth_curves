#Phoebe Teskey
#phoebeteskey@arizona.edu
#Height-weight curve for pinyon ricegrass

library(tidyverse)


#adding columns that may be helpful later
pifi_weight <- read.csv("raw_data/pifi_weight.csv")
pifi_weight1 <- select(pifi_weight, individual:tare_g)
pifi_weight1 <- pifi_weight1 %>% 
  mutate(weight_remaining = weight_g_cardboard - tare_g)
pifi_weight1 <- pifi_weight1 %>% 
  mutate(difference = weight_remaining - lag(weight_remaining))
pifi_weight1 <- pifi_weight1 %>%
  group_by(individual) %>% 
  mutate(max_height = max(cut_cm, na.rm = TRUE)) %>% 
  mutate(percent_weight = weight_remaining/max(weight_remaining))
  ungroup()

ggplot(pifi_weight1, aes(x = weight_remaining, y = cut_cm)) +
  geom_point()+
  theme_classic()

#Separate out by site