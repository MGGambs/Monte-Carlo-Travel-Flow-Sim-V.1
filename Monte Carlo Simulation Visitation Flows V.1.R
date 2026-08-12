#Michael Gambs
#Monte Carlo Simulation NP Visitation Flows V.1
#8/04/26

#This simulation seeks to empirically provide evidence to a claim regarding 
#travel flows to ecotourism "sites". One is to use 

####==== Packages and Data ====####


library(tidyverse) #for code cleaning
library(tidyr) #for code cleaning
library(evd) #for gumbel type 1 extreme error


####==== Setting Replicate Loop ====####

Simulated_Results <- replicate(1000, {

####==== Generating Sites and Origins ====#####

#Code is to generate random travel cost and park qualities

stenorg <- data.frame(
  origin = 1:1000,
  Park_1 = sample(40:1000, size= 1000, replace = T),
  Park_2 = sample(40:1000, size= 1000, replace = T),
  Park_3 = sample(40:1000, size= 1000, replace = T),
  Park_4 = sample(40:1000, size= 1000, replace = T),
  Park_5 = sample(40:1000, size= 1000, replace = T),
  Park_6 = sample(40:1000, size= 1000, replace = T),
  Park_7 = sample(40:1000, size= 1000, replace = T),
  Park_8 = sample(40:1000, size= 1000, replace = T),
  Park_9 = sample(40:1000, size= 1000, replace = T),
  Park_10 = sample(40:1000, size= 1000, replace = T),
  Park_11 = sample(40:1000, size= 1000, replace = T),
  Park_12 = sample(40:1000, size= 1000, replace = T),
  Park_13 = sample(40:1000, size= 1000, replace = T),
  Park_14 = sample(40:1000, size= 1000, replace = T),
  Park_15 = sample(40:1000, size= 1000, replace = T),
  Park_16 = sample(40:1000, size= 1000, replace = T),
  Park_17 = sample(40:1000, size= 1000, replace = T),
  Park_18 = sample(40:1000, size= 1000, replace = T),
  Park_19 = sample(40:1000, size= 1000, replace = T),
  Park_20 = sample(40:1000, size= 1000, replace = T)
)


Parks <- data.frame(
  Park = c("Park_1","Park_2","Park_3","Park_4","Park_5",
           "Park_6","Park_7","Park_8","Park_9","Park_10",
           "Park_11","Park_12","Park_13","Park_14","Park_15",
           "Park_16","Park_17","Park_18","Park_19","Park_20"),
  Size = sample(1:10000, size = 20, replace = T),
  traildist = sample(0:2000, size = 20, replace = T),
  prox = sample(1:500, size = 20, replace = T)
)

stenorg <- as_tibble(stenorg)
Parks <- as_tibble(Parks)

tc <- stenorg %>%
  pivot_longer(
    cols = starts_with("Park_"),
    names_to = "Park",
    values_to = "tc") %>%
  full_join(
    Parks, 
    by = "Park"
  )

#####===== Establishing Parameters =====#####

#Parameters sit in advance to estimate utility in the next step

tcp <- -0.01
Bsz <- 0.0009
Btrld <- 0.004
Bprx <- -0.03

####===== Defining Utility and Error ====####

#generating error using Gumbel distribution for Type-1 Extreme value distro
tc <- tc %>%
  mutate(
    error = rgumbel(20000,loc = 0,
                    scale = 1)
  )

#generating Utility using parameters, measurements, and error
tc <- tc %>%
  mutate(
    Utility = (tcp*tc) + (Bsz*Size) + (Btrld*traildist) + (Bprx*prox) + error
  )


####===== Letting Visitor Select Site And Estimating Visitation =====#####

#Visitor Site Selection
tc <- tc %>%
  group_by(origin)%>%
  mutate(visit = if_else(Utility == max(Utility), 1, 0)) %>%
  ungroup()

#Summing Site Visitation

conversion <- as.data.frame(tc)
visitation <- aggregate(visit ~ Park, data = conversion, sum)


####==== Prepping Regression ====####

#converstion to tibble for easier data generation/joining
visitation <- as_tibble(visitation)

visitation <- visitation %>%
  full_join(Parks, by="Park")%>%
  mutate(lnvisitation = log(visit+1))

#log(visit+1) is to ensure that zeros (which occur) do not become a problem
#when logging visitaiton, and that there is a difference between one visit and
#0

####===== Running Regression ====####

estimation <- lm(lnvisitation~Size+traildist+prox, visitation)


####==== Saving Results ====####
return(coef(estimation))
})
write.csv(Simulated_Results, "Simulated_Results", row.names = F)



