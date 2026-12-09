### This script is to try clustering methods on "feeding" data ###
# The goal is to be able to discriminate between actual feeding and steady activity during feeding time 

library(dplyr)
library(lubridate)
library(purrr)
library(tidyverse)
library(stringi)
library(data.table)
library(readxl)
library(vctrs)
library(ggthemes)
library(plotrix)
library(carData)
library(ggplot2)
library(ggrepel)
library(MuMIn)
library(openxlsx)
library(tools)
library(ggeffects)
library(mclust)
library(plotly)
library(depmixS4)

source("path_file_lilian.R")

Test_Data <- read_xlsx(paste0(path_data26, "/Prelim_data.xlsx"))


### Convert covariates to factor with n levels
Test_Data_Out <- Test_Data %>%
  mutate(
    Vgll3 = as.factor(Vgll3),
    Heatwave = as.factor(Heatwave),
    food = as.factor(food),
    fam = as.factor(fam),
    tank = as.factor(tank),
    Biologger = as.factor(Biologger),
  ) %>%
  ## Convert Date and Time back to a format that can be plotted correctly
  mutate(
    Date = as.Date(Date),
    Time = hms::hms(Time),
  )%>%
  filter (
    !AvgEA == MaxEA,
    Date < "2026-09-11" ### Removes all the data point with 2spm (we only use those with 60spm)
  )



### make sure all covariates are considered correctly
str(Test_Data_Out)


## Visual inspection of the data 

ggplot(Test_Data_Out, aes(x = MaxEA, y = AvgEA)) +
  geom_point(alpha=0.5) +
  labs(title = "What do we use to determine swimming type ?", x = "Maximum Acceleration", y = "Average Acceleration") +
  #geom_line(aes(x= MaxEA, y= MaxEA/60, col="red"), linewidth=1)+
  geom_abline(intercept = 0, slope = 1/60, color="red")+
  geom_abline(intercept = 10, slope =  0, color="blue")

ggplot(Test_Data_Out, aes(x = MaxEA, y = AvgEA-(MaxEA/60))) +
  geom_point(alpha=0.1) +
  labs(title = "What do we use to determine swimming type ?", x = "Maximum Acceleration", y = "Corrected Average Acceleration") +
  geom_abline(intercept = 0, slope = 0, color="red")+
  geom_abline(intercept = 15, slope = 0, color="blue")


ggplot(Test_Data_Out, aes(x = log(VAR), y = log(AvgEA), col=Vgll3)) +
  facet_wrap(~food)+
  geom_point(alpha=0.1) +
  geom_smooth(method="lm")+
  labs(title = "What do we use to determine swimming type ?", x = "Maximum Acceleration", y = "Average Acceleration") #+
  #geom_abline(intercept = 0, slope = 1/60, color="red")+ ## Theoretical values if EA is mostly ~0 and one is MaxEA (AvgEA = MaxEA/60)
  #geom_abline(intercept = 0, slope = 1, color="red") ## Theoretical values if EA is constant MaxEA (AvgEA = MaxEA)
  #geom_abline(intercept = 10, slope = 0, color="blue")+
  #xlim(0,1000)+
  #ylim(0,100)

### We could say that up to AvgEA = 15mg, fish can sustain MaxEA = 15mg for a whole minute, 
### so the Maximum steady swimming EA is 15mg, and anything above that should treated as movement
### Now, that still doesn't tell us what is non-feeding activity and what is actual feeding burst


plot_ly(data = Test_Data_Out, x = ~log(AvgEA), y = ~log(MaxEA), z = ~log(VAR), type = "scatter3d", size = 1, mode = "markers")

Clust <- Test_Data_Out[, c(6,7,8)]

Clust_scaled<- scale(Clust[, c("VAR", "AvgEA", "MaxEA")])

Clust_log <- log1p(Clust_scaled)

# Initialize total within sum of squares error: wss
wss <- 0

# For 1 to 15 cluster centers
for (i in 1:15) {
  km.out <- kmeans(Clust_log, centers = i, nstart = 10, iter.max = 100)
  # Save total within sum of squares to wss variable
  wss[i] <- km.out$tot.withinss
}

# Plot total within sum of squares vs. number of clusters
plot(1:15, wss, type = "b", 
     xlab = "Number of Clusters", 
     ylab = "Within groups sum of squares")



### Try with gaussian mixture model
gmm2 <- Mclust(Clust_log, G = 2)
summary(gmm2)

gmm3 <- Mclust(Clust_log, G = 3)
summary(gmm3)


Test_Data_Out$Cluster <- as.factor(gmm3$classification)



ggplot(Test_Data_Out, aes(x = DateTime, y = AvgEA, col=Vgll3, shape = Cluster)) +
  facet_wrap(~food+Light)+
  geom_point(alpha=0.1) +
  geom_smooth(formula = y ~ s(x, k = 21))+
  scale_color_manual(values = c("salmon", "red4"), name = "Vgll3")


ggplot(data=Test_Data_Out, aes(y= log(AvgEA), x=Vgll3, fill= Vgll3))+
  facet_wrap(~food+Light)+
  geom_boxplot()+
  theme_bw(base_size = 16)+
  scale_fill_manual(values = c("salmon", "red4"), name = "Vgll3")+
  theme(axis.title.x = element_text(size=18, face = "bold"),
        axis.title.y = element_text(size=18, face = "bold"),
        axis.text.x = element_text(size=18),
        axis.text.y = element_text(size=18),
        strip.text   = element_text(size = 20, face = "bold"),
        legend.title = element_text(size = 20, face = "italic"),
        legend.text  = element_text(size = 18,face = "italic")
  )


with(Test_Data_Out, table(Cluster, Vgll3, food, Light))

## in the end, clustering is not that interesting, since it doesn't really account for the weight of each cluster
## For instance, in cluster 3 for feeding, there are much more points in EE than in LL, but the model won't account for that
## It will only see that in this cluster, both groups have about the same average 
## (which makes sense, because that is one of the parameters used to defined how data would be clustered)
## Conclusion: clustering data doesn't work when clustering all of the data then comparing groups. 
## Maybe try clustering separately in each group?


Test_EEData_Out <- Test_Data_Out %>%
  filter(Vgll3=="EE")

ClustEE <- Test_EEData_Out[, c(6,7,8)]

ClustEE_scaled<- scale(ClustEE[, c("VAR", "AvgEA", "MaxEA")])

ClustEE_log <- log1p(ClustEE_scaled)

gmm3EE <- Mclust(ClustEE_scaled, G = 3)
summary(gmm3EE)


Test_LLData_Out <- Test_Data_Out %>%
  filter(Vgll3=="LL")

ClustLL <- Test_LLData_Out[, c(6,7,8)]

ClustLL_scaled<- scale(ClustLL[, c("VAR", "AvgEA", "MaxEA")])

ClustLL_log <- log1p(ClustLL_scaled)

gmm3LL <- Mclust(ClustLL_scaled, G = 3)
summary(gmm3LL)



Test_LLData_Out$Cluster <- as.factor(gmm3LL$classification)

Test_EEData_Out$Cluster <- as.factor(gmm3EE$classification)

Test_Clust_Data_Out <- Test_LLData_Out%>%
  bind_rows(Test_EEData_Out)



ggplot(data=Test_Clust_Data_Out, aes(y= log(AvgEA), x=Vgll3, fill= Vgll3))+
  facet_wrap(~Cluster+food+Light)+
  geom_boxplot()+
  theme_bw(base_size = 16)+
  scale_fill_manual(values = c("salmon", "red4"), name = "Vgll3")+
  theme(axis.title.x = element_text(size=18, face = "bold"),
        axis.title.y = element_text(size=18, face = "bold"),
        axis.text.x = element_text(size=18),
        axis.text.y = element_text(size=18),
        strip.text   = element_text(size = 20, face = "bold"),
        legend.title = element_text(size = 20, face = "italic"),
        legend.text  = element_text(size = 18,face = "italic")
  )


with(Test_Clust_Data_Out, table(food, Vgll3, Cluster, Light))

## I have tried different combinations, 2 or 3 cluters, log or not, scaled or not
## The result is never very convincing... The EE vs LL difference is still somehow more visible without any clustering at all.
## And the numbers between each cluster are still not balanced, so the issue with cluster "weight" not being accounted for remains.
## Decision: Give up clustering for now




#### 27/11/2026 - Lennox et al. (2023) mentions using depmix to cluster data ####
## let's try and do the same

clusterdepmix <- depmix((AvgEA~1),data=Test_Data_Out,nstates=3,
                        family=gaussian())
clusterdepmix

set.seed(1)
fm <- fit(clusterdepmix)
fm
summary(fm)

Test_Data_Out$Cluster <- as.factor(
  posterior(fm)$state
)

ggplot(Test_Data_Out, aes(x = DateTime, y = AvgEA, col = Cluster)) +
  facet_wrap(~food + Light)+
  geom_point(alpha = 0.3)+
  geom_smooth(formula = y ~ s(x, k = 23))+
  labs(shape = "Swimming behaviour")


ggplot(data=Test_Data_Out, aes(y= log(AvgEA), x=food, fill=Vgll3))+
  facet_wrap(~Cluster+Light)+
  geom_boxplot()+
  theme_bw(base_size = 16)+
  scale_fill_manual(values = c("salmon", "red4"), name = "Vgll3")+
  theme(axis.title.x = element_text(size=18, face = "bold"),
        axis.title.y = element_text(size=18, face = "bold"),
        axis.text.x = element_text(size=18),
        axis.text.y = element_text(size=18),
        strip.text   = element_text(size = 20, face = "bold"),
        legend.title = element_text(size = 20, face = "italic"),
        legend.text  = element_text(size = 18,face = "italic")
  )
