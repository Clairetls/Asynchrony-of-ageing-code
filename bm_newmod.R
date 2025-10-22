setwd("/home1/p309444/models/AIC/")

library(mgcv)
library(chron)
library(lubridate)
library(lme4)
library(tidyverse)

physio<-read.csv("physio_28_5.csv",stringsAsFactors = F)


physio$Observer<-as.factor(physio$Observer)
physio$BirdID<-as.factor(physio$BirdID)
physio$SexEstimate<-as.factor(physio$SexEstimate)
physio$newstat<-as.factor(physio$newstat)

bodymass_al<-gam(BodyMass_z~s(age_year,k=15)+newlifespan+ RightTarsus_z+newstat+
                   SexEstimate+CatchTime_mins+avg_invert+
                   s(birthyear, bs="re")+s(Observer, bs="re")+s(BirdID, bs="re"),
                 data=physio, method = "REML", family = gaussian)

saveRDS(bodymass_al, "body_28mod.rds")

library(lme4)
library(lmerTest)

bmlmer<-lmer(BodyMass_z~age_year+newlifespan+ RightTarsus_z+newstat+
                   SexEstimate+CatchTime_mins+avg_invert+
                   (1|birthyear)+(1|Observer)+(1|BirdID),
                 data=physio)
car::vif(bmlmer)

concurvity(bodymass_al)
