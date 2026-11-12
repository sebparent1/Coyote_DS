library("survival")
library("survminer")
library("coxme")

#Mixed Cox
coxme_climate<-coxme(Surv(days_since_ftf,presence_absence)~crust_thickness+
                       snow_water_equiv_kgM2+(1|array),data=covs_final)

coxme_dist<-coxme(Surv(days_since_ftf,presence_absence)~crust_thickness+
                       cfi_with_harvest+intact_forest+(1|array),data=covs_final)


#Cox PH
cox_climate<-coxph(Surv(days_since_ftf,presence_absence)~crust_thickness+
                     snow_water_equiv_kgM2+frailty(array),data=covs_final)

cox_dist<-coxph(Surv(days_since_ftf,presence_absence)~crust_thickness+
                  cfi_with_harvest+intact_forest,data=covs_final)

cox_int_1<-coxph(Surv(days_since_ftf,presence_absence)~crust_thickness+
                  cfi_with_harvest*snow_water_equiv_kgM2+intact_forest,data=covs_final)

cox_int_2<-coxph(Surv(days_since_ftf,presence_absence)~crust_thickness+
                   cfi_with_harvest*snow_water_equiv_kgM2+intact_forest,data=covs_final)

cox_zph_climate<-cox.zph(cox_climate)
ggcoxzph(cox_zph_climate)

ggforest(coxme_climate,data=covs_final)
ggforest(cox_climate,data=covs_final)
ggforest(cox_dist,data=covs_final)
ggforest(cox_int_1,data=covs_final)


summary(coxme_climate)
summary(coxme_dist)
summary(cox_climate)
summary(cox_dist)
summary(cox_int_1)
