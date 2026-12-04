library("survival")
library("survminer")
library("coxme")
library("lme4")
library("sjPlot")
library("AICcmodavg")
library("broom.mixed")
library("performance")

#----Cox Mixed Effects----
coxme_climate<-coxme(Surv(days_since_ftf,presence_absence)~cumulative_ftf+
                       snow_water_equiv_kgM2+(1|array),data=covs_final)

coxme_dist<-coxme(Surv(days_since_ftf,presence_absence)~crust_thickness+
                       cfi_with_harvest+intact_forest+(1|array),data=covs_final)


#----Cox PH----
cox_climate<-coxph(Surv(days_since_ftf,presence_absence)~snow_water_equiv_kgM2+
                     cumulative_ftf+frailty(array),data=covs_final)

cox_dist<-coxph(Surv(days_since_ftf,presence_absence)~seismic_lines_conventional+
                frailty(array),data=covs_final)


cox_forest<-coxph(Surv(days_since_ftf,presence_absence)~
                  lc_coniferous+frailty(array),data=covs_final)





cox_zph_climate<-cox.zph(cox_climate)
cox_zph_climate

cox_zph_dist<-cox.zph(cox_dist)
cox_zph_dist

ggcoxzph(cox_zph_climate)
ggcoxzph(cox_zph_dist)


ggforest(cox_climate,data=covs_final)
ggforest(cox_dist,data=covs_final)
ggforest(cox_forest,data=covs_final)
ggforest(cox_int_1,data=covs_final)


summary(cox_climate)
summary(cox_dist)
summary(cox_forest)
summary(cox_int_1)


#----GLMMs----
glm_data<-covs_final|>
  filter(!is.na(days_since_ftf))

#Null
null_glm<-glmer(presence_absence~1+(1|array)+(1|month),data=glm_data,family=binomial)
summary(null_glm)

tidy(null_glm, effects = "fixed",
     conf.int=TRUE,
     exponentiate=TRUE)


# 1. Days since FTF - NEGATIVE EFFECT
ftf_glm<-glmer(presence_absence~scale(days_since_ftf)+(1|array)+(1|month),data=glm_data,family=binomial)
summary(ftf_glm)

plot_model(
  ftf_glm,
  type = "est",
  transform = "exp"
)

tidy(ftf_glm, effects = "fixed",
     conf.int=TRUE,
     exponentiate=TRUE)


# 2. Wide LFs - NO EFFECT
wide_glm<-glmer(presence_absence~scale(wide_lf)+(1|array)+(1|month),
                   data=glm_data,family=binomial)
summary(wide_glm)

plot_model(
  wide_glm,
  type = "est",
  transform = "exp"
)

tidy(wide_glm, effects = "fixed",
     conf.int=TRUE,
     exponentiate=TRUE)


# 3. Seismic lines  - NEGATIVE EFFECT
seismic_glm<-glmer(presence_absence~scale(seismic_lines_conventional)+
                         (1|array)+(1|month),data=glm_data,family=binomial)
summary(seismic_glm)

plot_model(
  seismic_glm,
  type = "est",
  transform = "exp"
)

tidy(seismic_glm, effects = "fixed",
     conf.int=TRUE,
     exponentiate=TRUE)


# 4. Seismic lines and FTF - BOTH STRONG NEGATIVE EFFECT
seismic_ftf_glm<-glmer(presence_absence~scale(seismic_lines_conventional)+scale(days_since_ftf)+
                     (1|array)+(1|month),data=glm_data,family=binomial)
summary(seismic_ftf_glm)

plot_model(
  seismic_ftf_glm,
  type = "est",
  transform = "exp"
)

tidy(seismic_ftf_glm, effects = "fixed",
     conf.int=TRUE,
     exponentiate=TRUE)

# 4. Seismic lines, FTF and Snow Depth- BOTH STRONG NEGATIVE EFFECT
seismic_ftf_depth_glm<-glmer(presence_absence~scale(seismic_lines_conventional)+scale(days_since_ftf)+
                         scale(snow_water_equiv_kgM2)+
                         (1|array)+(1|month),data=glm_data,family=binomial)
summary(seismic_ftf_glm)

plot_model(
  seismic_ftf_depth_glm,
  type = "est",
  transform = "exp"
)

tidy(seismic_ftf_depth_glm, effects = "fixed",
     conf.int=TRUE,
     exponentiate=TRUE)


# 5. Snow depth - NO EFFECT (with month)
snow_glm<-glmer(presence_absence~scale(snow_water_equiv_kgM2)+(1|array)+(1|month),
                   data=glm_data,family=binomial)
summary(snow_glm)

plot_model(
  snow_glm,
  type = "est",
  transform = "exp"
)

tidy(snow_glm, effects = "fixed",
     conf.int=TRUE,
     exponentiate=TRUE)


# 6. Coniferous - NO EFFECT
coni_glm<-glmer(presence_absence~scale(lc_coniferous)+(1|array)+(1|month),
                   data=glm_data,family=binomial)
summary(coni_glm)

plot_model(
  coni_glm,
  type = "est",
  transform = "exp"
)

tidy(coni_glm, effects = "fixed",
     conf.int=TRUE,
     exponentiate=TRUE)


# 7. Cumulative FTF - NO EFFECT
cumu_glm<-glmer(presence_absence~scale(cumulative_ftf)+(1|array)+(1|month),
                   data=glm_data,family=binomial)
summary(cumu_glm)

plot_model(
  cumu_glm,
  type = "est",
  transform = "exp"
)

tidy(cumu_glm, effects = "fixed",
     conf.int=TRUE,
     exponentiate=TRUE)


# 8. Days since and cumulative FTF - DS_FTF NEGATIVE EFFECT
days_cumu_glm<-glmer(presence_absence~scale(days_since_ftf)+scale(cumulative_ftf)+
                       (1|array)+(1|month),
               data=glm_data,family=binomial)
summary(days_cumu_glm)

plot_model(
  days_cumu_glm,
  type = "est",
  transform = "exp"
)

tidy(days_cumu_glm, effects = "fixed",
     conf.int=TRUE,
     exponentiate=TRUE)


# 9. Climate - DS_FTF NEGATIVE EFFECT
climate_glm<-glmer(presence_absence~scale(days_since_ftf)+scale(cumulative_ftf)+
                     scale(snow_water_equiv_kgM2)+(1|array)+(1|month),
                     data=glm_data,family=binomial)
summary(climate_glm)

plot_model(
  climate_glm,
  type = "est",
  transform = "exp"
)

tidy(climate_glm, effects = "fixed",
     conf.int=TRUE,
     exponentiate=TRUE)


# 10. Disturbance  - DS_FTF NEGATIVE EFFECT
dist_glm<-glmer(presence_absence~scale(days_since_ftf)+scale(cumulative_ftf)+scale(wide_lf)+
                  scale(lc_coniferous)+
                  (1|array)+(1|month),data=glm_data,family=binomial)
summary(dist_glm)

plot_model(
  dist_glm,
  type = "est",
  transform = "exp"
)

tidy(dist_glm, effects = "fixed",
     conf.int=TRUE,
     exponentiate=TRUE)


# 11. Snow depth x Coniferous - DS_FTF NEGATIVE EFFECT
depth_coni_glm<-glmer(presence_absence~scale(snow_water_equiv_kgM2)*scale(lc_coniferous)+
                  scale(cumulative_ftf)+scale(snow_water_equiv_kgM2)+scale(wide_lf)+
                  (1|array)+(1|month),data=glm_data,family=binomial)
summary(depth_coni_glm)

plot_model(
  depth_coni_glm,
  type = "est",
  transform = "exp"
)

tidy(depth_coni_glm, effects = "fixed",
     conf.int=TRUE,
     exponentiate=TRUE)


# 12. Days since FTF x Snow depth - DS_FTF AND INT NEGATIVE EFFECT
days_depth_glm<-glmer(presence_absence~scale(days_since_ftf)*scale(snow_water_equiv_kgM2)+
                       scale(cumulative_ftf)+scale(lc_coniferous)+scale(wide_lf)+
                       (1|array)+(1|month),data=glm_data,family=binomial)
summary(days_depth_glm)

plot_model(
  days_depth_glm,
  type = "est",
  transform = "exp"
)

tidy(days_depth_glm, effects = "fixed",
     conf.int=TRUE,
     exponentiate=TRUE)


plot_model(
  days_depth_glm,
  type = "pred",
  terms = c(
    "days_since_ftf",
    "snow_water_equiv_kgM2"
  )
)


#Days since FTF x Snow depth 2 (removed all other terms) - DS_FTF AND INT NEGATIVE EFFECT
days_depth2only_glm<-glmer(presence_absence~scale(days_since_ftf)*scale(snow_water_equiv_kgM2)+
                        (1|array)+(1|month),data=glm_data,family=binomial)
summary(days_depth2_glm)

plot_model(
  days_depth2_glm,
  type = "est",
  transform = "exp"
)

tidy(days_depth2_glm, effects = "fixed",
     conf.int=TRUE,
     exponentiate=TRUE)

plot_model(
  days_depth2_glm,
  type = "pred",
  terms = c(
    "days_since_ftf",
    "snow_water_equiv_kgM2"
  )
)

#Days since FTF x Snow depth 2 + Seismic - DS_FTF AND INT NEGATIVE EFFECT
days_depth2_glm<-glmer(presence_absence~scale(days_since_ftf)*scale(snow_water_equiv_kgM2)+
                         scale(seismic_lines_conventional)+
                         (1|array)+(1|month),data=glm_data,family=binomial)
summary(days_depth2_glm)

plot_model(
  days_depth2_glm,
  type = "est",
  transform = "exp"
)

  tidy(days_depth2_glm, effects = "fixed",
     conf.int=TRUE,
     exponentiate=TRUE)


# 13. Seismic lines x Snow depth - DS_FTF NEGATIVE EFFECT
seismic_depth_glm<-glmer(presence_absence~scale(seismic_lines_conventional)*scale(snow_water_equiv_kgM2)+
                        scale(days_since_ftf)+
                        (1|array)+(1|month),data=glm_data,family=binomial)
summary(seismic_depth_glm)

plot_model(
  seismic_depth_glm,
  type = "est",
  transform = "exp"
)

tidy(seismic_depth_glm, effects = "fixed",
     conf.int=TRUE,
     exponentiate=TRUE)


plot_model(
  seismic_depth_glm,
  type = "pred",
  terms = c(
    "wide_lf",
    "snow_water_equiv_kgM2"
  )
)


#----AIC----
models<-list(null_glm,ftf_glm,seismic_glm,seismic_ftf_glm,seismic_ftf_depth_glm,snow_glm,climate_glm,wide_glm,dist_glm,
             coni_glm,cumu_glm,days_coni_glm,days_depth_glm,days_depth2_glm,days_depth2only_glm,seismic_depth_glm)

names(models)<-c("Null", "FTF", "Seismic", "Seismic + FTF", "Seismic + FTF + Depth","Snow", "Climate", "Wide LF", "Disturbance",
                  "Coniferous", "Cumulative FTF",  "Days Since FTF x Coniferous",
                 "Days Since FTF x Snow Depth","Days Since FTF x Snow Depth 2 + Seismic",
                 "Days Since FTF x Snow Depth 2","Seismic x Snow Depth + FTF")
aictab(models)


#----VIF----

check_collinearity(_glm)
