library("survival")
library("survminer")
library("coxme")
library("lme4")
library("sjPlot")
library("AICcmodavg")
library("broom.mixed")
library("performance")
library("ggplot2")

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


# 2. Narrow LFs - NEGATIVE EFFECT
narrow_glm<-glmer(presence_absence~scale(narrow_lf)+(1|array)+(1|month),
                data=glm_data,family=binomial)
summary(narrow_glm)

plot_model(
  narrow_glm,
  type = "est",
  transform = "exp"
)

tidy(narrow_glm, effects = "fixed",
     conf.int=TRUE,
     exponentiate=TRUE)


# 2. Trails - NO EFFECT
trail_glm<-glmer(presence_absence~scale(trails)+(1|array)+(1|month),
                  data=glm_data,family=binomial)
summary(trail_glm)

plot_model(
  trail_glm,
  type = "est",
  transform = "exp"
)

tidy(trail_glm, effects = "fixed",
     conf.int=TRUE,
     exponentiate=TRUE)


# 2. Roads - NO EFFECT (MAYBE SLIGHT POSITIVE)
road_glm<-glmer(presence_absence~scale(roads)+(1|array)+(1|month),
                data=glm_data,family=binomial)
summary(road_glm)

plot_model(
  road_glm,
  type = "est",
  transform = "exp"
)

tidy(road_glm, effects = "fixed",
     conf.int=TRUE,
     exponentiate=TRUE))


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


# 3. 3D seismic lines  - NEGATIVE EFFECT
seismic3D_glm<-glmer(presence_absence~scale(seismic_lines_conventional)+scale(seismic_lines_3D)+
                     (1|array)+(1|month),data=glm_data,family=binomial)
summary(seismic3D_glm)

plot_model(
  seismic3D_glm,
  type = "est",
  transform = "exp"
)

tidy(seismic3D_glm, effects = "fixed",
     conf.int=TRUE,
     exponentiate=TRUE)

# 3. Seismic lines + Narrow LF  - NEGATIVE EFFECT
seismic_narrow_glm<-glmer(presence_absence~scale(seismic_lines_conventional)+
                            scale(narrow_lf)+
                     (1|array)+(1|month),data=glm_data,family=binomial)
summary(seismic_narrow_glm)

plot_model(
  seismic_narrow_glm,
  type = "est",
  transform = "exp"
)

tidy(seismic_narrow_glm, effects = "fixed",
     conf.int=TRUE,
     exponentiate=TRUE)


# 3. Days Since FTF + Seismic lines + Narrow LF  - NEGATIVE EFFECT
days_seismic_narrow_glm<-glmer(presence_absence~scale(days_since_ftf)+scale(seismic_lines_conventional)+
                            scale(narrow_lf)+
                            (1|array)+(1|month),data=glm_data,family=binomial)
summary(days_seismic_narrow_glm)

plot_model(
  days_seismic_narrow_glm,
  type = "est",
  transform = "exp")



top_model_OR<-tidy(days_seismic_narrow_glm, effects = "fixed",
     conf.int=TRUE,
     exponentiate=TRUE)

top_model_OR<-top_model_OR|>
  filter(term!="(Intercept)")|>
  mutate(term=c(
    "Days Since FTF",
    "Conventional Seismic Lines",
    "Narrow LF"
  ))

ggplot(top_model_OR,
       aes(x = estimate, y = term)) +
  geom_point(size = 3) +
  geom_errorbarh(
    aes(xmin = conf.low,
        xmax = conf.high),
    height = 0.15
  ) +
  geom_vline(
    xintercept = 1,
    linetype = "dashed",
    colour = "black"
  ) +
  scale_x_continuous(
    limits = c(0.5, 1.5)
  ) +
  labs(
    x = "Odds Ratio",
    y = NULL
  ) +
  theme_classic(base_size = 12)+
    theme(
      text = element_text(family = "Times New Roman"),
      axis.title.x = element_text(size = 12),
      axis.text = element_text(size = 11),
      axis.text.y = element_text(size = 12),
      panel.background = element_rect(
        fill = "#BDD7EE",
        colour = NA
    ))

# 3. Seismic lines + Narrow LF + Snow Depth - NEGATIVE EFFECT
seismic_narrow_depth_glm<-glmer(presence_absence~scale(seismic_lines_conventional)+
                                 scale(narrow_lf)+scale(snow_water_equiv_kgM2)+
                                 (1|array)+(1|month),data=glm_data,family=binomial)
summary(seismic_narrow_depth_glm)

plot_model(
  seismic_narrow_depth_glm,
  type = "est",
  transform = "exp"
)

tidy(seismic_narrow_depth_glm, effects = "fixed",
     conf.int=TRUE,
     exponentiate=TRUE)


# 3. Pipelines and transmission lines - NO EFFECT
trans_glm<-glmer(presence_absence~scale(pipe_trans)+
                     (1|array)+(1|month),data=glm_data,family=binomial)
summary(trans_glm)

plot_model(
  trans_glm,
  type = "est",
  transform = "exp"
)

tidy(trans_glm, effects = "fixed",
     conf.int=TRUE,
     exponentiate=TRUE)



# 4. Seismic lines and FTF - BOTH STRONG NEGATIVE EFFECT
seismic_ftf_glm<-glmer(presence_absence~scale(seismic_lines_conventional)+scale(days_since_ftf)+
                         scale(narrow_lf)+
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


# 5. Snow depth - NO EFFECT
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


# 6. Coniferous + Mixedwood - MIXEDWOOD POSITIVE EFFECT
tree_glm<-glmer(presence_absence~scale(lc_coniferous)+
                  scale(lc_mixedwood)+(1|array)+(1|month),
                   data=glm_data,family=binomial)
summary(tree_glm)

plot_model(
  tree_glm,
  type = "est",
  transform = "exp"
)

tidy(tree_glm, effects = "fixed",
     conf.int=TRUE,
     exponentiate=TRUE)


# 6. Intact forest - NO EFFECT
intact_glm<-glmer(presence_absence~scale(intact_forest)+
                  (1|array)+(1|month),
                data=glm_data,family=binomial)
summary(intact_glm)

plot_model(
  intact_glm,
  type = "est",
  transform = "exp"
)

tidy(intact_glm, effects = "fixed",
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


# 8. Days since and Snow Depth - DS_FTF NEGATIVE EFFECT
ftf_depth_glm<-glmer(presence_absence~scale(days_since_ftf)+scale(snow_water_equiv_kgM2)+
                       (1|array)+(1|month),
                     data=glm_data,family=binomial)
summary(ftf_depth_glm)

plot_model(
  ftf_depth_glm,
  type = "est",
  transform = "exp"
)

tidy(ftf_depth_glm, effects = "fixed",
     conf.int=TRUE,
     exponentiate=TRUE)


# 8. Days since and Intact forest - DS_FTF NEGATIVE EFFECT
days_intact_glm<-glmer(presence_absence~scale(days_since_ftf)+scale(intact_forest)+
                       (1|array)+(1|month),
                     data=glm_data,family=binomial)
summary(days_intact_glm)

plot_model(
  days_intact_glm,
  type = "est",
  transform = "exp"
)

tidy(days_intact_glm, effects = "fixed",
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


# 11. Snow depth x Intact - DS_FTF NEGATIVE EFFECT
depth_tree_glm<-glmer(presence_absence~scale(snow_water_equiv_kgM2)*scale(intact_forest)
                  +scale(narrow_lf)+scale(seismic_lines_conventional)+
                  (1|array)+(1|month),data=glm_data,family=binomial)
summary(depth_coni_glm)

plot_model(
  depth_tree_glm,
  type = "est",
  transform = "exp"
)

tidy(depth_tree_glm, effects = "fixed",
     conf.int=TRUE,
     exponentiate=TRUE)


# 11. Days Since FTF x Seismic + Narrow - INTERACTION NO EFFECT
ftf_seismic_narrow_glm<-glmer(presence_absence~scale(days_since_ftf)*scale(seismic_lines_conventional)+
                          scale(narrow_lf)+
                      +(1|array)+(1|month),data=glm_data,family=binomial)
summary(ftf_seismic_narrow_glm)

plot_model(
  ftf_seismic_narrow_glm,
  type = "est",
  transform = "exp"
)

tidy(ftf_seismic_narrow_glm, effects = "fixed",
     conf.int=TRUE,
     exponentiate=TRUE)

plot_model(
  days_seismic_narrow_glm,
  type = "pred",
  terms = c(
    "days_since_ftf",
    "seismic_lines_conventional",
    "narrow_lf"
  )
)


# 11. Days Since FTF x Narrow + Seismic - INTERACTION NO EFFECT
ftf_narrow_seismic_glm<-glmer(presence_absence~scale(days_since_ftf)*scale(narrow_lf)+
                              scale(seismic_lines_conventional)+
                                +(1|array)+(1|month),data=glm_data,family=binomial)
summary(ftf_narrow_seismic_glm)

plot_model(
  ftf_narrow_seismic_glm,
  type = "est",
  transform = "exp"
)

tidy(ftf_seismic_narrow_glm, effects = "fixed",
     conf.int=TRUE,
     exponentiate=TRUE)

plot_model(
  ftf_narrow_seismic_glm,
  type = "pred",
  terms = c(
    "days_since_ftf",
    "seismic_lines_conventional"
  )
)

# 11. Days Since FTF x Intact forest - DS_FTF NEGATIVE AND INTERACTION POSITIVE
ftf_intact_glm<-glmer(presence_absence~scale(days_since_ftf)*scale(intact_forest)
                        +(1|array)+(1|month),data=glm_data,family=binomial)
summary(days_intact_glm)

plot_model(
  days_intact_glm,
  type = "est",
  transform = "exp"
)

tidy(days_intact_glm, effects = "fixed",
     conf.int=TRUE,
     exponentiate=TRUE)

plot_model(
  days_intact_glm,
  type = "pred",
  terms = c(
    "days_since_ftf",
    "intact_forest"
  )
)


# 12. Days since FTF x Snow depth - DS_FTF AND INT NEGATIVE EFFECT
days_depth_glm<-glmer(presence_absence~scale(days_since_ftf)*scale(snow_water_equiv_kgM2)
                       +scale(lc_mixedwood)+scale(narrow_lf)+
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
days_depth_glm<-glmer(presence_absence~scale(days_since_ftf)*scale(snow_water_equiv_kgM2)+
                        (1|array)+(1|month),data=glm_data,family=binomial)
summary(days_depth_glm)

plot_model(
  days_depth_glm,
  type = "est",
  transform = "exp"
)

tidy(days_depth2_glm, effects = "fixed",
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
seismic_depth_glm<-glmer(presence_absence~scale(narrow_lf)*scale(snow_water_equiv_kgM2)+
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
             tree_glm,cumu_glm,depth_tree_glm,days_depth_glm,days_depth2_glm,days_depth2only_glm,seismic_depth_glm)

names(models)<-c("Null", "FTF", "Seismic", "Seismic + FTF", "Seismic + FTF + Depth","Snow", "Climate", "Wide LF", "Disturbance",
                  "Tree", "Cumulative FTF",  "Snow depth x Mixedwood + Narrow LF",
                 "Days Since FTF x Snow Depth","Days Since FTF x Snow Depth 2 + Seismic",
                 "Days Since FTF x Snow Depth 2","Seismic x Snow Depth + FTF")
aictab(models)



models_final<-list(null_glm,ftf_glm,cumu_glm,snow_glm,narrow_glm,seismic_glm,
                   intact_glm,seismic_narrow_glm,days_intact_glm,ftf_depth_glm,
                   days_seismic_narrow_glm,seismic_narrow_depth_glm,
                   ftf_seismic_narrow_glm,ftf_narrow_seismic_glm,
                   ftf_intact_glm,days_depth_glm
                   )

names(models_final)<-c("Null", "Days Since FTF", "Cumulative FTF", "Snow Depth", "Narrow LF", 
                       "Seismic Lines", "Intact Forest", "Seismic + Narrow LF",
                       "Days Since FTF  + Intact Forest", "Days Since FTF + Snow Depth",
                      "Days Since FTF + Seismic + Narrow LF", "Seismic + Narrow LF + Snow Depth",
                      "Days Since FTF x Seismic + Narrow LF", "Days Since FTF x Narrow LF + Seismic",
                       "Days Since FTF x Intact Forest", "Days Since FTF x Snow Depth")

aictab(models_final)


#----VIF----

check_collinearity(days_seismic_narrow_glm)
