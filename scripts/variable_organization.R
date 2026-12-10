install.packages(c("tidyverse","ggplot2","skimr","dplyr","lubridate"))
library(tidyverse)
library(ggplot2)
library(skimr)
library(dplyr)
library(lubridate)


Sys.setenv(TZ = "America/Vancouver")


#---Read data----

daily_climate<-read.csv("data/raw/OSM_DAYMET_daily_site_covariates.csv")

timelapse_21<-read.csv('data/raw/OSM_timelapse_2021.csv') |>select(-leftantler, -rightantler)
timelapse_22<-read.csv('data/raw/OSM_timelapse_2022.csv')|>select(-leftantler, -rightantler)
timelapse_23<-read.csv('data/raw/OSM_timelapse_2023.csv')|>select(-leftantler, -rightantler)
timelapse_24<-read.csv('data/raw/OSM_timelapse_2024.csv')|>select(-leftantler, -rightantler)

detect<-read.csv("data/raw/OSM_independent_detections_2021-2024.csv")

site_covs<-read.csv("data/raw/OSM_site_covariates_2021-2024.csv")


#----Site sorting----


#Create intact forest covariate
site_covs<-site_covs|>
  mutate(
    intact_forest=lc_coniferous+lc_mixedwood
  )

site_covs<-site_covs|>
  mutate(
    wide_lf=roads+seismic_lines_conventional+pipe_trans
  )

site_covs<-site_covs|>
  mutate(
    narrow_lf=trails+seismic_lines_3D)

buffer<-500
covs_buffer<-site_covs|>
  filter(buffer_dist==buffer)

covs_buffer<-covs_buffer|>
  mutate(
    site=gsub("^LU0*([0-9]+)_([0-9]+)$","LU\\1_\\2",site),
    site=gsub("^LU([0-9]+)_([0-9])$","LU\\1_0\\2",site)
  )


#----DAYMET sorting----


#Trim extra years
daily_climate<-daily_climate|>
  filter(year>=2021,year<=2025)

#Add date column
daily_climate<-daily_climate|>
  mutate(date=as.Date(paste(year,day),format="%Y%j"))

#Normalize site names
daily_climate<-daily_climate|>
  mutate(
    site=gsub("^LU0*([0-9]+)_([0-9]+)$","LU\\1_\\2",site),
    site=gsub("^LU([0-9]+)_([0-9])$","LU\\1_0\\2",site)
  )

#Fix leap year Dec 31 2024
dec30<-daily_climate|>
  filter(date==as.Date("2024-12-30"))

jan1<-daily_climate|>
  filter(date==as.Date("2025-01-01"))|>
  select(
    site,
    swe_jan1=snow_water_equiv_kgM2,
    precip_jan1=precip_mm,
    max_temp_jan1=max_temp_C,
    min_temp_jan1=min_temp_C)

dec31<-dec30|>
  rename(
    swe_dec30=snow_water_equiv_kgM2,
    max_temp_dec30=max_temp_C,
    min_temp_dec30=min_temp_C)|>
  left_join(jan1,by="site")|>
  mutate(
    date=as.Date("2024-12-31"),
    day=366,
    
    snow_water_equiv_kgM2=swe_jan1-precip_jan1,
    precip_mm=snow_water_equiv_kgM2-swe_dec30,
    
    max_temp_C=(max_temp_dec30+max_temp_jan1)/2,
    min_temp_C=(min_temp_dec30+min_temp_jan1)/2)|>
  select(names(daily_climate))

daily_climate<-bind_rows(
  daily_climate,
  dec31)|>
  arrange(site,date)


#----Snow sorting----


#Combine csv
timelapse_21_24<-bind_rows(timelapse_21,timelapse_22,timelapse_23,timelapse_24)

#Extract snow, site and date info
snow<-timelapse_21_24|>
  select(site,array,snow,datetime,month,year)

#Trim years
snow<-snow|>
  filter(year>=2021,year<=2025)

#Normalize site names
snow<-snow|>
  mutate(
    site=gsub("^LU0*([0-9]+)_([0-9]+)$","LU\\1_\\2",site),
    site=gsub("^LU([0-9]+)_([0-9])$","LU\\1_0\\2",site)
  )

#Create date column and get one snow value per day
snow<-snow|>
  mutate(
    datetime=ifelse(
      grepl("T",datetime),
      as.character(
        as.POSIXct(datetime,
                   format="%Y-%m-%dT%H:%M:%SZ",
                   tz="UTC")),
      as.character(
    as.POSIXct(datetime,
                        format="%Y-%m-%d %H:%M:%S",
                        tz="UTC"))),
datetime=as.POSIXct(datetime,
                    tz="UTC"),
date=as.Date(datetime))
      

snow<-snow|>
  mutate(
    hour_diff=abs(hour(datetime)+minute(datetime)/60-12)
  )|>
  group_by(site,date)|>
  slice_min(hour_diff,n=1,with_ties=FALSE)|>
  ungroup()

#Fix NA row
snow<-snow|>
  mutate(site=replace(site,
                      is.na(site)&date==as.Date("2023-04-08"),
                      "LU1_46"),
         array=replace(array,is.na(site)&date==as.Date("2023-04-08"),
                       "LU1"))


#----Combine snow and DAYMET----


daymet_snow<-snow|>
  left_join(daily_climate,by=c("site","date"))


#----Trim data to first/last snow (>50 or 100)----


#Sort from first 100 to last 100
daymet_snow_100<-daymet_snow|>
  mutate(
    snow_chr=trimws(as.character(snow)),
    is_deep=snow_chr=="Deep",
    is_100=snow_chr=="100",
    snow_season_100=is_deep|is_100
  )|>
  group_by(site)|>
  mutate(  
    first_100=min(datetime[snow_season_100],na.rm=TRUE),
    last_100=max(datetime[snow_season_100],na.rm=TRUE)
  )|>
  ungroup()|>
  filter(datetime>=first_100&datetime<=last_100)

daymet_snow_100$snow[is.na(daymet_snow_100$snow)]<-100

#Sort from first >50 to last >50
daymet_snow_gt50<-daymet_snow|>
  mutate(
    snow_chr=trimws(as.character(snow)),
    is_deep=snow_chr=="Deep",
    is_100=snow_chr=="100",
    is_gt50=snow_chr==">50",
    snow_season_5050=is_deep|is_100|is_gt50
  )|>
  group_by(site)|>
  mutate(  
    first_50=min(datetime[snow_season_5050],na.rm=TRUE),
    last_50=max(datetime[snow_season_5050],na.rm=TRUE)
  )|>
  ungroup()|>
  filter(datetime>=first_50&datetime<=last_50)

daymet_snow_gt50$snow[is.na(daymet_snow_gt50$snow)]<-100

#Add array column
daymet_snow_gt50<-daymet_snow_gt50|>
  rename(array=array.x)

daymet_snow_100<-daymet_snow_100|>
  rename(array=array.x)


#----Freeze thaw event ID----


#ID FTF and create days since FTF column (resets if snow <50)
#Snow cover: 100
daymet_ftf_100<-daymet_snow_100|>
  mutate(
    winter_year=if_else(month(date) >= 10 ,year(date),year(date)-1),
    winter=month(date)%in%c(10,11,12,1,2,3,4),
    freeze=min_temp_C<0,
    thaw=max_temp_C>0,
    ftf_event=as.integer(
      winter&
        freeze&lag(thaw,default=FALSE)
    ),
    snow_reset=snow=="100"|snow==0
  )|>
  group_by(site,winter_year)|>
  mutate(
    idx=row_number(),
    last_event_idx=if_else(snow_reset,0L,
                           cummax(if_else(ftf_event==1,idx,0L))),
    days_since_ftf=if_else(last_event_idx==0,NA_integer_, idx-last_event_idx)
  )|>
  ungroup()

#Snow cover: >50
#Not working???
daymet_ftf_gt50<-daymet_snow_gt50|>
  mutate(
    winter_year=if_else(month(date) >= 10 ,year(date),year(date)-1),
    winter=month(date)%in%c(10,11,12,1,2,3,4),
    freeze=min_temp_C<0,
    thaw=max_temp_C>0,
    ftf_event=as.integer(
      winter&
        freeze&lag(thaw,default=FALSE)
    ),
    snow_reset=snow=="<50"|snow==0
    )|>
  group_by(site,winter_year)|>
  mutate(
    idx=row_number(),
    last_event_idx=if_else(snow_reset,0L,
      cummax(if_else(ftf_event==1,idx,0L))),
    days_since_ftf=if_else(last_event_idx==0,NA_integer_, idx-last_event_idx)
  )|>
  ungroup()


#Working one I think
daymet_ftf_gt50<-daymet_snow_gt50|>
  mutate(
    winter_year=if_else(month(date>=10,
                          year(date),
                          year(date)-1),
    winter=month(date)%in% c(10,11,12,1,2,3,4),
    freeze=min_temp_C<0,
    thaw=max_temp_C>0,
    ftf_event=winter&
      freeze&
      lag(thaw,default=FALSE),
    snow_reset=snow %in%c("0","<50")
  ))|>
  group_by(site,winter_year)|>
  mutate(
    snowpack_id=cumsum(snow_reset)
  )|>
  group_by(site,winter_year,snowpack_id)|>
  mutate(
    idx=row_number(),
    last_event_idx =cummax(
      if_else(ftf_event, idx,0L)
    ),
    days_since_ftf=if_else(
      last_event_idx==0,
      NA_integer_,
      idx-last_event_idx
    ))|>
  ungroup()

daymet_ftf_gt50 <- daymet_ftf_gt50 |>
  filter(site != "LU14_74")

#Add cumulative FTF column (# of FTF since last snow or full melt)
daymet_ftf_gt50<-daymet_ftf_gt50|>
  group_by(site,winter_year)|>
  mutate(
    reset=snow %in%c("0","<50")|precip_mm!=0,
    snowpack_id=cumsum(reset)
  )|>
  group_by(site,winter_year,snowpack_id)|>
  mutate(
    cumulative_ftf=cumsum(ftf_event)
  )|>
  ungroup()


#----Coyote detection sorting----

#Add date column
detect<-detect|>
  mutate(
    datetime=as.POSIXct(datetime,
                        format="%Y-%m-%dT%H:%M:%SZ",
                        tz="UTC"),
    date=as.Date(datetime))

#Remove non-coyote observations and make it daily
detect_coy<-detect|>
  filter(species=="coyote")|>
  group_by(site,date,array)|>
  summarise(presence_absence=1,.groups="drop")

#Combine coyote and FTF for >50 snow
ftf_gt50_coy<-daymet_ftf_gt50|>
  left_join(detect_coy,by=c("site","date","array"))

ftf_gt50_coy<-ftf_gt50_coy|>
select(site,array,date,month,snow,snow_water_equiv_kgM2,precip_mm,days_since_ftf,
       presence_absence,max_temp_C,min_temp_C,cumulative_ftf)

ftf_gt50_coy<-ftf_gt50_coy|>
  mutate(presence_absence=if_else(is.na(presence_absence),0L,1L))

ftf_gt50_coy <- ftf_gt50_coy|>
  mutate(
    next_dsf = lead(days_since_ftf),
    rule1 = days_since_ftf == 0 & next_dsf == 0,
    rule2 = days_since_ftf > 0 & next_dsf == 0,
    ftf_length = case_when(
      rule1 ~ 0,
      rule2 ~ days_since_ftf,
      TRUE ~ NA_real_
    ))

#Remove observations (make N/A) for no snow
ftf_gt50_coy<-ftf_gt50_coy|>
  mutate(presence_absence=if_else(snow%in%c("0","<50"),
  NA_integer_,
  presence_absence))

#Remove observations (make N/A) for >30 days since ftf
ftf_gt50_coy<-ftf_gt50_coy|>
  mutate(presence_absence=if_else(days_since_ftf>30,
                                  NA_integer_,
                                  presence_absence))

#Combine coyote and FTF for 100 snow
ftf_100_coy<-daymet_ftf_100|>
  left_join(detect_coy,by=c("site","date"))

ftf_100_coy<-ftf_100_coy|>
  select(site,date,month,snow,days_since_ftf,presence_absence,max_temp_C,min_temp_C,precip_mm)

ftf_100_coy<-ftf_100_coy|>
  mutate(presence_absence=if_else(is.na(presence_absence),0L,1L))

sum(covs_final$presence_absence==1,na.rm=TRUE)

rm(covs_final)
#----Final dataframe----
covs_final<-ftf_gt50_coy|>
  select(site,array,date,month,presence_absence,snow,snow_water_equiv_kgM2,precip_mm,days_since_ftf
         ,cumulative_ftf)
covs_final<-covs_final|>
  left_join(covs_buffer|>select(site,seismic_lines_conventional,seismic_lines_3D,trails,
                                seismic_total,roads,cfi_with_harvest,lc_coniferous,
                                ,wide_lf,intact_forest,pipe_trans,narrow_lf,lc_broadleaf,
                                lc_mixedwood,trails),
            by="site")



