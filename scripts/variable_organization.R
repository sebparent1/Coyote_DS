install.packages(c("tidyverse","ggplot2","skimr","dplyr","lubridate"))
library(tidyverse)
library(ggplot2)
library(skimr)
library(dplyr)
library(lubridate)
rm(list=ls())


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
    intact_forest=lc_broadleaf+lc_coniferous+lc_mixedwood
  )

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
  filter(year>=2021,year<=2024)

#Add date column
daily_climate<-daily_climate|>
  mutate(date=as.Date(paste(year,day),format="%Y%j"))

#Normalize site names
daily_climate<-daily_climate|>
  mutate(
    site=gsub("^LU0*([0-9]+)_([0-9]+)$","LU\\1_\\2",site),
    site=gsub("^LU([0-9]+)_([0-9])$","LU\\1_0\\2",site)
  )

unique(daily_climate$site)


#----Snow sorting----

#Combine csv
timelapse_21_24<-bind_rows(timelapse_21,timelapse_22,timelapse_23,timelapse_24)

#Extract snow, site and date info
snow<-timelapse_21_24|>
  select(site,array,snow,datetime,month,year)

#Normalize site names
snow<-snow|>
  mutate(
    site=gsub("^LU0*([0-9]+)_([0-9]+)$","LU\\1_\\2",site),
    site=gsub("^LU([0-9]+)_([0-9])$","LU\\1_0\\2",site)
  )

#Create date column and get one snow value per day
snow<-snow|>
  mutate(
    datetime=as.POSIXct(datetime,
                        format="%Y-%m-%dT%H:%M:%SZ",
                        tz="UTC"),
    date=as.Date(datetime))

snow<-snow|>
  filter(format(datetime,"%H:%M:%S")=="12:00:00")|>
  distinct(site,date,.keep_all=TRUE)


#----Combine snow and DAYMET----

daymet_snow<-snow|>
  left_join(daily_climate,by=c("site","date","array"))

daymet_snow$snow[is.na(daymet_snow$snow)]<-100


#----Trim data to first/last snow (>50 or 100)----

#Sort from first 100 to last 100
daymet_snow_100<-daymet_snow|>
  group_by(site)|>
  mutate(
    first_100=min(datetime[snow==100|snow=="Deep"],na.rm=TRUE),
    last_100=max(datetime[snow==100|snow=="Deep"],na.rm=TRUE)
  )|>
  ungroup()|>
  filter(datetime>=first_100&datetime<=last_100)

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

#Add crust thickness column (# of FTF since last snow or full melt)
daymet_ftf_gt50<-daymet_ftf_gt50|>
  mutate(reset=(snow<50)|(snow==0)|(precip_mm!=0))|>
  mutate(
    snowpack_id=cumsum(reset)
  )

daymet_ftf_gt50<-daymet_ftf_gt50|>
  group_by(snowpack_id)|>
  mutate(
    crust_thickness=cumsum(ftf_event)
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
       presence_absence,max_temp_C,min_temp_C,crust_thickness)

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

#Remove observations (make N/A) for no snow (removes 25 observations)
ftf_gt50_coy<-ftf_gt50_coy|>
  mutate(presence_absence=if_else(snow%in%c("0","<50"),
  NA_integer_,
  presence_absence))

#Remove observations (make N/A) for >5 days since ftf
ftf_gt50_coy<-ftf_gt50_coy|>
  mutate(presence_absence=if_else(days_since_ftf>7,
                                  NA_integer_,
                                  presence_absence))

#Combine coyote and FTF for 100 snow
ftf_100_coy<-daymet_ftf_100|>
  left_join(detect_coy,by=c("site","date"))

ftf_100_coy<-ftf_100_coy|>
  select(site,date,month,snow,days_since_ftf,presence_absence,max_temp_C,min_temp_C,precip_mm)

ftf_100_coy<-ftf_100_coy|>
  mutate(presence_absence=if_else(is.na(presence_absence),0L,1L))


#----Write csv----

covs_final<-ftf_gt50_coy|>
  select(site,array,date,month,presence_absence,snow,snow_water_equiv_kgM2,precip_mm,days_since_ftf
         ,crust_thickness)
covs_final<-covs_final|>
  left_join(covs_buffer|>select(site,cfi_with_harvest,intact_forest),
            by="site")


write.csv()
