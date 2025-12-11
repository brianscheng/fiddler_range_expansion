##################################
### In situ buoy data download ###
##################################

### Damariscotta, ME
# Buoy ID: 44033
# Owner: Northeastern Regional Association of Coastal Ocean Observing Systems
# Years: 2004-2008, 2011-2021
for(q in 2007:2008){
  download.file(paste0("https://www.ndbc.noaa.gov/station_history.php?station=44013",q,".txt.gz"),
                destfile = paste0("./PLD/Data/SST_buoy/DM_",q,".txt.gz"))
}

### Boston, MA
# Buoy ID: 44013
# Owner: ## Downloaded from NERR website ###
# Years: 2002-2022
# Winter data (2019-2022) here:
for(q in 2002:2022){
  download.file(paste0("https://www.ndbc.noaa.gov/data/historical/stdmet/44013h",q,".txt.gz"),
                destfile = paste0("./PLD/Data/SST_buoy/North_",q,".txt.gz"))
}
#load data
columns<-c('YYYY','MM','DD','hh', 'WD','WSPD','GST','WVHT','DPD','APD','MWD','BAR','ATMP','WTMP','DEWP','VIS','TIDE')
boston<-data.frame(matrix(nrow = 0, ncol = length(columns)))
colnames(boston)<-columns

for(i in 2002:2004){
    x<-read.table(paste0('./PLD/Data/SST_buoy/North_',i,'.txt'), header = T, col.names = columns)
    boston<-rbind(boston,x)
}
#of course NOAA added a minutes column in 2005, so we need to add minutes column before we can move on

boston<-boston %>% 
  mutate(mm=NA)
columns<-c('YYYY','MM','DD','hh','mm','WD','WSPD','GST','WVHT','DPD','APD','MWD','BAR','ATMP','WTMP','DEWP','VIS','TIDE') #adding minutes column 
for(i in 2005:2022){
  x<-read.table(paste0('./PLD/Data/SST_buoy/North_',i,'.txt'), header = T, col.names = columns)
  boston<-rbind(boston,x)
}
head(boston)
tail(boston)

str(boston)
boston$year<-as.integer(boston$YYYY)
boston$month<-as.integer(boston$MM)
boston$hour<-as.integer(boston$hh)
boston$minute<-as.integer(boston$mm)
boston$sst<-boston$WTMP

boston<-boston %>% 
  select(year, month, hour, minute, sst) %>% 
  filter(month>4&month<9)


#only interseted in summer months, May-September


### Woods Hole, MA
# Buoy ID: BZBM3
# Owner: NOAA
# Years: 2004-2021
for(q in 2004:2021){
  download.file(paste0("https://www.ndbc.noaa.gov/data/historical/stdmet/bzbm3h",q,".txt.gz"),
                destfile = paste0("./Re_analysis_2023/PopGen/environment_data/In_situ/WH_",q,".txt.gz"))
}

### Connecticut, CT
# Buoy ID: NLNC3
# Owner: NOAA
# Years:2004-2021
for(q in 2004:2021){
  download.file(paste0("https://www.ndbc.noaa.gov/data/historical/stdmet/nlnc3h",q,".txt.gz"),
                destfile = paste0("./Re_analysis_2023/PopGen/environment_data/In_situ/CT_",q,".txt.gz"))
}

### Delaware Bay, DE
# Buoy ID: SJSN4
# Owner: NOAA
# Years: 2006-2021
for(q in 2006:2021){
  download.file(paste0("https://www.ndbc.noaa.gov/data/historical/stdmet/sjsn4h",q,".txt.gz"),
                destfile = paste0("./Re_analysis_2023/PopGen/environment_data/In_situ/DB_",q,".txt.gz"))
}

### Oyster, VA
# Buoy ID: KPTV2
# Owner: NOAA NOS
# Years 2005-2021
for(q in 2005:2021){
  download.file(paste0("https://www.ndbc.noaa.gov/data/historical/stdmet/kptv2h",q,".txt.gz"),
                destfile = paste0("./Re_analysis_2023/PopGen/environment_data/In_situ/OY_",q,".txt.gz"))
}

### Beaufort, NC
# Buoy ID: BFTN7
# Owner: NOAA
# Years: 2005-2021
for(q in 2005:2021){
  download.file(paste0("https://www.ndbc.noaa.gov/data/historical/stdmet/bftn7h",q,".txt.gz"),
                destfile = paste0("./Re_analysis_2023/PopGen/environment_data/In_situ/BF_",q,".txt.gz"))
}

### Hoop Pole, NC
# Buoy ID:
# Owner: ### SAME AS BEAUFORT?

### Folly Beach, SC
# Buoy ID: CHTM3
# Owner: NOAA
# Years: 2012-2021
for(q in 2012:2021){
  download.file(paste0("https://www.ndbc.noaa.gov/data/historical/stdmet/chts1h",q,".txt.gz"),
                destfile = paste0("./Re_analysis_2023/PopGen/environment_data/In_situ/FB_",q,".txt.gz"))
}

### Skidaway, GA
# Buoy ID: FPKG1
# Owner: NOAA NOS
# Years: 2005-2021
for(q in 2005:2021){
  download.file(paste0("https://www.ndbc.noaa.gov/data/historical/stdmet/fpkg1h",q,".txt.gz"),
                destfile = paste0("./Re_analysis_2023/PopGen/environment_data/In_situ/SK_",q,".txt.gz"))
}

### Wilapa, WA
# Buoy ID: TOKW1
# Owner: NOAA NOS
# Years: 2005-2021
for(q in 2005:2021){
  download.file(paste0("https://www.ndbc.noaa.gov/data/historical/stdmet/tokw1h",q,".txt.gz"),
                destfile = paste0("./Re_analysis_2023/PopGen/environment_data/In_situ/WP_",q,".txt.gz"))
}

### Humboldt, CA
# Buoy ID: HBYC1
# Owner: NOS
# Years: 2005-2021
#for(q in 2005:2021){
#  download.file(paste0("https://www.ndbc.noaa.gov/data/historical/stdmet/hbyc1h",q,".txt.gz"),
#                destfile = paste0("./Re_analysis_2023/PopGen/environment_data/In_situ/HM_",q,".txt.gz"))
#}
## DOWNLOADED CLOSER DATA FROM WIYOT TRIBE WATER MONITORING SITE (2006-2016)


### Tomales, CA
# Buoy ID: tbb
# Owner: Bodega Ocean Observing Node
# Years: 2013-2021
for(q in 2013:2021){
  download.file(paste0("https://boonproducts.ucdavis.edu/data/tbb/seawater_temperature/tbb_seawater_temperature_",q,"_daily.csv"),
                destfile = paste0("./Re_analysis_2023/PopGen/environment_data/In_situ/TO_",q,".csv"))
}

### Richardson Bay, CA
# Buoy ID: FP
# Owner: Bodega Ocean Observing Node
# Years: 2010-2022
for(q in 2010:2022){
  download.file(paste0("https://boonproducts.ucdavis.edu/data/fp/seawater_temperature/fp_seawater_temperature_",q,"_daily.csv"),
                destfile = paste0("./Re_analysis_2023/PopGen/environment_data/In_situ/RB_",q,".txt.gz"))
}

### Coyote Point, CA
# Buoy ID: RTYC1
# Owner: NOAA NOS
# Years: 2005-2021
for(q in 2005:2021){
  download.file(paste0("https://www.ndbc.noaa.gov/data/historical/stdmet/rtyc1h",q,".txt.gz"),
                destfile = paste0("./Re_analysis_2023/PopGen/environment_data/In_situ/CP_",q,".txt.gz"))
}
