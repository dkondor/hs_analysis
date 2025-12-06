### Preprocess Equinox data: convert XLS file to table with interesting variables resolved
### at 100-year intervals

library(readxl)
library(tidyverse)

##!! set the correct location
setwd('~/CSH/HoloSim/hierarchy_model/HS_paper/scripts_final/preprocessing_updated/')


### 1. Read the data + information about polities and variables to use
polities = read.csv('polity_duration.csv')
polities = polities %>% select(NGA, PolID, Start = start_year, End = end_year)

variables = read.csv('variables.csv')

Equinox = read_xlsx("../Equinox2020.05.2023.xlsx")
## fix warfare variables incorrectly categorized for early Cretan polities
Equinox$Subsection[
  Equinox$Polity %in% c("GrCrNPa", "GrCrOPa", "GrCrPre") &
  Equinox$Section == "Warfare variables" &
  (Equinox$Variable %in%  variables$Variable[variables$Section == "Warfare variables"])
] = "Military Technologies"
# filter to only the variables that we are interested in (+ join the variable Type)
SelDat = inner_join(Equinox, variables, by = join_by(Variable, Subsection, Section))
# 34,730 data points remain (out of 47,477)  


# remove some columns that we do not need
SelDat = SelDat %>% select(-Fact.Type, -Date.Note, -Section, -Subsection)


################################################################################
# 2. preprocess variables

# 2.1. preprocess numeric variables

# first, fix problems with the Long walls variable (we will convert it to binary later)
ix1 = is.na(as.numeric(SelDat$Value.From))
SelDat[ix1,] %>% filter(Variable == "Long walls") %>% select(Value.From) %>% unique()
# suspected unknown, unknown, absent, inferred absent
# -> absent and inferred absent should be coded as 0
# -> suspected unknown and unknown should be NA
SelDat$Value.From[SelDat$Variable == "Long walls" &
                    SelDat$Value.From %in% c("absent", "inferred absent")] = "0"
SelDat$Value.From[SelDat$Variable == "Long walls" &
                    SelDat$Value.From %in% c("unknown", "suspected unknown")] = NA

SelDatNum = SelDat %>% filter(Type == "numeric")
SelDatNum$Value.From = as.numeric(SelDatNum$Value.From)
# some errors, check these
tmp1 = (SelDat %>% filter(Type == "numeric"))[is.na(SelDatNum$Value.From),]
# View(tmp1)
# all are numeric variables that are coded as "unknown" or "suspected unknown", we can leave as NA
# + 2 errors:
# NGA  Polity          Variable        Value.From Value.To Date.From Date.To
# 1 Middle Yellow River Valley CnEHan* Polity Population   480000-53869588       NA     126CE   141CE
# 2 Middle Yellow River Valley CnEHan* Polity Population 49150220-49730550       NA     142CE   144CE
# we fix these manually:
SelDatNum$Value.From[SelDatNum$Polity == "CnEHan*" & SelDatNum$Date.From == "126CE" &
                       SelDatNum$ShortName == "PolPop"] = 48000000
SelDatNum$Value.To[SelDatNum$Polity == "CnEHan*" & SelDatNum$Date.From == "126CE" &
                       SelDatNum$ShortName == "PolPop"] = 53869588
SelDatNum$Value.From[SelDatNum$Polity == "CnEHan*" & SelDatNum$Date.From == "142CE" &
                       SelDatNum$ShortName == "PolPop"] = 49150220
SelDatNum$Value.To[SelDatNum$Polity == "CnEHan*" & SelDatNum$Date.From == "142CE" &
                     SelDatNum$ShortName == "PolPop"] = 49730550

# 2.2. preprocess binary variables
SelDatBin = SelDat %>% filter(Type == "binary")

unique(SelDatBin$Value.To) # all NA, as expected
unique(SelDatBin$Value.From) # present, absent + inferred + unknown
# one error: "inferred present 501-551 CE"
#             NGA  Polity                         Variable                  Value.From Value.To Date.From  Date.To Value.Note ShortName   Type
# 1 Orkhon Valley MnRourn Specialized government buildings inferred present 501-551 CE       NA      <NA>     <NA>       list  GovtBldg binary
ix1 = which(SelDatBin$Value.From == "inferred present 501-551 CE")
# correct manually
SelDatBin$Value.From[ix1] = "inferred present"
SelDatBin$Date.From[ix1] = "501CE"
SelDatBin$Date.To[ix1] = "551CE"


SelDatBin$Value.From = case_match(SelDatBin$Value.From,
                      "present" ~ 1,
                      "absent" ~ 0,
                      "inferred present" ~ 0.9,
                      "inferred absent" ~ 0.1,
                      "suspected unkown" ~ NA,
                      "unknown" ~ NA)


# 2.3. put back together
SelDat = rbind(SelDatBin, SelDatNum)
  


################################################################################
# 3. parse dates where given

for(a in c("Date.From", "Date.To")) {
  tmp1 = SelDat[[a]]
  tmp2 = as.numeric(rep(NA,length(tmp1)))
  ix1 = !is.na(tmp1)
  ix2 = which(substr(tmp1[ix1], nchar(tmp1[ix1]) - 2, nchar(tmp1[ix1]) ) == "BCE")
  tmp2[ix1][ix2] = -1 * as.numeric(substr(tmp1[ix1][ix2], 1, nchar(tmp1[ix1][ix2]) - 3))
  ix3 = which(substr(tmp1[ix1], nchar(tmp1[ix1]) - 1, nchar(tmp1[ix1]) ) == "CE")
  ix3 = ix3[!(ix3 %in% ix2)] # since the above matches BCE as well
  tmp2[ix1][ix3] = as.numeric(substr(tmp1[ix1][ix3], 1, nchar(tmp1[ix1][ix3]) - 2))
  SelDat[[a]] = tmp2
}


################################################################################
# 4. Process uncertain and disputed values and ranges
sum(SelDat$Value.Note == "uncertain") # 613
sum(SelDat$Value.Note == "disputed") # 194

sum(SelDat$Value.Note == "uncertain" & !is.na(SelDat$Value.To)) # 0, OK
sum(SelDat$Value.Note == "disputed"  & !is.na(SelDat$Value.To)) # 0, OK
# -> no ranges, we can deal with these by averaging Value.From


Uncrt = SelDat %>% filter(Value.Note == "uncertain")
Uncrt = Uncrt %>% group_by(NGA, Polity, Variable, Date.From, Date.To, ShortName) %>%
  summarise(Value.From = mean(as.numeric(Value.From)))

Disputed = SelDat %>% filter(Value.Note == "disputed")
Disputed = Disputed %>% group_by(NGA, Polity, Variable, Date.From, Date.To, ShortName) %>%
    summarise(Value.From = mean(as.numeric(Value.From)))

SelDat = SelDat %>% filter(!(Value.Note %in% c("disputed", "uncertain")))
# replace ranges with the midpoint
SelDat$Value.From[!is.na(SelDat$Value.To)] = (SelDat$Value.From[!is.na(SelDat$Value.To)] +
                                                SelDat$Value.To[!is.na(SelDat$Value.To)]) / 2.0
SelDat = SelDat %>% select(-Value.To, -Value.Note, -Type)

SelDat = rbind(SelDat, Uncrt, Disputed)  


################################################################################
# 5.  Reshape SelDat into TSDat

TSDat = data.frame()

### 5.1. First, process data that are not time-stamped
SelDatND <- SelDat[is.na(SelDat$Date.From),]
errors <- data.frame()
for(i in 1:nrow(polities)){
  tmin <- ceiling(0.01*min(polities$Start[i]))
  tmax <- floor(0.01*max(polities$End[i]))
  tsdt = data.frame(NGA = polities$NGA[i], PolID = polities$PolID[i],
                    Time = 100*(tmin:tmax))
  for(a in variables$ShortName){
    dt <- SelDatND[SelDatND$Polity==polities$PolID[i] & SelDatND$ShortName==a,]
    if(nrow(dt) == 1) tsdt[a] <- dt$Value.From[1]
    else {
      if(nrow(dt)>1) {
        print(dt)  ####### If more than 1 row, print warning, and add to the errors table
        errors <- rbind(errors, dt)
      }
      else tsdt[a] = NA # not found, i.e. missing value
    }  
  }
  TSDat <- rbind(TSDat, tsdt)
}

errors
# OK, empty


##### 5.2. Next, add time-stamped data
SelDat <- SelDat[!is.na(SelDat$Date.From),]   ### Eliminate data rows that have been processed

# extend data coded for one point for the whole century
ix1 = is.na(SelDat$Date.To)
SelDat$Date.To[ix1] = SelDat$Date.From[ix1] + 49
SelDat$Date.From[ix1] = SelDat$Date.From[ix1] - 49


TSDat1 <- data.frame()

for(i in 1:nrow(polities)) {
  tsdt <- TSDat[TSDat$NGA == polities$NGA[i] & TSDat$PolID == polities$PolID[i],]
  for(a in variables$ShortName){
    for(t in 1:nrow(tsdt)){
      dat <- SelDat[SelDat$NGA == tsdt$NGA[t] & SelDat$Polity == tsdt$PolID[t] 
                    & SelDat$ShortName == a
                    & SelDat$Date.From <= tsdt$Time[t] & SelDat$Date.To >= tsdt$Time[t],]
      if(nrow(dat) >= 1) tsdt[t, a] = mean(dat$Value.From) # there can be multiple values
    }
  }
  TSDat1 <- rbind(TSDat1,tsdt)
}


# sort result by polity and time
TSDat = TSDat1 %>% arrange(NGA, PolID, Time)


###############################################################################
# 6. Postprocessing

# 6.1. Replace NAs with -999 so that we have a numeric value everywhere
TSDat[is.na(TSDat)] = -999

##### 6.2. Flag redundant rows
TSDat$uniq <- "y"
for(i in 2:nrow(TSDat)) {
  if(all( TSDat[i,c(1:2,4:(ncol(TSDat)-1))] == TSDat[(i-1),c(1:2,4:(ncol(TSDat)-1))] ) == TRUE) 
  {TSDat$uniq[i] <- "n"}
}



##### 6.3. Calculate proportion coded
TSDat$PropCoded = 0
for(i in 1:nrow(TSDat)){
  x = sum(TSDat[i,4:(length(TSDat) - 2)] != -999)
  TSDat$PropCoded[i] = round(100 * x / (length(TSDat) - 5), digits=0)
}

# hist(TSDat$PropCoded)
# most are >= 50%
# --> keep only cases with >= 50%
TSDat = TSDat %>% filter(PropCoded >= 50,)


################################################################################
# 7. save the result
write.csv(TSDat, file="TSDat123.csv",  row.names=FALSE)



