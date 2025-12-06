############   2AggrAvg.R aggregates TSDat into AggrDat, uses averages; single imputation on averages.
###                     takes TSDat123.csv from 1ProcDat.R as input
#

library(tidyverse)

##!! set the correct location
setwd('~/CSH/HoloSim/hierarchy_model/HS_paper/scripts_final/preprocessing_updated/')

############################## 1. Get data ###############################################
TSDat <- read.table('TSDat123.csv', sep=",", header=TRUE, stringsAsFactors = FALSE)

# 1.1. Add llamas manually
TSDat$Llama <- 0
TSDat$Llama[TSDat$NGA == "Cuzco"] <- 1   ### "Other" animal = Llama
  

{#################################### 2. Aggregate variables into CCs ###########################
  AggrSCDat <- data.frame(NGA=TSDat$NGA, PolID=TSDat$PolID, Time=TSDat$Time,
                          Pop=NA, Terr=NA, Cap=NA, Hier=NA, Gov=NA, Infra=NA, Info=NA, Money=NA, Hier4=NA)
  for(i in 1:nrow(TSDat)){
    if(TSDat$PolPop[i] != -999){AggrSCDat$Pop[i] <- log10(TSDat$PolPop[i])}       ### Pop
    if(TSDat$PolTerr[i] != -999){AggrSCDat$Terr[i] <- log10(TSDat$PolTerr[i])}    ### Terr 
    if(TSDat$CapPop[i] != -999){AggrSCDat$Cap[i] <- log10(TSDat$CapPop[i])}       ### Cap
    
    dt <- subset(TSDat, select = c(SettlHier,AdmLev,MilLev))[i,]                  ### Hier = avg_mv(Settl, Adm, Mil)
    dt <- dt[dt != -999]
    if(length(dt) > 0){AggrSCDat$Hier[i] <- mean(dt)}                             
    
    dt <- subset(TSDat, select = c(SettlHier,AdmLev,MilLev,ReligLev))[i,]         ### Hier4 = avg_mv(Settl, Adm, Mil, Relig)
    dt <- dt[dt != -999]
    if(length(dt) > 0){AggrSCDat$Hier4[i] <- mean(dt)}                         
    
    dt <- subset(TSDat, select = c(ProfOfficer, ProfSoldier, ProfPriest,FullTBur,ExamSyst,MeritProm,GovtBldg,
                                   Court,LegCode,Judge,Lawyer))[i,]
    if(dt$ExamSyst == -999){dt$ExamSyst <- 0}               # Strong evidence needed
    if(dt$MeritProm == -999){dt$MeritProm <- 0}             # Strong evidence needed
    dt <- dt[dt != -999]
    if(length(dt) > 0){AggrSCDat$Gov[i] <- mean(dt)}                             ### Gov = avg_strong
    
    dt <- subset(TSDat, select = c(Irrigation,WaterSuppl,Market,FoodStor,Road,Bridge,Canal,Port,Mine,
                                   Courier,PostStation,PostService))[i,]
    dt <- dt[dt != -999]
    if(length(dt) > 0){AggrSCDat$Infra[i] <- mean(dt)}                           ### Infra = avg_mv
    
    dt <- subset(TSDat, select = c(Mnemonic, NonWRecord, Script, WRecord, Lists, Calendar, 
                                   SacrTxt, ReligLit, PractLit, History, Philosophy, SciLit, Fiction))[i,]
    dt[dt == -999] <- 0
    AggrSCDat$Info[i] <- sum(dt)/ncol(dt)                                        ### Info = avg_strong
    
    dt <- subset(TSDat, select = c(Article, Token, PrecMetal, ForCoin, IndigCoin, PaperCurr))[i,]
    if(!all(dt == -999)){AggrSCDat$Money[i] <- max(dt*1:6)/6}
  }
}

{##################### 3. Aggregate variables into WCs ##################################################
  WarDat <- data.frame(NGA=TSDat$NGA, PolID=TSDat$PolID, Time=TSDat$Time,
                       Metal=0, Project=0, Weapon=0, Animal=0, Armor=0, Defense=0)
  for(i in 1:nrow(TSDat)){
    dt <- subset(TSDat, select = c(Copper,Bronze,Iron,Steel))[i,]                        ### Metal
    for(j in 1:length(dt)){if(dt[j]==-999){dt[j] <- 0}}  ### Missing == absent
    WarDat$Metal[i] <- max(dt*1:4)
    dt <- subset(TSDat, select = c(Javelin, Atlatl, Sling, SelfBow, CompBow, Crossbow, TensSiege,
                                   SlingSiege, Artillery, HandGun))[i,]                  ### Projectiles
    for(j in 1:length(dt)){if(dt[j]==-999){dt[j] <- 0}}  
    WarDat$Project[i] <- max(dt*1:10)
    dt <- subset(TSDat, select = c(WarClub, BattleAxe, Dagger,Sword,Spear,Polearm))[i,]  ### Weapon
    for(j in 1:length(dt)){if(dt[j]==-999){dt[j] <- 0}}  
    WarDat$Weapon[i] <- sum(dt)
    dt <- subset(TSDat, select = c(Donkey, Llama, Camel, Elephant, Horse))[i,]           ### Animal 
    for(j in 1:length(dt)){if(dt[j]==-999){dt[j] <- 0}}  
    WarDat$Animal[i] <- max(dt*c(1,1,2,2,3))
    dt <- subset(TSDat, select = c(WoodArmor, LeathArmor, Chainmail, ScaleArmor, LaminArmor, PlateArmor,
                                   Shield, Helmet, Breastplate, LimbProt))[i,]           ### Armor
    for(j in 1:length(dt)){if(dt[j]==-999){dt[j] <- 0}}  
    WarDat$Armor[i] <- max(dt[1:6]*c(1,2,3,3,4,4)) + sum(dt[7:10])
    dt <- subset(TSDat, select = c(DefPosition, Rampart, NonMStone, Palisade, StoneWall, Ditch, Moat, 
                                   FortCamp, ComplxFort, ModernFort, LongWall))[i,]      ### Defense
    for(j in 1:length(dt)){if(dt[j]==-999){dt[j] <- 0}}  
    WarDat$Defense[i] <- max(dt[1:5]*1:5) + max(dt[6:7]*1:2) + sum(dt[8:10]) + (dt[11]>0)
  }
}

{########################## 4. Construct MSP ##################################################
  MSPDat <- subset(TSDat, select = c(NGA,PolID,Time,PrimaryMSP,CertainMSP,BroadMSP,TargetedMSP,RulerMSP,ElitesMSP,CommonersMSP))
  MSPDat$MSP <- NA
  for(i in 1:nrow(MSPDat)){
    if(MSPDat$PrimaryMSP[i] != -999){ # note: if PrimaryMSP is coded, all others are also coded
      dt <- MSPDat[i,4:10]
      dt[dt==0.9] <- 1 # inferred present (note: present is already coded as 1)
      dt[dt==0.5] <- 0.75 # disputed or transition
      dt[dt==0.1] <- 0.5 # inferred absent
      dt[dt==0] <- 0.5 # absent
      MSPDat$MSP[i] <- prod(dt)
    }
  }
}

{################################ 5. Add the rest of variables ####################################
  AggrDat = AggrSCDat
  
  ### Add ReligLev and HeredStatus and replace -999 with NA
  AggrDat$ReligLev <- TSDat$ReligLev
  AggrDat$HeredStatus <- TSDat$HeredStatus
  AggrDat$ReligLev[AggrDat$ReligLev == -999] = NA
  AggrDat$HeredStatus[AggrDat$HeredStatus == -999] = NA
  
  AggrDat <- cbind(AggrDat, subset(WarDat, select = -c(NGA,PolID,Time)))

  ### Add Religion data (MSP)
  AggrDat$MSP <- MSPDat$MSP
  
  # note which rows are unique
  AggrDat$uniq <- TSDat$uniq
}


{##################### 6. Single Imputation using averaged data 
  # only use unique data points
  ix1 = (AggrDat$uniq == "y")
  
  imp_cols = c(
    # imputed columns
    "Pop", "Terr", "Cap", "Hier", "Infra", "Money", "ReligLev", "HeredStatus", "MSP",
    # additional predictors (these do not have NAs)
    "Gov", "Info")
  
  dat = AggrDat %>% filter(ix1) %>% select({imp_cols})
  ImpDat <- dat
  
  for(j in 1:length(dat[1,])){
    for(i in 1:length(dat[,1])){
      if(is.na(dat[i,j])==TRUE){
        index <- c(1:length(dat[1,]))
        index <- index[is.na(dat[i,])==FALSE]
        RegrDat <- dat[,c(j,index)]
        RegrDat <- RegrDat[is.na(RegrDat[,1])==FALSE,]
        fit <- lm(RegrDat)
        Pval <- summary(fit)$coefficients[,4]
        Pval <- Pval[-1]
        if (all((Pval < 0.05)==FALSE)){Pval[Pval==min(Pval)] <- 0.01}
        index <- index[Pval < 0.05] 
        RegrDat <- dat[,c(j,index)]
        RegrDat <- RegrDat[is.na(RegrDat[,1])==FALSE,]
        fit <- lm(RegrDat)         
        predictors <- dat[i,c(j,index)]
        predictors[1] <- 1
        coeff <- coefficients(fit)
        ImpDat[i,j] <- sum(coeff*predictors)
      }
    }
  }
  
  # create imputed dataset
  # we take existing values from AggrDat
  ImpSCDat = AggrDat %>% select(NGA, PolID, Time, {imp_cols}, uniq)
  # fill out the computed values for unique cases
  ImpSCDat[ix1, imp_cols] = ImpDat
  
  # update the non-unique values
  for(i in which(!ix1)) {
    # sanity checks
    if(i == 1) stop("First row must be unique!")
    if(ImpSCDat$PolID[i-1] != ImpSCDat$PolID[i]) stop("Polity does not match!")
    if(ImpSCDat$Time[i-1] + 100 != ImpSCDat$Time[i]) stop("Time sequence does not match!")
    # update the value
    ImpSCDat[i, imp_cols] = ImpSCDat[i-1, imp_cols]
  }

  # check that everything worked
  if(sum(is.na(ImpSCDat)) > 0) stop("Not all data imputed!")
}

{##################### 7. Calculate composite Scale and NonScale
  # only use unique data points
  ix1 = (ImpSCDat$uniq == "y") # actually this will be the same as ix1 above
  tmp1 = ImpSCDat[ix1,]
  
  # 7.1. Construct Scale (scaled),  omitting Hier
  pca1 = prcomp(tmp1 %>% select(Pop, Terr, Cap), scale=TRUE)
  tmp1$Scale = predict(pca1)[,1]
  fit1 = lm(Scale ~ Pop, tmp1)
  tmp1$Scale = (tmp1$Scale - fit1$coefficients[1])/fit1$coefficients[2] ### SPC1 is scaled as log Polity Population
  
  # 7.2. Construct NonScale
  pca2 = prcomp(tmp1 %>% select(Infra, Info, Money), scale=TRUE)
  tmp1$NonScale = predict(pca2)[,1] + 3.1 ### Scale to min = 0
  
  # 7.3. add back the results
  ImpSCDat$Scale = NA
  ImpSCDat$NonScale = NA
  
  # for unique data points
  ImpSCDat$Scale[ix1] = tmp1$Scale
  ImpSCDat$NonScale[ix1] = tmp1$NonScale
  
  # for non-unique data points
  for(i in which(!ix1)) {
    # sanity check
    if(i == 1) stop("First row must be unique!")
    if(ImpSCDat$PolID[i-1] != ImpSCDat$PolID[i]) stop("Polity does not match!")
    if(ImpSCDat$Time[i-1] + 100 != ImpSCDat$Time[i]) stop("Time sequence does not match!")
    # fill out the values
    ImpSCDat$Scale[i] = ImpSCDat$Scale[i-1]
    ImpSCDat$NonScale[i] = ImpSCDat$NonScale[i-1]
  }
  
  # final check
  if(sum(is.na(ImpSCDat[c("Scale", "NonScale")]))) stop("Not all values filled!")
}



# 8. save the results
# note: we rename AggrDat to AggrSCWarRelig to be more descriptive
AggrSCWarRelig = AggrDat
save(AggrSCWarRelig, ImpSCDat, TSDat, file = "../TableData.Rdata")



