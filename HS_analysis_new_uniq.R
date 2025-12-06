# HS_analysis_new_uniq.R -- script to analyze human sacrifice dataset and test hypotheses
# about explanatory factors by logistic regressions.
# This script performs the analysis and generates the figures in the main text of
# the paper and Section ?? of the SI.
#
# Version with my proposed handling of the uniq flag

# basic setup
library(ggplot2)
library(ggpubr) # for ggarrange
library(tidyverse)

# !! TODO: set the correct path !!
setwd('~/CSH/HoloSim/hierarchy_model/HS_paper/scripts_final/')
# output directory for figures
outdir = "paper_figs_20250814/"
dir.create(outdir)


################################################################################
# 1. Load and preprocess Equinox data

# 1.1. load the dataset
load("TableData.Rdata") # new dataset
# this loads: 
# AggrSCWarRelig -- 22 columns -- TODO: remove Agri from the name?
# ImpSCDat -- 17 columns
# TSDat -- 108 columns
# all are 1,185 rows

# 1.2. basic preparation
# merge interesting columns + also calculate MilTech in line
AggrDat = inner_join(
  ImpSCDat %>% select(PolID, Time, Pop, Terr, Cap, Hier, Gov, Infra,
                      Info, Money, HeredStatus, MSP, Scale, NonScale),
  AggrSCWarRelig %>%
    mutate(MilTech = Metal + Project + Weapon + Animal + Armor + Defense) %>% 
    select(PolID, Time, MilTech),
  by = join_by(PolID, Time)
)
# 1,185 rows in total


################################################################################
# 2. Add human sacrifice data

resolve = 0.5 ### Value to resolve uncertainty or transitions

# 2.1. load HS dataset
HSDat <- read.table('human_sacrifice 30 May 2024.csv', sep="|", stringsAsFactors = 	FALSE, header=TRUE)
# 357 rows, 12 columns, important one is human_sacrifice_abbr
HSDat$is_disputed = as.logical(HSDat$is_disputed)
sum(is.na(HSDat$is_disputed)) # 0, OK

# 2.2. join with Equinox -- note: this will have duplicates for disputed cases
tmp1 = inner_join(
  AggrDat %>% select(PolID, Time),
  HSDat %>% select(polity_old_ID, year_from, year_to, human_sacrifice_abbr, is_disputed),
  by = join_by(
    PolID == polity_old_ID,
    between(Time, year_from, year_to)
  ))
# 893 rows

# 2.3. check that only disputed values have duplicates
tmp2 = tmp1 %>% group_by(PolID, Time) %>%
  summarise(n = length(PolID), disp_vals = length(unique(is_disputed)), any_disputed = any(is_disputed))

sum(tmp2$disp_vals > 1) # 0, OK
sum(tmp2$n > 2) # 0, OK
sum(tmp2$n == 1 & tmp2$any_disputed) # 0, OK
sum(tmp2$n == 2 & !tmp2$any_disputed) # 0, OK
tmp2 %>% group_by(n, any_disputed) %>% count()
# OK, 48 disputed cases

# 2.4. assign values to non-disputed cases
tmp11 = tmp1 %>% filter(is_disputed == FALSE)
unique(tmp11$human_sacrifice_abbr)
# "A"   "U"   "P"   "A~P" "P~A"
tmp11$HS = case_match(tmp11$human_sacrifice_abbr,
                      "A" ~ 0,
                      "P" ~ 1,
                      "A~P" ~ resolve,
                      "P~A" ~ resolve,
                      "U" ~ NA)

# 2.5. handle disputed cases
tmp12 = tmp2 %>% filter(any_disputed) %>% select(PolID, Time)
tmp12$HS = resolve

# 2.6. add back to the full dataset
AggrDat = inner_join(AggrDat, rbind(
  tmp11 %>% select(PolID, Time, HS),
  tmp12
),
by = c("PolID", "Time")
)
# 845 rows remain, 302 NA


AggrDat = AggrDat %>% filter(!is.na(HS))
# 577 remain





# 2.7. save this dataset for later
save(AggrDat, file="AggrDat_20250814.Rdata")




################################################################################
# 3. Create figures

# 3.1. Fig1 inset -- HS over time
tmin = -4000 # limit to between 4,000 BCE and
tmax = 2000 # 2,000 CE
bw = 500 # binwidth

tmp1 = AggrDat %>% select(Time, HS) %>% filter(Time >= tmin, Time <= tmax)
tmp1$bin = tmp1$Time - (tmp1$Time %% bw) + bw / 2
tmp2 = tmp1 %>% group_by(bin) %>% summarise(HS = mean(HS), cnt = n())

p1 = ggplot(tmp2) + geom_col(aes(x=bin, y=HS), width = 400, fill = "blue")
p1 = p1 + geom_text(aes(x=bin, label=cnt), y=0.67, size=2)
p1 = p1 + scale_y_continuous(limits=c(0,0.7))
p1 = p1 + theme_bw(6)
p1 = p1 + xlab("Year BCE/CE") + ylab("HS incidence")
ggsave(paste0(outdir, "/fig1_inset.pdf"), p1, width=2.5, height=1.25)
ggsave(paste0(outdir, "/fig1_inset.png"), p1, width=2.5, height=1.25, dpi=300)



# helper for creating figures
create_one_plot = function(data, varname, xlab1, norm = FALSE) {
  tmp1 = data[c(varname, "HS")]
  names(tmp1)[1] = "x"
  if(norm) {
    tmp1$x = tmp1$x - min(tmp1$x)
    tmp1$x = tmp1$x / max(tmp1$x)
  }
  
  min1 = min(tmp1$x)
  max1 = max(tmp1$x)
  bw = (max1 - min1) / 10
  
  tmp1$bin = ((tmp1$x - min1) %/% bw)
  tmp2 = tmp1 %>% group_by(bin) %>% summarise(p = mean(HS), cnt = n())
  tmp2$dp = sqrt(tmp2$p * (1.0 - tmp2$p) / tmp2$cnt)
  tmp2$bin = min1 + (tmp2$bin + 0.5) * bw
  
  p1 = ggplot(tmp2) + geom_ribbon(aes(x = bin, ymin = p - dp, ymax = p + dp),
                                  fill = "#3070ff", alpha = 0.4)
  p1 = p1 + geom_line(aes(x = bin, y = p), color = "blue")
  p1 = p1 + geom_text(aes(x = bin, label = cnt), y = 0.86, size = 2)
  p1 = p1 + scale_y_continuous(limits = c(-0.02, 0.86))
  p1 = p1 + theme_bw(6) + xlab(xlab1) + ylab("HS incidence")
  if(norm) {
    p1 = p1 + scale_x_continuous(limits=c(0,1), breaks = c(0,0.2,0.4,0.6,0.8,1),
                                 expand = c(0.02, 0.02))
  }
  return(p1)
}


# 3.2. Fig 2 -- mean HS as a function of Scale
p1 = create_one_plot(AggrDat, "Scale", "Social Scale", FALSE)
p1 = p1 + scale_x_continuous(breaks = 2:8)


ggsave(paste0(outdir, "/fig2.pdf"), p1, width=3.2, height=2.2)
ggsave(paste0(outdir, "/fig2.png"), p1, width=3.2, height=2.2, dpi=300)


# 3.3. Fig S1: HS as a function of other variables
p1a = create_one_plot(AggrDat, "Scale", "Scale", TRUE)
p1b = create_one_plot(AggrDat, "Pop", "Pop", TRUE)
p1c = create_one_plot(AggrDat, "Hier", "Hier", TRUE)
p1d = create_one_plot(AggrDat, "MilTech", "MilTech", TRUE)

p1a = p1a + theme(plot.margin = margin(0.2, 0.4, 0.3, 0.2, "cm"))
p1b = p1b + theme(plot.margin = margin(0.2, 0.2, 0.3, 0.4, "cm")) 
p1c = p1c + theme(plot.margin = margin(0.3, 0.4, 0.2, 0.2, "cm"))
p1d = p1d + theme(plot.margin = margin(0.3, 0.2, 0.2, 0.4, "cm")) 

p1cmb = ggarrange(p1a, p1b, p1c, p1d, ncol = 2, nrow = 2,
                  labels = c("(a)", "(b)", "(c)", "(d)"),
                  font.label = list(size=7))
ggsave(paste0(outdir, "/figS1ad.pdf"), p1cmb, width=6, height=4)
ggsave(paste0(outdir, "/figS1ad.png"), p1cmb, width=6, height=4, dpi=300)


p1a = create_one_plot(AggrDat, "Info", "Info", TRUE)
p1b = create_one_plot(AggrDat, "NonScale", "NonScale", TRUE)
p1c = create_one_plot(AggrDat, "MSP", "MSP", TRUE)
p1d = create_one_plot(AggrDat, "Gov", "Gov", TRUE)

p1a = p1a + theme(plot.margin = margin(0.2, 0.4, 0.3, 0.2, "cm"))
p1b = p1b + theme(plot.margin = margin(0.2, 0.2, 0.3, 0.4, "cm")) 
p1c = p1c + theme(plot.margin = margin(0.3, 0.4, 0.2, 0.2, "cm"))
p1d = p1d + theme(plot.margin = margin(0.3, 0.2, 0.2, 0.4, "cm")) 

p1cmb = ggarrange(p1a, p1b, p1c, p1d, ncol = 2, nrow = 2,
                  labels = c("(e)", "(f)", "(g)", "(h)"),
                  font.label = list(size=7))
ggsave(paste0(outdir, "/figS1eh.pdf"), p1cmb, width=6, height=4)
ggsave(paste0(outdir, "/figS1eh.png"), p1cmb, width=6, height=4, dpi=300)



# 3.3. Fig. 3: main variables as a function of Scale
tmp1 = AggrDat %>% select(Scale, HS, HeredStatus, MilTech, MSP)

min1 = min(tmp1$Scale)
max1 = max(tmp1$Scale)
bw = (max1 - min1) / 10

tmp1$bin = ((tmp1$Scale - min1) %/% bw)

vars = names(tmp1)[2:5]
tmp3 = data.frame()
for(var1 in vars) {
  tmp2 = tmp1[c("bin", var1)]
  names(tmp2)[2] = "x"
  tmp2$x = tmp2$x - min(tmp2$x)
  tmp2$x = tmp2$x / max(tmp2$x)
  tmp2 = tmp2 %>% group_by(bin) %>% summarise(x = mean(x))
  tmp2$var = var1
  tmp3 = rbind(tmp3, tmp2)
}
tmp3$bin = min1 + (tmp3$bin + 0.5) * bw

p1 = ggplot(tmp3) + geom_line(aes(x=bin, y=x, group=var, color=var))
p1 = p1 + theme_bw(6) + xlab("Social Scale") + ylab("Variables (normalized)")
p1 = p1 + scale_y_continuous(limits=c(0,1))
p1 = p1 + scale_color_manual(values = c("darkgreen", "blue", "red", "darkred"))
p1 = p1 + labs(color=NULL) + guides(color = guide_legend(position = "inside", byrow = TRUE))
p1 = p1 + theme(legend.position.inside = c(0.02, 0.98), legend.justification.inside = c(0,1))
p1 = p1 + theme(legend.background = element_blank(), legend.key = element_blank(),
                legend.key.height = unit(10, "pt"))
p1 = p1 + scale_x_continuous(breaks = 2:8)

ggsave(paste0(outdir, "/fig3.pdf"), p1, width=3.2, height=2.2)
ggsave(paste0(outdir, "/fig3.png"), p1, width=3.2, height=2.2, dpi=300)



################################################################################
# 4. Prepare data for regressions
# 
# We discard data points when nothing changed from the previous timestep.
# This was originally done for TSDat (uniq column), but we need to redo
# it as we are working only with a subset of variables, while adding HS might
# have made some more data points unique

AggrDatUniq = AggrDat
# 4.1.
# columns to use when deciding uniqueness -- basically these are all variables,
# leaving out the (redundant) squared columns and those that were calculated
# from other variables (Scale and NonScale)
uniq_cols = c("Pop", "Terr", "Cap", "Hier", "Gov", "Infra", "Info", "Money",
              "HeredStatus", "MSP", "MilTech", "HS")

# 4.2. sort data by polity ID and time, so that we can compare consecutive
# data points
AggrDatUniq = AggrDatUniq[order(AggrDatUniq$PolID, AggrDatUniq$Time),]
AggrDatUniq$uniq = TRUE

for(i in 2:nrow(AggrDatUniq)) {
  if(AggrDatUniq$PolID[i] == AggrDatUniq$PolID[i-1]) {
    if(AggrDatUniq$Time[i] != AggrDatUniq$Time[i-1] + 100) {
      stop(paste0("Non-consecutive timesteps in row ", i, "!"))
    }
    if(all(AggrDatUniq[i, uniq_cols] == AggrDatUniq[i-1, uniq_cols])) {
      AggrDatUniq$uniq[i] = FALSE
    }
  }
}

AggrDatUniq = AggrDatUniq %>% filter(uniq) %>% select(-uniq)
# 387 rows remaining


# 4.3. add square terms
AggrDatUniq$MilTech.sq = AggrDatUniq$MilTech^2
AggrDatUniq$Scale.sq = AggrDatUniq$Scale^2



################################################################################
# 5. Do regressions -- main analysis leaving out disputed and transition cases

# 5.0. Prepare the data

# Filter out disputed and transitionary values and select important variables
RegrDat = AggrDatUniq %>% filter(HS %in% c(0,1)) %>%
  select(HS, Scale, Scale.sq, MilTech, MilTech.sq, HeredStatus, Info, Hier, MSP)
# 343 remaining rows


# 5.1. Full model, include "all" predictors
fit1 = glm(HS ~ Scale + Scale.sq + MilTech + MilTech.sq + HeredStatus +
             Hier + Info + MSP, RegrDat, family=binomial(link='logit'))
out = summary(fit1)
out


#               Estimate Std. Error z value Pr(>|z|)    
# (Intercept) -6.313690   1.944609  -3.247  0.00117 ** 
# Scale        0.853734   0.943297   0.905  0.36544    
# Scale.sq    -0.085414   0.089539  -0.954  0.34012    
# MilTech      0.351694   0.082175   4.280 1.87e-05 ***
# MilTech.sq  -0.007976   0.001991  -4.006 6.17e-05 ***
# HeredStatus  1.848062   0.881505   2.096  0.03604 *  
# Hier         0.137672   0.160000   0.860  0.38954    
# Info        -1.142142   0.834501  -1.369  0.17111    
# MSP         -2.378910   0.522519  -4.553 5.29e-06 ***
## -> Table 1 + Table S1 (left side)


# 5.2. Leave out non-significant predictors one-by-one
# First, we leave out Hier
fit2 = glm(HS ~ Scale + Scale.sq + MilTech + MilTech.sq + HeredStatus +
                    Info + MSP, RegrDat, family=binomial(link='logit'))
summary(fit2)

# next, Scale.sq
fit2 = glm(HS ~ Scale +            MilTech + MilTech.sq + HeredStatus +
                    Info + MSP, RegrDat, family=binomial(link='logit'))
summary(fit2)
# note HeredStatus already more significant (p < 0.01)

# next, Scale
fit2 = glm(HS ~                    MilTech + MilTech.sq + HeredStatus +
                    Info + MSP, RegrDat, family=binomial(link='logit'))
summary(fit2)


# next, Info
fit2 = glm(HS ~ MilTech + MilTech.sq + HeredStatus + MSP, RegrDat, family=binomial(link='logit'))
summary(fit2)

# #               Estimate Std. Error z value Pr(>|z|)    
# (Intercept) -4.472150   0.847669  -5.276 1.32e-07 ***
# MilTech      0.385596   0.073229   5.266 1.40e-07 ***
# MilTech.sq  -0.009005   0.001761  -5.113 3.17e-07 ***
# HeredStatus  1.949478   0.668951   2.914  0.00357 ** 
# MSP         -2.663294   0.464511  -5.734 9.84e-09 ***

# all significant, at the p < 1% level


# 5.3. Exhaustive regressions for all combinations of the remaining terms
# We check if we can get a better result in terms of lower AIC by leaving out
# any of them

resp = "HS"
preds = c("MilTech", "MilTech.sq", "HeredStatus", "MSP")
all_fits = data.frame()
for(npreds in 1:length(preds)) {
  tmp1 = combn(preds, npreds)
  for(i in 1:ncol(tmp1)) { # note: columns are the different combinations
    form = as.formula(paste(resp, paste(tmp1[,i], collapse = " + "), sep = " ~ "))
    fit1 = glm(form, RegrDat, family=binomial(link='logit'))
    zval = summary(fit1)$coefficients[,"z value"]
    tmp2 = as.data.frame(matrix(NA, nrow = 1, ncol = length(preds) + 1))
    names(tmp2) = c("(Intercept)", preds)
    for(a in names(zval)) tmp2[1, a] = zval[a]
    tmp2$AIC = summary(fit1)$aic
    tmp2$n = length(fit1$residuals)
    tmp2$p = length(zval) - 1
    all_fits = rbind(all_fits, tmp2)
  }
}

all_fits[all_fits$AIC == min(all_fits$AIC),]
# we get the full model with AIC = 317.8
all_fits[order(all_fits$AIC),]
# all have higher AIC than the full model, closest is leaving out HeredStatus


# 5.4. Regression coefficients for standardized values
RegrDat2 = RegrDat %>% select(HS, MilTech, MilTech.sq, HeredStatus, MSP)
for(i in 1:ncol(RegrDat2)) if(names(RegrDat2)[i] != "HS"){
  RegrDat2[,i] = (RegrDat2[,i] - mean(RegrDat2[,i]))/sd(RegrDat2[,i])
}
fit1 = glm(HS ~ ., RegrDat2, family=binomial(link='logit'))
summary(fit1)

#              Estimate Std. Error z value Pr(>|z|)    
# (Intercept)  -1.2106     0.1686  -7.182 6.85e-13 ***
# MilTech       3.9904     0.7578   5.266 1.40e-07 ***
# MilTech.sq   -4.1654     0.8147  -5.113 3.17e-07 ***
# HeredStatus   0.4430     0.1520   2.914  0.00357 ** 
# MSP          -1.1659     0.2033  -5.734 9.84e-09 ***
## -> Table 1 + Table S1 (right side)


################################################################################
# 6. Alternate choices for incorporating disputed and transitionary cases
# Try replacing them with either 0 or 1


# 6.1. Treat all of them as present

# Filter out disputed and transitionary values and select important variables
RegrDat = AggrDatUniq %>% select(HS, Scale, Scale.sq, MilTech, MilTech.sq,
                                 HeredStatus, Info, Hier, MSP)
RegrDat$HS[RegrDat$HS == 0.5] = 1


# 6.1.1. Fit full model, all predictors
fit1 = glm(HS ~ Scale + Scale.sq + MilTech + MilTech.sq + HeredStatus +
             Hier + Info + MSP, RegrDat, family=binomial(link='logit'))
out = summary(fit1)
out

#               Estimate Std. Error z value Pr(>|z|)    
# (Intercept) -5.406667   1.745229  -3.098  0.00195 ** 
# Scale        0.415248   0.849841   0.489  0.62511    
# Scale.sq    -0.031198   0.079037  -0.395  0.69305    
# MilTech      0.384905   0.076327   5.043 4.59e-07 ***
# MilTech.sq  -0.008685   0.001794  -4.840 1.30e-06 ***
# HeredStatus  1.788110   0.822009   2.175  0.02961 *  
# Hier         0.073808   0.145886   0.506  0.61291    
# Info        -0.797550   0.766954  -1.040  0.29839    
# MSP         -2.427521   0.437451  -5.549 2.87e-08 ***
## -> Table S2 (left side)

# 6.1.2. Leave out non-significant predictors one-by-one
# First, we leave out Scale.sq
fit2 = glm(HS ~ Scale            + MilTech + MilTech.sq + HeredStatus +
             Hier + Info + MSP, RegrDat, family=binomial(link='logit'))
summary(fit2)
# note HeredStatus already more significant (< 0.01)

# next, Scale
fit2 = glm(HS ~                    MilTech + MilTech.sq + HeredStatus +
             Hier + Info + MSP, RegrDat, family=binomial(link='logit'))
summary(fit2)

# next, Hier
fit2 = glm(HS ~                    MilTech + MilTech.sq + HeredStatus +
             Info + MSP, RegrDat, family=binomial(link='logit'))
summary(fit2)

# next, Info
fit2 = glm(HS ~ MilTech + MilTech.sq + HeredStatus + MSP, RegrDat, family=binomial(link='logit'))
summary(fit2)

#               Estimate Std. Error z value Pr(>|z|)    
# (Intercept) -4.455779   0.792780  -5.620 1.90e-08 ***
# MilTech      0.399561   0.066316   6.025 1.69e-09 ***
# MilTech.sq  -0.009017   0.001517  -5.946 2.75e-09 ***
# HeredStatus  1.974740   0.617639   3.197  0.00139 ** 
# MSP         -2.577410   0.396868  -6.494 8.34e-11 ***

# all significant (p < 1%)


# 6.1.3. Exhaustive regressions for all combinations of the remaining terms
# We check if we can get a better result in terms of lower AIC by leaving out
# any of them

resp = "HS"
preds = c("MilTech", "MilTech.sq", "HeredStatus", "MSP")
all_fits = data.frame()
for(npreds in 1:length(preds)) {
  tmp1 = combn(preds, npreds)
  for(i in 1:ncol(tmp1)) { # note: columns are the different combinations
    form = as.formula(paste(resp, paste(tmp1[,i], collapse = " + "), sep = " ~ "))
    fit1 = glm(form, RegrDat, family=binomial(link='logit'))
    zval = summary(fit1)$coefficients[,"z value"]
    tmp2 = as.data.frame(matrix(NA, nrow = 1, ncol = length(preds) + 1))
    names(tmp2) = c("(Intercept)", preds)
    for(a in names(zval)) tmp2[1, a] = zval[a]
    tmp2$AIC = summary(fit1)$aic
    tmp2$n = length(fit1$residuals)
    tmp2$p = length(zval) - 1
    all_fits = rbind(all_fits, tmp2)
  }
}

all_fits[all_fits$AIC == min(all_fits$AIC),]
# we get the full model with AIC = 394.6
all_fits[order(all_fits$AIC),]
# all have higher AIC than the full model, closest is leaving out HeredStatus


# 6.1.4. Regression coefficients for standardized values
RegrDat2 = RegrDat %>% select(HS, MilTech, MilTech.sq, HeredStatus, MSP)
for(i in 1:ncol(RegrDat2)) if(names(RegrDat2)[i] != "HS"){
  RegrDat2[,i] = (RegrDat2[,i] - mean(RegrDat2[,i]))/sd(RegrDat2[,i])
}
fit1 = glm(HS ~ ., RegrDat2, family=binomial(link='logit'))
summary(fit1)

#              Estimate Std. Error z value Pr(>|z|)    
# (Intercept)  -0.6733     0.1347  -4.998 5.79e-07 ***
# MilTech       4.0108     0.6657   6.025 1.69e-09 ***
# MilTech.sq   -4.0763     0.6856  -5.946 2.75e-09 ***
# HeredStatus   0.4413     0.1380   3.197  0.00139 ** 
# MSP          -1.1226     0.1729  -6.494 8.34e-11 ***
## -> Table S2 (right side)



# 6.2. Treat all of them as absent

# Filter out disputed and transitionary values and select important variables
RegrDat = AggrDatUniq %>% select(HS, Scale, Scale.sq, MilTech, MilTech.sq,
                                 HeredStatus, Info, Hier, MSP)
RegrDat$HS[RegrDat$HS == 0.5] = 0


# 6.2.1. Fit full model, all predictors
fit1 = glm(HS ~ Scale + Scale.sq + MilTech + MilTech.sq + HeredStatus +
             Hier + Info + MSP, RegrDat, family=binomial(link='logit'))
out = summary(fit1)
out

#               Estimate Std. Error z value Pr(>|z|)    
# (Intercept) -5.824370   1.859561  -3.132 0.001735 ** 
# Scale        0.812664   0.897516   0.905 0.365223    
# Scale.sq    -0.076870   0.085022  -0.904 0.365929    
# MilTech      0.279099   0.076155   3.665 0.000247 ***
# MilTech.sq  -0.006650   0.001867  -3.562 0.000368 ***
# HeredStatus  1.606161   0.834939   1.924 0.054394 .  
# Hier         0.173816   0.152634   1.139 0.254799    
# Info        -1.446021   0.772204  -1.873 0.061125 .  
# MSP         -1.851246   0.458623  -4.037 5.42e-05 ***
# note: HeredStatus is not significant in this case
## -> Table S3 (left side)


# 6.2.2. Leave out non-significant predictors one-by-one
# First, we leave out Scale.sq
fit2 = glm(HS ~ Scale +          MilTech + MilTech.sq + HeredStatus +
             Hier + Info + MSP, RegrDat, family=binomial(link='logit'))
summary(fit2)
# note: HeredStatus and Info are now weakly significant (< 0.05)

# next, Scale
fit2 = glm(HS ~                    MilTech + MilTech.sq + HeredStatus +
             Hier + Info + MSP, RegrDat, family=binomial(link='logit'))
summary(fit2)
# note: HeredStatus now strongly significant (< 0.01)

# next, Hier
fit2 = glm(HS ~                    MilTech + MilTech.sq + HeredStatus +
             Info + MSP, RegrDat, family=binomial(link='logit'))
summary(fit2)
# note: Info not significant again (> 0.05)

# next, Info
fit2 = glm(HS ~ MilTech + MilTech.sq + HeredStatus + MSP, RegrDat, family=binomial(link='logit'))
summary(fit2)

#               Estimate Std. Error z value Pr(>|z|)    
# (Intercept) -3.971463   0.801667  -4.954 7.27e-07 ***
# MilTech      0.314073   0.067354   4.663 3.12e-06 ***
# MilTech.sq  -0.007660   0.001606  -4.770 1.84e-06 ***
# HeredStatus  1.713608   0.633578   2.705  0.00684 ** 
# MSP         -2.154118   0.409524  -5.260 1.44e-07 ***
# all significant with p < 1%


# 6.2.3. Exhaustive regressions for all combinations of the remaining terms
# We check if we can get a better result in terms of lower AIC by leaving out
# any of them

resp = "HS"
preds = c("MilTech", "MilTech.sq", "HeredStatus", "MSP")
all_fits = data.frame()
for(npreds in 1:length(preds)) {
  tmp1 = combn(preds, npreds)
  for(i in 1:ncol(tmp1)) { # note: columns are the different combinations
    form = as.formula(paste(resp, paste(tmp1[,i], collapse = " + "), sep = " ~ "))
    fit1 = glm(form, RegrDat, family=binomial(link='logit'))
    zval = summary(fit1)$coefficients[,"z value"]
    tmp2 = as.data.frame(matrix(NA, nrow = 1, ncol = length(preds) + 1))
    names(tmp2) = c("(Intercept)", preds)
    for(a in names(zval)) tmp2[1, a] = zval[a]
    tmp2$AIC = summary(fit1)$aic
    tmp2$n = length(fit1$residuals)
    tmp2$p = length(zval) - 1
    all_fits = rbind(all_fits, tmp2)
  }
}

all_fits[all_fits$AIC == min(all_fits$AIC),]
# we get the full model with AIC = 370.3
all_fits[order(all_fits$AIC),]
# all have higher AIC than the full model, closest is leaving out HeredStatus


# 6.2.4. Regression coefficients for standardized values
RegrDat2 = RegrDat %>% select(HS, MilTech, MilTech.sq, HeredStatus, MSP)
for(i in 1:ncol(RegrDat2)) if(names(RegrDat2)[i] != "HS"){
  RegrDat2[,i] = (RegrDat2[,i] - mean(RegrDat2[,i]))/sd(RegrDat2[,i])
}
fit1 = glm(HS ~ ., RegrDat2, family=binomial(link='logit'))
summary(fit1)

#              Estimate Std. Error z value Pr(>|z|)    
# (Intercept)  -1.3520     0.1573  -8.594  < 2e-16 ***
# MilTech       3.1527     0.6761   4.663 3.12e-06 ***
# MilTech.sq   -3.4628     0.7260  -4.770 1.84e-06 ***
# HeredStatus   0.3830     0.1416   2.705  0.00684 ** 
# MSP          -0.9382     0.1784  -5.260 1.44e-07 ***




################################################################################
# 7. Add Info sub variables to regression
# 7.0. Prepare the data

# Add individual components from the original data
tmp1 = TSDat %>% select(PolID, Time, ReligLit, SacrTxt,
                        Philosophy, SciLit, History)
tmp1[tmp1 == -999] = NA
RegrInfoBase = inner_join(tmp1, AggrDatUniq, by = join_by(PolID, Time)) %>% filter(HS %in% c(0,1))
# 343 rows in total (as above)


# We try three options for treating missing values in Info components:
# 1. Remove any row with any missing value -> regression is done on cases where all values are coded
# 2. Keep NAs, number of points in each regression will depend on which variables are included
# 3. Replace NAs with zeroes (absent), as it is done when constructing Info


# 7.1. leave out all missing values

RegrDat = RegrInfoBase %>% select(HS, Scale, Scale.sq, MilTech, MilTech.sq,
                                  HeredStatus, Hier, MSP, ReligLit, SacrTxt,
                                  Philosophy, SciLit, History) %>% na.omit
# 230 rows


# 7.1.1. Full model, include "all" predictors
fit1 = glm(HS ~ ., RegrDat, family=binomial(link='logit'))
out = summary(fit1)
out

# Coefficients:
#   Estimate     Std.      Error   z value Pr(>|z|)    
# (Intercept) -10.03470    2.81614  -3.563 0.000366 ***
# Scale         2.14184    1.25065   1.713 0.086790 .  
# Scale.sq     -0.14081    0.11941  -1.179 0.238334    
# MilTech       0.39318    0.10027   3.921 8.81e-05 ***
# MilTech.sq   -0.00913    0.00247  -3.696 0.000219 ***
# HeredStatus   2.16275    1.02486   2.110 0.034833 *  
# Hier         -0.19426    0.22813  -0.852 0.394486    
# MSP          -0.56629    0.97624  -0.580 0.561866    
# ReligLit     -2.82659    1.85524  -1.524 0.127616    
# SacrTxt      -0.21370    1.57828  -0.135 0.892295    
# Philosophy    0.24028    1.53054   0.157 0.875254    
# SciLit       -1.35603    1.72475  -0.786 0.431740    
# History       0.62252    1.51349   0.411 0.680842    

# 7.1.2. Leave out non-significant predictors one-by-one
# First, we leave out SacrTxt
fit2 = glm(HS ~ Scale + Scale.sq + MilTech + MilTech.sq + HeredStatus + Hier +
             MSP + ReligLit + Philosophy + History + SciLit, 
           RegrDat, family=binomial(link='logit'))
summary(fit2)

# next, Philosophy
fit3 = glm(HS ~ Scale + Scale.sq + MilTech + MilTech.sq + HeredStatus + Hier +
             MSP + ReligLit             + History + SciLit, 
           RegrDat, family=binomial(link='logit'))
summary(fit3)
# note: ReligLit is weakly significant now

# next, History
fit4 = glm(HS ~ Scale + Scale.sq + MilTech + MilTech.sq + HeredStatus + Hier +
             MSP + ReligLit                       + SciLit, 
           RegrDat, family=binomial(link='logit'))
summary(fit4)


# next, SciLit
fit5 = glm(HS ~ Scale + Scale.sq + MilTech + MilTech.sq + HeredStatus + Hier +
             MSP + ReligLit,
           RegrDat, family=binomial(link='logit'))
summary(fit5)
# note: ReligLit highly significant (< 0.1%)

# next MSP
fit6 = glm(HS ~ Scale + Scale.sq + MilTech + MilTech.sq + HeredStatus + Hier +
                   ReligLit,
           RegrDat, family=binomial(link='logit'))
summary(fit6)


# next Hier
fit7 = glm(HS ~ Scale + Scale.sq + MilTech + MilTech.sq + HeredStatus +
                   ReligLit,
           RegrDat, family=binomial(link='logit'))
summary(fit7)

# next Scale.sq
fit8 = glm(HS ~ Scale            + MilTech + MilTech.sq + HeredStatus +
                   ReligLit,
           RegrDat, family=binomial(link='logit'))
summary(fit8)

# next Scale
fit9 = glm(HS ~ MilTech + MilTech.sq + HeredStatus + ReligLit,
           RegrDat, family=binomial(link='logit'))
summary(fit9)

#                Estimate  Std. Error z value Pr(>|z|)    
# (Intercept) -5.673136   1.080133  -5.252 1.50e-07 ***
# MilTech      0.440824   0.090010   4.897 9.71e-07 ***
# MilTech.sq  -0.009996   0.002110  -4.736 2.18e-06 ***
# HeredStatus  3.342930   0.831571   4.020 5.82e-05 ***
# ReligLit    -3.291537   0.714082  -4.609 4.04e-06 ***

# all highly significant now




# 7.2. Leave in missing values, number of data points changes depending which
#  variables are included
RegrDat2 = RegrInfoBase %>% select(HS, Scale, Scale.sq, MilTech, MilTech.sq,
                                   HeredStatus, Hier, MSP, ReligLit, SacrTxt,
                                   Philosophy, SciLit, History)

fit1 = glm(HS ~ Scale + Scale.sq + MilTech + MilTech.sq +
             HeredStatus + Hier + MSP +
             ReligLit + SacrTxt + Philosophy + SciLit + History,
           RegrDat2, family=binomial(link='logit'))
out = summary(fit1)
out

# (Intercept) -10.03470    2.81614  -3.563 0.000366 ***
# Scale         2.14184    1.25065   1.713 0.086790 .  
# Scale.sq     -0.14081    0.11941  -1.179 0.238334    
# MilTech       0.39318    0.10027   3.921 8.81e-05 ***
# MilTech.sq   -0.00913    0.00247  -3.696 0.000219 ***
# HeredStatus   2.16275    1.02486   2.110 0.034833 *  
# Hier         -0.19426    0.22813  -0.852 0.394486    
# MSP          -0.56629    0.97624  -0.580 0.561866    
# ReligLit     -2.82659    1.85524  -1.524 0.127616    
# SacrTxt      -0.21370    1.57828  -0.135 0.892295    
# Philosophy    0.24028    1.53054   0.157 0.875254    
# SciLit       -1.35603    1.72475  -0.786 0.431740    
# History       0.62252    1.51349   0.411 0.680842    
#   (118 observations deleted due to missingness)

# first, leave out SacrTxt
fit2 = glm(HS ~ Scale + Scale.sq + MilTech + MilTech.sq +
             HeredStatus + Hier + MSP +
             ReligLit +           Philosophy + SciLit + History,
           RegrDat2, family=binomial(link='logit'))
summary(fit2)
#   (112 observations deleted due to missingness)

# next, leave out Philosophy
fit3 = glm(HS ~ Scale + Scale.sq + MilTech + MilTech.sq +
             HeredStatus + Hier + MSP +
             ReligLit +                        SciLit + History,
           RegrDat2, family=binomial(link='logit'))
summary(fit3)
#  (99 observations deleted due to missingness)

# next, leave out SciLit
fit4 = glm(HS ~ Scale + Scale.sq + MilTech + MilTech.sq +
             HeredStatus + Hier + MSP +
             ReligLit +                                 History,
           RegrDat2, family=binomial(link='logit'))
summary(fit4)
#  (74 observations deleted due to missingness)

# next, leave out Hier
fit5 = glm(HS ~ Scale + Scale.sq + MilTech + MilTech.sq +
             HeredStatus +        MSP +
             ReligLit +                                 History,
           RegrDat2, family=binomial(link='logit'))
summary(fit5)
#  (74 observations deleted due to missingness)

# next, leave out History
fit6 = glm(HS ~ Scale + Scale.sq + MilTech + MilTech.sq +
             HeredStatus +        MSP +
             ReligLit,
           RegrDat2, family=binomial(link='logit'))
summary(fit6)
#  (31 observations deleted due to missingness)

# next, leave out Scale.sq
fit7 = glm(HS ~ Scale +            MilTech + MilTech.sq +
             HeredStatus +        MSP +
             ReligLit,
           RegrDat2, family=binomial(link='logit'))
summary(fit7)
#  (31 observations deleted due to missingness)

# next, leave out Scale
fit8 = glm(HS ~                    MilTech + MilTech.sq +
             HeredStatus +        MSP +
             ReligLit,
           RegrDat2, family=binomial(link='logit'))
summary(fit8)

# final results:
# (Intercept) -5.658149   1.043714  -5.421 5.92e-08 ***
# MilTech      0.462908   0.086685   5.340 9.29e-08 ***
# MilTech.sq  -0.010031   0.001931  -5.195 2.05e-07 ***
# HeredStatus  2.910903   0.794927   3.662 0.000250 ***
# MSP         -1.882118   0.515947  -3.648 0.000264 ***
# ReligLit    -1.837827   0.578006  -3.180 0.001475 ** 
#  (31 observations deleted due to missingness)
# -> both MSP and ReligLit are significant



# 7.3. Replace missing values with zeroes -- strong evidence is needed for presence
#  (except for cases when all are missing)
RegrDat3 = RegrInfoBase %>% select(HS, Scale, Scale.sq, MilTech, MilTech.sq,
                                   HeredStatus, Hier, MSP, ReligLit, SacrTxt,
                                   Philosophy, SciLit, History)
RegrDat3[is.na(RegrDat3)] = 0
# 343 rows


fit1 = glm(HS ~ Scale + Scale.sq + MilTech + MilTech.sq +
             HeredStatus + Hier + MSP +
             ReligLit + SacrTxt + Philosophy + SciLit + History,
           RegrDat3, family=binomial(link='logit'))
out = summary(fit1)
out

#              Estimate Std. Error z value Pr(>|z|)    
# (Intercept) -6.849022   2.069333  -3.310 0.000934 ***
# Scale        1.007516   0.984007   1.024 0.305886    
# Scale.sq    -0.101774   0.094211  -1.080 0.280018    
# MilTech      0.382417   0.087259   4.383 1.17e-05 ***
# MilTech.sq  -0.008886   0.002158  -4.118 3.81e-05 ***
# HeredStatus  1.828266   0.877047   2.085 0.037108 *  
# Hier         0.112543   0.163948   0.686 0.492425    
# MSP         -2.162704   0.617641  -3.502 0.000463 ***
# ReligLit    -1.144747   0.504474  -2.269 0.023257 *  
# SacrTxt     -0.500539   0.581231  -0.861 0.389144    
# Philosophy  -0.430503   0.558663  -0.771 0.440947    
# SciLit       0.512126   0.549419   0.932 0.351273    
# History      0.764471   0.525452   1.455 0.145702
# note: ReligLit already (weakly) significant
# -> Table S5 (left)

# first, leave out Hier
fit2 = glm(HS ~ Scale + Scale.sq + MilTech + MilTech.sq +
             HeredStatus        + MSP +
             ReligLit + SacrTxt + Philosophy + SciLit + History,
           RegrDat3, family=binomial(link='logit'))
summary(fit2)


# next, Philosophy
fit3 = glm(HS ~ Scale + Scale.sq + MilTech + MilTech.sq +
             HeredStatus +        MSP +
             ReligLit + SacrTxt +              SciLit + History,
           RegrDat3, family=binomial(link='logit'))
summary(fit3)


# next, SciLit
fit4 = glm(HS ~ Scale + Scale.sq + MilTech + MilTech.sq +
             HeredStatus +        MSP +
             ReligLit + SacrTxt +                       History,
           RegrDat3, family=binomial(link='logit'))
summary(fit4)


# next, leave out Scale.sq
fit5 = glm(HS ~ Scale +            MilTech + MilTech.sq +
             HeredStatus +        MSP +
             ReligLit + SacrTxt +                       History,
           RegrDat3, family=binomial(link='logit'))
summary(fit5)


# next, leave out Scale
fit6 = glm(HS ~                    MilTech + MilTech.sq +
             HeredStatus +        MSP +
             ReligLit + SacrTxt +                       History,
           RegrDat3, family=binomial(link='logit'))
summary(fit6)


# next, leave out SacrTxt
fit7 = glm(HS ~                    MilTech + MilTech.sq +
             HeredStatus +        MSP +
             ReligLit +                                 History,
           RegrDat3, family=binomial(link='logit'))
summary(fit7)


# next, leave out History
fit8 = glm(HS ~                    MilTech + MilTech.sq +
             HeredStatus +        MSP +
             ReligLit,
           RegrDat3, family=binomial(link='logit'))
summary(fit8)

# final results:
# (Intercept) -4.980119   0.912302  -5.459 4.79e-08 ***
# MilTech      0.419936   0.077144   5.444 5.22e-08 ***
# MilTech.sq  -0.009439   0.001819  -5.190 2.11e-07 ***
# HeredStatus  2.327610   0.705131   3.301 0.000964 ***
# MSP         -2.270699   0.492571  -4.610 4.03e-06 ***
# ReligLit    -0.951779   0.414785  -2.295 0.021754 *  
# -> MSP is highly significant, ReligLit is only weakly (p = 0.04116)

# standardized regression coefficients:
RegrDat32 = RegrDat3 %>% select(HS, MilTech, MilTech.sq, HeredStatus, MSP, ReligLit)
for(i in 1:ncol(RegrDat32)) if(names(RegrDat32)[i] != "HS"){
  RegrDat32[,i] = (RegrDat32[,i] - mean(RegrDat32[,i]))/sd(RegrDat32[,i])
}
fit1 = glm(HS ~ ., RegrDat32, family=binomial(link='logit'))
summary(fit1)

#             Estimate Std. Error z value Pr(>|z|)    
# (Intercept)  -1.2109     0.1697  -7.137 9.52e-13 ***
# MilTech       4.3458     0.7983   5.444 5.22e-08 ***
# MilTech.sq   -4.3660     0.8413  -5.190 2.11e-07 ***
# HeredStatus   0.5289     0.1602   3.301 0.000964 ***
# MSP          -0.9940     0.2156  -4.610 4.03e-06 ***
# ReligLit     -0.4465     0.1946  -2.295 0.021754 * 




