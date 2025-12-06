# 0PolityDates.R -- preprocess Equinox data: extract polity durations from the dataset

library(tidyverse)
library(readxl)
# !! TODO: set the correct path !!
setwd('~/CSH/HoloSim/hierarchy_model/HS_paper/scripts_final/preprocessing_updated/')


################################################################################
# 0. helper functions

# Parse a date (year) stored in a string that optionally ends with CE / BCE
# Parameters:
#   str -- the date string (vector, NAs will result in NAs)
#   is_bce -- whether string corresponds to a date in BCE (or NA to detect it)
# Returns: the date converted to integer (negative numbers for BCE)
# Note: if is_bce is NA, the string needs to end with CE or BCE (otherwise an error is raised).
# If it is not NA (i.e. TRUE / FALSE), this value is used if the string does not end with a suffix
#   (if it ends with a CE or BCE suffix, the value of is_bce is ignored)
parse_date_str = function(str1, is_bce = NA) {
  str2 = NA
  
  ix1 = !is.na(str1)
  
  str12 = str1[ix1]
  if(length(str12) == 0) return(rep(NA, length(str1)))
  
  bce_mult = rep(1, length(str12))
  bce_end = str_ends(str12, "BCE|bce")
  ce_end = str_ends(str12, "CE|ce") & !bce_end
  
  bce_mult[bce_end] = -1
  
  if(any(!(bce_end | ce_end))) {
    if(is.na(is_bce)) stop(paste0("parse_date_str(): CE/BCE not specified (",
                                  str12[min(which(!(bce_end | ce_end)))], ")!"))
    if(is_bce) bce_mult[!(bce_end | ce_end)] = -1
  }
  
  sub1 = rep(-1, length(str12))
  sub1[bce_end] = -4
  sub1[ce_end] = -3
  
  tmp1 = as.numeric(str_sub(str12, 1, sub1))
  if(any(is.na(tmp1))) stop(paste0("parse_date_str(): cannot parse number (",
                                   str1[min(which(is.na(tmp1)))], ")!"))
  if(any(floor(tmp1) != tmp1)) stop(paste0("parse_date_str(): date not integer (",
                                           str12[min(which(floor(tmp1) != tmp1))], ")!"))
  ret1 = as.integer(tmp1) * bce_mult
  
  ret2 = rep(NA, length(str1))
  ret2[ix1] = ret1
  return(ret2)
}

# Parse a duration expressed as "YYYY [BCE/CE] - YYYY [BCE/CE]" (the first BCE/CE is optional)
# Warning: this function is not vectorized, should be only called for a single string at once!!
parse_duration = function(str1) {
  if(length(str1) != 1) stop("parse_duration() can only be used on single string values!")
  tmp2 = strsplit(str1, " *- *")[[1]] # note: we use a regexp to get rid of spaces around the dash
  if(length(tmp2) != 2) stop(paste0("parse_duration(): cannot split into two dates (", str1, ")!"))
  is_bce = NA
  # We start with the second date as that should contain BCE / CE for sure
  y = parse_date_str(tmp2[2])
  # Next we parse the first date that might not have a BCE / CE suffix
  # (we consider 0 as BCE since it is at the end of a range)
  x = parse_date_str(tmp2[1], (y <= 0))
  return(c(x, y))
}



# 1.1. load the data
Equinox = read_xlsx("../Equinox2020.05.2023.xlsx")
# 47477 rows, all columns detected as string, except Value.To which is numeric

# 1.2. get all polity IDs, process durations
tmp1 = unique(Equinox$Polity) # 373 values
tmp2 = Equinox %>% filter(Section == "General variables", Variable == "Duration") %>%
  select(Polity, Value.From) # 371 rows
length(unique(tmp2$Polity)) # 371, OK, no duplicates
# which polities are missing?
tmp1[!(tmp1 %in% tmp2$Polity)]
# "InAyodE" "JpJomo6" -- partially coded polities with many variables missing,
# we fill in manually in the end (based on the published data)

tmp2$from = NA
tmp2$to = NA
for(i in 1:nrow(tmp2)) {
  try({
    x = parse_duration(tmp2$Value.From[i])
    tmp2$from[i] = x[1]
    tmp2$to[i] = x[2]
  }, silent = TRUE)
}

# a few problematic polities
tmp2 %>% filter(is.na(from))
# 1 GrCrEmr 824-961       NA    NA # The Emirate of Crete, should be CE
# 2 InGupta 320-515       NA    NA # Gupta Empire, should be CE
# 3 JpJomo4 3500-2500     NA    NA # Japan - Middle Jomon, should be BCE
# 4 PeCuzLF 500BCE        NA    NA # Cuzco - Late Formative, should be 500 BCE to 200 CE
# correct these manually
tmp2$from[tmp2$Polity == "GrCrEmr"] = 824
tmp2$to[tmp2$Polity == "GrCrEmr"] = 961
tmp2$from[tmp2$Polity == "InGupta"] = 320
tmp2$to[tmp2$Polity == "InGupta"] = 515
tmp2$from[tmp2$Polity == "JpJomo4"] = -3500
tmp2$to[tmp2$Polity == "JpJomo4"] = -2500
tmp2$from[tmp2$Polity == "PeCuzLF"] = -500
tmp2$to[tmp2$Polity == "PeCuzLF"] = 200
sum(is.na(tmp2)) # 0, OK
tmp2 %>% filter(Polity %in% c("GrCrEmr", "InGupta", "JpJomo4", "PeCuzLF"))
# good now

# manually correct some known errors
tmp2$from[tmp2$Polity == "PkUrbn2"] = -2100
tmp2$to[tmp2$Polity == "PkUrbn2"] = -1800

polities_duration = tmp2 %>% select(PolID = Polity, start_year = from, end_year = to)

# add manually the missing polities
polities_duration = rbind(polities_duration, data.frame(
  PolID = c("JpJomo6", "InAyodE"),
  start_year = c(-1200, -64),
  end_year = c(-300, 34)
))


# add the value of NGA as well (can be useful later)
NGAs = Equinox %>% select(NGA, PolID = Polity) %>% unique()
polities_duration = inner_join(polities_duration, NGAs, by = join_by(PolID))



# take care of overlapping durations (when the end of a polity is the same as the start of the next)
# these cause issue when creating the time series data if they fall on a century edge
pairs1 = data.frame()
# sort by NGA and year
polities_duration = polities_duration %>% arrange(NGA, start_year)
for(i in 1:(nrow(polities_duration)-1)) {
  if(polities_duration$NGA[i] == polities_duration$NGA[i+1] &
     polities_duration$end_year[i] == polities_duration$start_year[i+1]) {
    pairs1 = rbind(pairs1, data.frame(
      NGA = polities_duration$NGA[i],
      PolID1 = polities_duration$PolID[i], PolID2 = polities_duration$PolID[i+1],
      end_year = polities_duration$end_year[i], start_year = polities_duration$start_year[i+1]
      ))
    polities_duration$end_year[i] = polities_duration$end_year[i] - 1
  }
}


# potentially verify manually
# View(pairs1) # -- 150 cases


write.csv(polities_duration, "polity_duration.csv", row.names = FALSE)




