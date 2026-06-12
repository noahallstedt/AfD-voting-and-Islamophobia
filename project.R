###########################################################################
###													
###		Subject:	R-script for merging/analyzing the GESIS Panel data
###		Author: 	NOAH ALLSTEDT	
###
###########################################################################
  
# This first section (until line 56) puts together all data files of the GESIS Panel 
# resulting in a single file containing all variables and all cohorts, 
# which is structurally identical to the data files offered prior to wave
# ec.


# Preliminarities ---------------------------------------------------------


filepath <- "~/Documents/UvA Master/Thesis/Gesis data/ZA5665_GESIS_Panel_v60-0-0/data/stata"


if(!("readstata13" %in% rownames(installed.packages()))){
  install.packages("readstata13")
}


files <- grep(".dta",list.files(filepath),value=T)

# get cohorts -------------------------------------------------------------


a1_file <- grep("_a1_v",files,value=T)
dat_a1 <- readstata13::read.dta13(paste0(filepath,"/",a1_file),convert.factors = F)    

d1_file <- grep("_d1_v",files,value=T)
dat_d1 <- readstata13::read.dta13(paste0(filepath,"/",d1_file),convert.factors = F)    

f1_file <- grep("_f1_v",files,value=T)

# merge cohort data -------------------------------------------------------

if(length(f1_file)>0){
  dat_f1 <- readstata13::read.dta13(paste0(filepath,"/",f1_file),convert.factors = F)
  datc <- merge(dat_a1,dat_d1,all=T)
  datc <- merge(datc,dat_f1,all=T)
}else{
  datc <- merge(dat_a1,dat_d1,all=T)  
}


# Remove unnecessary files ------------------------------------------------

rm(a1_file, d1_file, f1_file, files,filepath, dat_a1, dat_d1, dat_f1)
# Implement the correct missing values ------------------------------------

datc[is.na(datc)] <- -11

# datc is the complete dataset---------------------------------------------


#### 1. Libraries
library(haven)
library(lavaan)
library(psych)
library(tidyr)
library(dplyr)
library(stringr)
library("semPlot")
library(ggplot2)
library(pscl)
library(mice)
library("lattice")
library(lavaan.mi)

# Create subset -----------------------------------------------------------
# Subset variables
myvars <- c("z000001a", "z000006a", "a11d054a", "a11d056b", "d11d054a",	"d11d056b", "f11d054a",	"f11d056b",
            "a12d021b", "d12d025b", "f12d021b", "a11d072d", "d11d072d", "fdzt028b",
            "dfza003a","ecza003a","efza003a","fcza003a",

  "bbzc020a","cczc043a","dczc043a","edzc151a","fbzc012a","gbzc012a","hbzc013a","iazc039a",
  "jazc039a","kazc039a","lazc039a", "mazc039a",
  "eebu126a","eebu132a","mafl162a",
  "bbza004a" ,"ccza004a" ,"dcza004a","edza004a","fbza004a","gbza004a","hbza004a","iaza004a","jaza004a","kaza004a","laza004a","maza004a",
  
  "a11d096b","bfzh088b","cfzh089b","d11d096d","dfzh055b","efzh049b","f11d096d","ffzh047b","gfzh047b",
  "hfzh071b","idzh051b","jdzh071b","kdzh053b","ldzh071b",
  
  
  "a11d089c",  "bezh087c", "d11d089a", "f11d089a", "iczh047a",#some employment variables still missing

  "a11d082a","bfzh076a","cfzh078a","d11d082a","d12d091a",
  "dfzh044a","dfzh047a",
  "efzh038a","efzh041a",
  "ffzh038a", "ffzh041a",
  "gfzh038a","hfzh030a","idzh030a","jdzh030a","kdzh030a","ldzh030a",
  "dbaw227a","cbaw104a","ccaw131a","cdaw073a","ceaw140a","cfaw122a","daaw115a","dcaw162a",
  "ddaw157a","deaw247a","dfaw094a","eaaw124a","ebaw223a",
  "ddbg141a",
  "dbbd163a","debd153a","ebbd118a","eebd226a",
  "acae041a","d12c034a",
  "dfbo078a","ecbo101a","efbo072a","fcbo128a",
  "dfbo079a","ecbo102a","efbo073a","fcbo129a",
  "dfbo080a","ecbo103a","efbo074a","fcbo130a",
  "dfbo081a","ecbo104a","efbo075a","fcbo131a",
  "dfbo082a","ecbo105a","efbo076a","fcbo132a",
  "dfbo083a","ecbo106a","efbo077a","fcbo133a",
  "dbbd150a","debd101a","ebbd066a","eebd174a",
  "dbbd151a","debd102a","ebbd067a","eebd175a",
  "dbbd158a","debd145a","ebbd110a","eebd218a",
  "dbbd157a","debd141a","ebbd106a","eebd214a",
  "ebbd107a","ebbd108a",
  
  "dfbo067a","ecbo090a","efbo061a","fcbo117a",
  "eabp046a",
  "kbeb099a",
  "bazb018a", "cazb019a", "dazb019a", "eazb019a", "fazb019a", "gazb019a" ,"hbzb064a", "iazb018a", "jazb018a",
  "kazb018a", "lazb018a", "mazb018a"
)

#check whether the variables are in the data or if anything is missing
missing <- setdiff(myvars, names(datc))
missing

#create subset
data <- datc[myvars]
#check type of data
class(data)


#rename data columns
colnames(data) <- c("pid", "cohort",  "sex1", "yob1", "sex2",	"yob2","sex3",	"yob3",
                    "state1", "state2", "state3","cob1", "cob2", "religion",
                    "participation2016f","participation2017c","participation2017f","participation2018c",

                    "votei2014b","votei2015c","votei2016c","votei2017b","votei2018b","votei2019b","votei2020b","votei2021a","votei2022a",
                  "votei2023a","votei2024a","votei2025a",
                  "vote2017","vote2013recall2017","vote2025",
                  
                  "field2014b","field2015c","field2016c","field2017d","field2018b","field2019b","field2020b","field2021a","field2022a","field2023a","field2024a","field2025a",
                  
                  "income2013base","income2014f","income2015f","income2016base","income2016f","income2017f","income2018base","income2018f","income2019f",
                  "income2020f","income2021d","income2022d","income2023d","income2024d",
                  
                  
                  
                  "emplymenta",  "employment2014e", "emplyomentd", "employmentf", "employmenti",
                  
                  "education2013base","education2014f","education2015f","education2016base2","education2016base",
                  "education2016f","unied2016f",
                  "education2017f", "unied2017f", 
                  "education2018f", "unied2018f",
                  "education2019f","education2020f","education2021d","education2022d","education2023d","education2024d",
                  "incsat2015b","incsat2015c","incsat2015d","incsat2015e","incsat2015f","incsat2016a","incsat2016b","incsat2016c",
                  "incsat2016d","incsat2016e","incsat2016f","incsat2017a","incsat2017b",
                  "livstand2016d",
                  "GRD2016b","GRD2016e","GRD2017b","GRD2017e",
                  "IRD2013c","IRD2016base",
                  "Muslim2016f1","Muslim2017c1","Muslim2017f1","Muslim2018c1",
                  "Muslim2016f2","Muslim2017c2","Muslim2017f2","Muslim2018c2",
                  "Muslim2016f3","Muslim2017c3","Muslim2017f3","Muslim2018c3",
                  "Muslim2016f4","Muslim2017c4","Muslim2017f4","Muslim2018c4",
                  "Muslim2016f5","Muslim2017c5","Muslim2017f5","Muslim2018c5",
                  "Muslim2016f6","Muslim2017c6","Muslim2017f6","Muslim2018c6",
                  
                  "dbbd150a","debd101a","ebbd066a","eebd174a",
                  "dbbd151a","debd102a","ebbd067a","eebd175a",
                  "dbbd158a","debd145a","ebbd110a","eebd218a",
                  "dbbd157a","debd141a","rankmuslovrl","eebd214a",
                  "rankforeignovrl","rankrefugeovrl",
                  
                  "ineqjust2016f","ineqjust2017c","ineqjust2017f","ineqjust2018c",
                  "curincjust2017a",
                  "kbeb099a",
                  "finansat2014a", "finansat2015a", "finansat2016a", "finansat2017a", "finansat2018a", "finansat2019a" ,"finansat2020b", "finansat2021a", "finansat2022a",
                  "finansat2023a", "finansat2024a", "finansat2025a") 

# Do some intial investigations of variables ------------------------------
#gender and sex for each cohort
table(data$sex1, useNA = "ifany")
table(data$sex2, useNA = "ifany")
table(data$sex3, useNA = "ifany")

table(data$yob1, useNA = "ifany")
table(data$yob2, useNA = "ifany")
table(data$yob3, useNA = "ifany")

table(data$state1, useNA = "ifany")
table(data$state2, useNA = "ifany")
table(data$state3, useNA = "ifany")

table(data$cob1, useNA = "ifany")
table(data$cob2, useNA = "ifany")

table(data$religion, useNA = "ifany")

table(data$participation2016f, useNA = "ifany")
table(data$participation2017c, useNA = "ifany")
table(data$participation2017f, useNA = "ifany")
table(data$participation2018c, useNA = "ifany")

table(data$education2017f, useNA = "ifany")
table(data$unied2017f, useNA = "ifany")
table(data$education2018base, useNA = "ifany")

table(data$field2014b, useNA = "ifany")
table(data$field2015c, useNA = "ifany")
table(data$field2016c, useNA = "ifany")
table(data$field2017d, useNA = "ifany")
table(data$field2018b, useNA = "ifany")
table(data$field2019b, useNA = "ifany")
table(data$field2020b, useNA = "ifany")
table(data$field2021a, useNA = "ifany")
table(data$field2022a, useNA = "ifany")
table(data$field2023a, useNA = "ifany")
table(data$field2024a, useNA = "ifany")
table(data$field2025a, useNA = "ifany")

table(data$ineqjust2016f)

#create new sex and yob variables that combines the ones of all cohorts
data <- data %>% mutate(sex = case_when(cohort == 1 ~ sex1, cohort == 2 ~ sex2, cohort == 3 ~ sex3, TRUE ~ NA_real_), 
                        yob = case_when(cohort == 1 ~ yob1, cohort == 2 ~ yob2, cohort == 3 ~ yob3, TRUE ~ NA_real_),
                        state = case_when(cohort == 1 ~ state1, cohort == 2 ~ state2, cohort == 3 ~ state3, TRUE ~ NA_real_),
                        cob = case_when(cohort == 1 ~ cob1, cohort == 2 ~ cob2, cohort == 3 ~ NA_real_, TRUE ~ NA_real_))
data$agegroup <- cut(ifelse(data$yob >= 1900 & data$yob <= 2018, 2018 - data$yob, NA), 
                     breaks = c(18, 30, 45, 65, Inf), right = FALSE, 
                     labels = c("18-29", "30-44", "45-64", "65+"))
table(data$agegroup)
table(data$state)
table(data$cob, useNA = "ifany")
prop.table(table(data$agegroup))
prop.table(table(data$sex, useNA = "ifany"))

#any duplicated pid?
sum(duplicated(data$pid))

##number of neach type of missing
colSums(data == -11, na.rm = TRUE) #Not invited
colSums(data == -22, na.rm = TRUE) # Not in panel
colSums(data == -33, na.rm = TRUE) #Unit nonresponse
colSums(data == -66, na.rm = TRUE) #-66 Missing by design
colSums(data == -77, na.rm = TRUE) #-77 Not reached
colSums(data == -99, na.rm = TRUE) #Item nonresponse

#how many are neither christian and have nonresponse on the islam attitudes item
sum(data$religion == 4 & data$Muslim2017f6 == -33, na.rm = TRUE)

#GRD answers are often missing by design
sum(data$GRD2016b == -66, na.rm = TRUE) 

#size of cohorts
sum(data$cohort == 1, na.rm = TRUE)
sum(data$cohort == 2, na.rm = TRUE)
sum(data$cohort == 3, na.rm = TRUE)

#drop all dropouts in waves that contain the anti muslim sentiment variables--
data <- data[rowSums(data[c("participation2016f", "participation2017c", "participation2017f", "participation2018c")] == 1, na.rm = TRUE) > 0, ]

##number of non invited individuals per variable
colSums(data == -11, na.rm = TRUE)
colSums(data == -22, na.rm = TRUE)
sum(data$GRD2016b == -66, na.rm = TRUE)

##number of  individuals per cohort
sum(data$cohort == 1, na.rm = TRUE)
sum(data$cohort == 2, na.rm = TRUE)
sum(data$cohort == 3, na.rm = TRUE)

#rename all unconventional missings to Na
na_data <- c(-11L, -22L, -33L,-44L, -66L, -77L, -88L,-99L, -111L, 97, 98, 99)
data[] <- lapply(data, function(x) { x[x %in% na_data] <- NA_integer_; x })
des <- describe(data[,c("Muslim2016f1","Muslim2017c1","Muslim2017f1","Muslim2018c1",
                        "Muslim2016f2","Muslim2017c2","Muslim2017f2","Muslim2018c2",
                        "Muslim2016f3","Muslim2017c3","Muslim2017f3","Muslim2018c3",
                        "Muslim2016f4","Muslim2017c4","Muslim2017f4","Muslim2018c4",
                        "Muslim2016f5","Muslim2017c5","Muslim2017f5","Muslim2018c5",
                        "Muslim2016f6","Muslim2017c6","Muslim2017f6","Muslim2018c6")], skew = T, ranges = F)
des

#gender, age composition
prop.table(table(data$agegroup))
prop.table(table(data$sex, useNA = "ifany"))
sum(data$cohort == 3 & !is.na(data$Muslim2018c4), na.rm = TRUE)

#create absolute age variable
data$age2018 <- 2018 - data$yob
table(data$age2018)

#colsums missings
colSums(!is.na(data))
sum(complete.cases(data))
mice::md.pattern(data, plot= F)

#create combined IRD variable
table(data$IRD2013c)
table(data$IRD2016base)
data <- data %>% mutate(IRD_combined = case_when(cohort == 1 ~ IRD2013c, cohort == 2 ~ IRD2016base, TRUE ~ NA_real_))
table(data$IRD_combined, useNA = "ifany")

#reverse code answer options 
data$IRD_combined <- ifelse(data$IRD_combined == 1, 2,
                            ifelse(data$IRD_combined == 2, 1, data$IRD_combined))
table(data$IRD_combined, useNA = "ifany")

#table of GRD
table(data$GRD2017b)

## mediation analysis dataset prep
data <- data %>%
  mutate(
    afd2014 = if_else(is.na(votei2014b), NA_integer_, as.integer(votei2014b == 6)),
    afd2015 = if_else(is.na(votei2015c), NA_integer_, as.integer(votei2015c == 6)),
    afd2016 = if_else(is.na(votei2016c), NA_integer_, as.integer(votei2016c == 6)),
    afd2017 = if_else(is.na(votei2017b), NA_integer_, as.integer(votei2017b == 6)),
    afd2018 = if_else(is.na(votei2018b), NA_integer_, as.integer(votei2018b == 6)),
    afd2019 = if_else(is.na(votei2019b), NA_integer_, as.integer(votei2019b == 6)),
    afd2020 = if_else(is.na(votei2020b), NA_integer_, as.integer(votei2020b == 6)),
    afd2021 = if_else(is.na(votei2021a), NA_integer_, as.integer(votei2021a == 6)),
    afd2022 = if_else(is.na(votei2022a), NA_integer_, as.integer(votei2022a == 6)),
    afd2023 = if_else(is.na(votei2023a), NA_integer_, as.integer(votei2023a == 6)),
    afd2024 = if_else(is.na(votei2024a), NA_integer_, as.integer(votei2024a == 6)),
    afd2025 = if_else(is.na(votei2025a), NA_integer_, as.integer(votei2025a == 6)),
  ) %>%
  mutate(
    afd2014 = factor(afd2014, levels = c(0,1), ordered = TRUE),
    afd2015 = factor(afd2015, levels = c(0,1), ordered = TRUE),
    afd2016 = factor(afd2016, levels = c(0,1), ordered = TRUE),
    afd2017 = factor(afd2017, levels = c(0,1), ordered = TRUE),
    afd2018 = factor(afd2018, levels = c(0,1), ordered = TRUE),
    afd2019 = factor(afd2019, levels = c(0,1), ordered = TRUE),
    afd2020 = factor(afd2020, levels = c(0,1), ordered = TRUE),
    afd2021 = factor(afd2021, levels = c(0,1), ordered = TRUE),
    afd2022 = factor(afd2022, levels = c(0,1), ordered = TRUE),
    afd2023 = factor(afd2023, levels = c(0,1), ordered = TRUE),
    afd2024 = factor(afd2024, levels = c(0,1), ordered = TRUE),
    afd2025 = factor(afd2025, levels = c(0,1), ordered = TRUE)
  )
table(data$afd2019, useNA = "ifany")

#reverse code ineq just
ineq_vars <- c("ineqjust2016f", "ineqjust2017c", 
               "ineqjust2017f", "ineqjust2018c")

data <- data %>%
  mutate(
    across(
      all_of(ineq_vars),
      ~ 5 - .x,
      .names = "{.col}_r"
    )
  )
#see how afd vote developed over time and whether it roughly matches population: afd==6
table(data$votei2014b)
table(data$afd2014)
table(data$votei2017b)
table(data$afd2017)
table(data$votei2018b)
table(data$afd2018)
table(data$votei2019b)
table(data$afd2019)
table(data$votei2020b)
table(data$afd2020)
table(data$votei2021a)
table(data$afd2021)
table(data$votei2022a)
table(data$afd2022)
table(data$votei2023a)
table(data$afd2023)
table(data$votei2024a)
table(data$afd2024)
table(data$afd2015)
table(data$afd2016)
table(data$afd2025)

#check some correlations and number of complete cases
sum(complete.cases(data$income2016f, data$GRD2017b))
cor(data$income2016f,data$GRD2016e, use = "complete.obs")
table(data$income2016f)
table(data$GRD2016e)


sum(complete.cases(data$Muslim2016f1, data$Muslim2017c1))
cor(data$Muslim2017f1,data$Muslim2017c1, use = "complete.obs")
cor(data$Muslim2016f1,data$Muslim2018c1, use = "complete.obs")


sum(complete.cases(data$Muslim2016f1, data$GRD2016e))
cor(data$Muslim2017f1,data$GRD2016e, use = "complete.obs")



sum(complete.cases(data$incsat2016e, data$GRD2016e))
cor(data$incsat2016e,data$GRD2016e, use = "complete.obs")


sum(complete.cases(data$incsat2016e, data$income2016f))
cor(data$incsat2016e,data$income2016f, use = "complete.obs")

sum(is.na(data$state) & !is.na(data$Muslim2017f6))

#means of favorability of Muslims, Foreigners and refugees
mean(data$rankmuslovrl, na.rm= T)
sd(data$rankmuslovrl, na.rm= T)
mean(data$rankforeignovrl, na.rm= T)
mean(data$rankrefugeovrl, na.rm= T)

t.test(data$rankmuslovrl,
       data$rankforeignovrl,
       paired = TRUE,
       alternative = "less")
t.test(data$rankmuslovrl,
       data$rankrefugeovrl,
       paired = TRUE,
       alternative = "less")

#see whether overall attitudes towards Muslims, foreigners, or refugees are most closely associated with afd vote
data <- data %>% mutate(
    BTW2017afd = if_else(is.na(vote2017), NA_integer_, as.integer(vote2017 == 6)),) %>%
  mutate(BTW2017afd = factor(BTW2017afd, levels = c(0,1), ordered = TRUE))
table(data$BTW2017afd)
sum(complete.cases(data$rankmuslovrl, data$rankforeignovrl, data$rankrefugeovrl, data$BTW2017afd))
cor(data$rankmuslovrl, data$rankforeignovrl, use = "complete.obs")
cor(data$rankmuslovrl, data$rankrefugeovrl, use = "complete.obs")

model_foreignatt <- glm(BTW2017afd ~   rankforeignovrl,
             data = data,
             family = binomial)

summary(model_foreignatt)
exp(coef(model_foreignatt))

model_refugeeatt <- glm(BTW2017afd ~  rankrefugeovrl,
                        data = data,
                        family = binomial)

summary(model_refugeeatt)

model_muslimatt <- glm(BTW2017afd ~  rankmuslovrl,
                     data = data,
                     family = binomial)

summary(model_muslimatt)
exp(coef(model_muslimatt))

#add attitudes towards muslims to see how the other variables change
model_combatt <- glm(BTW2017afd ~  rankmuslovrl+ + rankforeignovrl +rankrefugeovrl,
             data = data,
             family = binomial)

summary(model_combatt)
exp(coef(model_combatt))
pR2(model_combatt)["McFadden"]

#add confounders to see how the other variables change
model_combatt2 <- glm(afd2019 ~  rankmuslovrl+ + rankforeignovrl +rankrefugeovrl +age2018 + income2017f + state +IRD_combined+ ineqjust2017f + finansat2018a,
                     data = data,
                     family = binomial)

summary(model_combatt2)
exp(coef(model_combatt2))
pR2(model_combatt2)["McFadden"]

#subset with islamophobia battery at four time points
vars <- c("pid",
  "Muslim2016f1","Muslim2017c1","Muslim2017f1","Muslim2018c1",
  "Muslim2016f2","Muslim2017c2","Muslim2017f2","Muslim2018c2",
  "Muslim2016f3","Muslim2017c3","Muslim2017f3","Muslim2018c3",
  "Muslim2016f4","Muslim2017c4","Muslim2017f4","Muslim2018c4",
  "Muslim2016f5","Muslim2017c5","Muslim2017f5","Muslim2018c5",
  "Muslim2016f6","Muslim2017c6","Muslim2017f6","Muslim2018c6",
  "rankmuslovrl"
)

islamophobia <- data[, vars]
sum(complete.cases(islamophobia))
describe(islamophobia)
# correlation table using pairwise complete observations
cor_table <- cor(islamophobia, use = "pairwise.complete.obs")
round(cor_table, 2)



#### Invariance Testing of full Islamophobia battery Perceptions
### 3.1 Baseline/Configural CFA model 
## 3.1.1 Model One

#Model Specification of cfa on all time points
cfa.model <- 
  '
# Factor Loadings
islamophobia1 =~ Muslim2016f1 +Muslim2016f2+ Muslim2016f3 +Muslim2016f4+ Muslim2016f5+ Muslim2016f6
islamophobia2 =~ Muslim2017c1 +Muslim2017c2+ Muslim2017c3 +Muslim2017c4+ Muslim2017c5+ Muslim2017c6
islamophobia3 =~ Muslim2017f1 +Muslim2017f2+ Muslim2017f3 +Muslim2017f4+ Muslim2017f5+ Muslim2017f6
islamophobia4 =~ Muslim2018c1 +Muslim2018c2+ Muslim2018c3 +Muslim2018c4+ Muslim2018c5+ Muslim2018c6

# Intercepts of Indicators
Muslim2016f1 ~ 0
Muslim2017c1 ~ 0
Muslim2017f1 ~ 0
Muslim2018c1 ~ 0



# Means of Latent Variables
islamophobia1 ~ 1
islamophobia2 ~ 1
islamophobia3 ~ 1
islamophobia4 ~ 1

#error covariances
Muslim2016f5 ~~ Muslim2017c5; Muslim2017c5 ~~ Muslim2017f5; Muslim2017f5 ~~ Muslim2018c5;
Muslim2016f1 ~~ Muslim2017c1; Muslim2017c1 ~~ Muslim2017f1; Muslim2017f1 ~~ Muslim2018c1;
Muslim2016f6 ~~ Muslim2017c6; Muslim2017c6 ~~ Muslim2017f6; Muslim2017f6 ~~ Muslim2018c6;
Muslim2016f4 ~~ Muslim2017c4; Muslim2017c4 ~~ Muslim2017f4; Muslim2017f4 ~~ Muslim2018c4;
Muslim2016f3 ~~ Muslim2017c3; Muslim2017c3 ~~ Muslim2017f3; Muslim2017f3 ~~ Muslim2018c3;
Muslim2016f5 ~~ Muslim2017f5; Muslim2017c5 ~~ Muslim2018c5; Muslim2016f5 ~~ Muslim2018c5;
Muslim2016f1 ~~ Muslim2017f1; Muslim2017c1 ~~ Muslim2018c1; Muslim2016f1 ~~ Muslim2018c1;
Muslim2016f6 ~~ Muslim2017f6; Muslim2017c6 ~~ Muslim2018c6; Muslim2016f6 ~~ Muslim2018c6;
Muslim2016f4 ~~ Muslim2017f4; Muslim2017c4 ~~ Muslim2018c4; Muslim2016f4 ~~ Muslim2018c4;
Muslim2016f2 ~~ Muslim2017c2; Muslim2017c2 ~~ Muslim2017f2; Muslim2017f2 ~~ Muslim2018c2;
Muslim2016f3 ~~ Muslim2017f3; Muslim2017c3 ~~ Muslim2018c3; Muslim2016f3 ~~ Muslim2018c3;
Muslim2016f2 ~~ Muslim2017f2; Muslim2017c2 ~~ Muslim2018c2; Muslim2016f2 ~~ Muslim2018c2;


Muslim2017c3 ~~ Muslim2017c4;Muslim2017f3 ~~ Muslim2017f4;Muslim2018c3 ~~ Muslim2018c4; Muslim2016f3 ~~ Muslim2016f4; 
Muslim2017c4 ~~ Muslim2017c6;Muslim2017f4 ~~ Muslim2017f6;Muslim2018c4 ~~ Muslim2018c6; Muslim2016f4 ~~ Muslim2016f6; 
Muslim2017c3 ~~ Muslim2017c6;Muslim2017f3 ~~ Muslim2017f6;Muslim2018c3 ~~ Muslim2018c6; Muslim2016f3 ~~ Muslim2016f6; 
Muslim2017c2 ~~ Muslim2017c5;Muslim2017f2 ~~ Muslim2017f5;Muslim2018c2 ~~ Muslim2018c5; Muslim2016f2 ~~ Muslim2016f5; 

Muslim2017c1 ~~ Muslim2017c2;
Muslim2017c1 ~~ Muslim2017c3; Muslim2016f1 ~~ Muslim2016f3; Muslim2017f1 ~~ Muslim2017f3; Muslim2018c1 ~~ Muslim2018c3;
 
Muslim2016f1 ~~ Muslim2016f4; Muslim2017c1 ~~ Muslim2017c4; Muslim2017f1 ~~ Muslim2017f4;Muslim2018c1 ~~ Muslim2018c4;
 
Muslim2017f1 ~~ Muslim2017f6
'

# Model Estimation
cfa.estimates <- sem(model = cfa.model, data = islamophobia, meanstructure = TRUE)

# Model Summary
summary(cfa.estimates, standardized = TRUE, fit.measures=TRUE)

# Chi-Squared divided by Degrees of Freedom
fitMeasures(cfa.estimates)["chisq"] / fitMeasures(cfa.estimates)["df"]

#Mod indices
modindices(cfa.estimates, sort. = T)


# Metric Invariance

cfa.metric <- '
  islamophobia1 =~ Muslim2016f1 + l2*Muslim2016f2 + l3*Muslim2016f3 + l4*Muslim2016f4 + l5*Muslim2016f5 + l6*Muslim2016f6
  islamophobia2 =~ Muslim2017c1 + l2*Muslim2017c2 + l3*Muslim2017c3 + l4*Muslim2017c4 + l5*Muslim2017c5 + l6*Muslim2017c6
  islamophobia3 =~ Muslim2017f1 + l2*Muslim2017f2 + l3*Muslim2017f3 + l4*Muslim2017f4 + l5*Muslim2017f5 + l6*Muslim2017f6
  islamophobia4 =~ Muslim2018c1 + l2*Muslim2018c2 + l3*Muslim2018c3 + l4*Muslim2018c4 + l5*Muslim2018c5 + l6*Muslim2018c6


# Intercepts of Indicators
Muslim2016f1 ~ 0
Muslim2017c1 ~ 0
Muslim2017f1 ~ 0
Muslim2018c1 ~ 0



# Means of Latent Variables
islamophobia1 ~ 1
islamophobia2 ~ 1
islamophobia3 ~ 1
islamophobia4 ~ 1

#error covariances
Muslim2016f5 ~~ Muslim2017c5; Muslim2017c5 ~~ Muslim2017f5; Muslim2017f5 ~~ Muslim2018c5;
Muslim2016f1 ~~ Muslim2017c1; Muslim2017c1 ~~ Muslim2017f1; Muslim2017f1 ~~ Muslim2018c1;
Muslim2016f6 ~~ Muslim2017c6; Muslim2017c6 ~~ Muslim2017f6; Muslim2017f6 ~~ Muslim2018c6;
Muslim2016f4 ~~ Muslim2017c4; Muslim2017c4 ~~ Muslim2017f4; Muslim2017f4 ~~ Muslim2018c4;
Muslim2016f3 ~~ Muslim2017c3; Muslim2017c3 ~~ Muslim2017f3; Muslim2017f3 ~~ Muslim2018c3;
Muslim2016f5 ~~ Muslim2017f5; Muslim2017c5 ~~ Muslim2018c5; Muslim2016f5 ~~ Muslim2018c5;
Muslim2016f1 ~~ Muslim2017f1; Muslim2017c1 ~~ Muslim2018c1; Muslim2016f1 ~~ Muslim2018c1;
Muslim2016f6 ~~ Muslim2017f6; Muslim2017c6 ~~ Muslim2018c6; Muslim2016f6 ~~ Muslim2018c6;
Muslim2016f4 ~~ Muslim2017f4; Muslim2017c4 ~~ Muslim2018c4; Muslim2016f4 ~~ Muslim2018c4;
Muslim2016f2 ~~ Muslim2017c2; Muslim2017c2 ~~ Muslim2017f2; Muslim2017f2 ~~ Muslim2018c2;
Muslim2016f3 ~~ Muslim2017f3; Muslim2017c3 ~~ Muslim2018c3; Muslim2016f3 ~~ Muslim2018c3;
Muslim2016f2 ~~ Muslim2017f2; Muslim2017c2 ~~ Muslim2018c2; Muslim2016f2 ~~ Muslim2018c2;


Muslim2017c3 ~~ Muslim2017c4;Muslim2017f3 ~~ Muslim2017f4;Muslim2018c3 ~~ Muslim2018c4; Muslim2016f3 ~~ Muslim2016f4; 
Muslim2017c4 ~~ Muslim2017c6;Muslim2017f4 ~~ Muslim2017f6;Muslim2018c4 ~~ Muslim2018c6; Muslim2016f4 ~~ Muslim2016f6; 
Muslim2017c3 ~~ Muslim2017c6;Muslim2017f3 ~~ Muslim2017f6;Muslim2018c3 ~~ Muslim2018c6; Muslim2016f3 ~~ Muslim2016f6; 
Muslim2017c2 ~~ Muslim2017c5;Muslim2017f2 ~~ Muslim2017f5;Muslim2018c2 ~~ Muslim2018c5; Muslim2016f2 ~~ Muslim2016f5; 

Muslim2017c1 ~~ Muslim2017c2;
Muslim2017c1 ~~ Muslim2017c3; Muslim2016f1 ~~ Muslim2016f3; Muslim2017f1 ~~ Muslim2017f3; Muslim2018c1 ~~ Muslim2018c3;
 
Muslim2016f1 ~~ Muslim2016f4; Muslim2017c1 ~~ Muslim2017c4; Muslim2017f1 ~~ Muslim2017f4;Muslim2018c1 ~~ Muslim2018c4;
 
Muslim2017f1 ~~ Muslim2017f6
'

# Model Estimation
cfa.metric <- sem(model = cfa.metric, data = islamophobia, meanstructure = TRUE)

# Model Summary
summary(cfa.metric, standardized = TRUE, fit.measures=TRUE)

# Chi-Squared divided by Degrees of Freedom
fitMeasures(cfa.metric)["chisq"] / fitMeasures(cfa.metric)["df"]

# Scalar Invariance

cfa.scalar <- '
  islamophobia1 =~ Muslim2016f1 + l2*Muslim2016f2 + l3*Muslim2016f3 + l4*Muslim2016f4 + l5*Muslim2016f5 + l6*Muslim2016f6
  islamophobia2 =~ Muslim2017c1 + l2*Muslim2017c2 + l3*Muslim2017c3 + l4*Muslim2017c4 + l5*Muslim2017c5 + l6*Muslim2017c6
  islamophobia3 =~ Muslim2017f1 + l2*Muslim2017f2 + l3*Muslim2017f3 + l4*Muslim2017f4 + l5*Muslim2017f5 + l6*Muslim2017f6
  islamophobia4 =~ Muslim2018c1 + l2*Muslim2018c2 + l3*Muslim2018c3 + l4*Muslim2018c4 + l5*Muslim2018c5 + l6*Muslim2018c6


# Intercepts of Indicators
Muslim2016f1 ~ 0
Muslim2017c1 ~ 0
Muslim2017f1 ~ 0
Muslim2018c1 ~ 0

Muslim2016f2 ~ i2*1 
Muslim2017c2 ~ i2*1
Muslim2017f2 ~ i2*1
Muslim2018c2 ~ i2*1

Muslim2016f3 ~ i3*1
Muslim2017c3 ~ i3*1
Muslim2017f3 ~ i3*1
Muslim2018c3 ~ i3*1

Muslim2016f4 ~ i4*1
Muslim2017c4 ~ i4*1
Muslim2017f4 ~ i4*1
Muslim2018c4 ~ i4*1

Muslim2016f5 ~ i5*1
Muslim2017c5 ~ i5*1
Muslim2017f5 ~ i5*1
Muslim2018c5 ~ i5*1

Muslim2016f6 ~ i6*1
Muslim2017c6 ~ i6*1
Muslim2017f6 ~ i6*1
Muslim2018c6 ~ i6*1

# Means of Latent Variables
islamophobia1 ~ 1
islamophobia2 ~ 1
islamophobia3 ~ 1
islamophobia4 ~ 1

#error covariances
Muslim2016f5 ~~ Muslim2017c5; Muslim2017c5 ~~ Muslim2017f5; Muslim2017f5 ~~ Muslim2018c5;
Muslim2016f1 ~~ Muslim2017c1; Muslim2017c1 ~~ Muslim2017f1; Muslim2017f1 ~~ Muslim2018c1;
Muslim2016f6 ~~ Muslim2017c6; Muslim2017c6 ~~ Muslim2017f6; Muslim2017f6 ~~ Muslim2018c6;
Muslim2016f4 ~~ Muslim2017c4; Muslim2017c4 ~~ Muslim2017f4; Muslim2017f4 ~~ Muslim2018c4;
Muslim2016f3 ~~ Muslim2017c3; Muslim2017c3 ~~ Muslim2017f3; Muslim2017f3 ~~ Muslim2018c3;
Muslim2016f5 ~~ Muslim2017f5; Muslim2017c5 ~~ Muslim2018c5; Muslim2016f5 ~~ Muslim2018c5;
Muslim2016f1 ~~ Muslim2017f1; Muslim2017c1 ~~ Muslim2018c1; Muslim2016f1 ~~ Muslim2018c1;
Muslim2016f6 ~~ Muslim2017f6; Muslim2017c6 ~~ Muslim2018c6; Muslim2016f6 ~~ Muslim2018c6;
Muslim2016f4 ~~ Muslim2017f4; Muslim2017c4 ~~ Muslim2018c4; Muslim2016f4 ~~ Muslim2018c4;
Muslim2016f2 ~~ Muslim2017c2; Muslim2017c2 ~~ Muslim2017f2; Muslim2017f2 ~~ Muslim2018c2;
Muslim2016f3 ~~ Muslim2017f3; Muslim2017c3 ~~ Muslim2018c3; Muslim2016f3 ~~ Muslim2018c3;
Muslim2016f2 ~~ Muslim2017f2; Muslim2017c2 ~~ Muslim2018c2; Muslim2016f2 ~~ Muslim2018c2;


Muslim2017c3 ~~ Muslim2017c4;Muslim2017f3 ~~ Muslim2017f4;Muslim2018c3 ~~ Muslim2018c4; Muslim2016f3 ~~ Muslim2016f4; 
Muslim2017c4 ~~ Muslim2017c6;Muslim2017f4 ~~ Muslim2017f6;Muslim2018c4 ~~ Muslim2018c6; Muslim2016f4 ~~ Muslim2016f6; 
Muslim2017c3 ~~ Muslim2017c6;Muslim2017f3 ~~ Muslim2017f6;Muslim2018c3 ~~ Muslim2018c6; Muslim2016f3 ~~ Muslim2016f6; 
Muslim2017c2 ~~ Muslim2017c5;Muslim2017f2 ~~ Muslim2017f5;Muslim2018c2 ~~ Muslim2018c5; Muslim2016f2 ~~ Muslim2016f5; 

Muslim2017c1 ~~ Muslim2017c2;
Muslim2017c1 ~~ Muslim2017c3; Muslim2016f1 ~~ Muslim2016f3; Muslim2017f1 ~~ Muslim2017f3; Muslim2018c1 ~~ Muslim2018c3;
 
Muslim2016f1 ~~ Muslim2016f4; Muslim2017c1 ~~ Muslim2017c4; Muslim2017f1 ~~ Muslim2017f4;Muslim2018c1 ~~ Muslim2018c4;
 
Muslim2017f1 ~~ Muslim2017f6
'

# Model Estimation
cfa.scalar <- sem(model = cfa.scalar, data = islamophobia, meanstructure = TRUE)

# Model Summary
summary(cfa.scalar, standardized = TRUE, fit.measures=TRUE)

# Chi-Squared divided by Degrees of Freedom
fitMeasures(cfa.scalar)["chisq"] / fitMeasures(cfa.scalar)["df"]

# Likelihood-Ratio Test
as.data.frame(lavTestLRT(cfa.metric, cfa.scalar))

# Delta CFI Scalar Invariance
fitMeasures(cfa.scalar)["cfi"] - fitMeasures(cfa.metric)["cfi"]

# Delta RMSEA Scalar Invariance
fitMeasures(cfa.scalar)["rmsea"] - fitMeasures(cfa.metric)["rmsea"]

# Delta SRMR Scalar Invariance
fitMeasures(cfa.scalar)["srmr"] - fitMeasures(cfa.metric)["srmr"]


# Compare latent means with Scalar Invariant model

cfa.scalar.means <- '
  islamophobia1 =~ Muslim2016f1 + l2*Muslim2016f2 + l3*Muslim2016f3 + l4*Muslim2016f4 + l5*Muslim2016f5 + l6*Muslim2016f6
  islamophobia2 =~ Muslim2017c1 + l2*Muslim2017c2 + l3*Muslim2017c3 + l4*Muslim2017c4 + l5*Muslim2017c5 + l6*Muslim2017c6
  islamophobia3 =~ Muslim2017f1 + l2*Muslim2017f2 + l3*Muslim2017f3 + l4*Muslim2017f4 + l5*Muslim2017f5 + l6*Muslim2017f6
  islamophobia4 =~ Muslim2018c1 + l2*Muslim2018c2 + l3*Muslim2018c3 + l4*Muslim2018c4 + l5*Muslim2018c5 + l6*Muslim2018c6


# Intercepts of Indicators
Muslim2016f1 ~ 0
Muslim2017c1 ~ 0
Muslim2017f1 ~ 0
Muslim2018c1 ~ 0

Muslim2016f2 ~ i2*1 
Muslim2017c2 ~ i2*1
Muslim2017f2 ~ i2*1
Muslim2018c2 ~ i2*1

Muslim2016f3 ~ i3*1
Muslim2017c3 ~ i3*1
Muslim2017f3 ~ i3*1
Muslim2018c3 ~ i3*1

Muslim2016f4 ~ i4*1
Muslim2017c4 ~ i4*1
Muslim2017f4 ~ i4*1
Muslim2018c4 ~ i4*1

Muslim2016f5 ~ i5*1
Muslim2017c5 ~ i5*1
Muslim2017f5 ~ i5*1
Muslim2018c5 ~ i5*1

Muslim2016f6 ~ i6*1
Muslim2017c6 ~ i6*1
Muslim2017f6 ~ i6*1
Muslim2018c6 ~ i6*1

# Means of Latent Variables
islamophobia1 ~ m*1
islamophobia2 ~ m*1
islamophobia3 ~ m*1
islamophobia4 ~ m*1

#error covariances
Muslim2016f5 ~~ Muslim2017c5; Muslim2017c5 ~~ Muslim2017f5; Muslim2017f5 ~~ Muslim2018c5;
Muslim2016f1 ~~ Muslim2017c1; Muslim2017c1 ~~ Muslim2017f1; Muslim2017f1 ~~ Muslim2018c1;
Muslim2016f6 ~~ Muslim2017c6; Muslim2017c6 ~~ Muslim2017f6; Muslim2017f6 ~~ Muslim2018c6;
Muslim2016f4 ~~ Muslim2017c4; Muslim2017c4 ~~ Muslim2017f4; Muslim2017f4 ~~ Muslim2018c4;
Muslim2016f3 ~~ Muslim2017c3; Muslim2017c3 ~~ Muslim2017f3; Muslim2017f3 ~~ Muslim2018c3;
Muslim2016f5 ~~ Muslim2017f5; Muslim2017c5 ~~ Muslim2018c5; Muslim2016f5 ~~ Muslim2018c5;
Muslim2016f1 ~~ Muslim2017f1; Muslim2017c1 ~~ Muslim2018c1; Muslim2016f1 ~~ Muslim2018c1;
Muslim2016f6 ~~ Muslim2017f6; Muslim2017c6 ~~ Muslim2018c6; Muslim2016f6 ~~ Muslim2018c6;
Muslim2016f4 ~~ Muslim2017f4; Muslim2017c4 ~~ Muslim2018c4; Muslim2016f4 ~~ Muslim2018c4;
Muslim2016f2 ~~ Muslim2017c2; Muslim2017c2 ~~ Muslim2017f2; Muslim2017f2 ~~ Muslim2018c2;
Muslim2016f3 ~~ Muslim2017f3; Muslim2017c3 ~~ Muslim2018c3; Muslim2016f3 ~~ Muslim2018c3;
Muslim2016f2 ~~ Muslim2017f2; Muslim2017c2 ~~ Muslim2018c2; Muslim2016f2 ~~ Muslim2018c2;


Muslim2017c3 ~~ Muslim2017c4;Muslim2017f3 ~~ Muslim2017f4;Muslim2018c3 ~~ Muslim2018c4; Muslim2016f3 ~~ Muslim2016f4; 
Muslim2017c4 ~~ Muslim2017c6;Muslim2017f4 ~~ Muslim2017f6;Muslim2018c4 ~~ Muslim2018c6; Muslim2016f4 ~~ Muslim2016f6; 
Muslim2017c3 ~~ Muslim2017c6;Muslim2017f3 ~~ Muslim2017f6;Muslim2018c3 ~~ Muslim2018c6; Muslim2016f3 ~~ Muslim2016f6; 
Muslim2017c2 ~~ Muslim2017c5;Muslim2017f2 ~~ Muslim2017f5;Muslim2018c2 ~~ Muslim2018c5; Muslim2016f2 ~~ Muslim2016f5; 

Muslim2017c1 ~~ Muslim2017c2;
Muslim2017c1 ~~ Muslim2017c3; Muslim2016f1 ~~ Muslim2016f3; Muslim2017f1 ~~ Muslim2017f3; Muslim2018c1 ~~ Muslim2018c3;
 
Muslim2016f1 ~~ Muslim2016f4; Muslim2017c1 ~~ Muslim2017c4; Muslim2017f1 ~~ Muslim2017f4;Muslim2018c1 ~~ Muslim2018c4;
 
Muslim2017f1 ~~ Muslim2017f6
'

# Model Estimation
cfa.scalar.means <- sem(model = cfa.scalar.means, data = islamophobia, meanstructure = TRUE)

# Model Summary
summary(cfa.scalar.means, standardized = TRUE, fit.measures=TRUE)

# Chi-Squared divided by Degrees of Freedom
fitMeasures(cfa.scalar.means)["chisq"] / fitMeasures(cfa.scalar.means)["df"]

# Likelihood-Ratio Test
as.data.frame(lavTestLRT(cfa.scalar, cfa.scalar.means))



#Model Specification of cfa on 2018
cfa.model18 <- 
  '
# Factor Loadings
islamophobia18 =~ Muslim2018c1 +Muslim2018c2+ Muslim2018c3 +Muslim2018c4+ Muslim2018c5+ Muslim2018c6
'

# Model Estimation
cfa.islamophobia18 <- cfa(cfa.model18, data = islamophobia, estimator= "MLR", missing= "fiml")

# Model Summary
summary(cfa.islamophobia18, fit.measures = TRUE, standardized = TRUE, rsquare = TRUE)

modindices(cfa.islamophobia18, sort. = T)

#Model Specification of cfa on 2018 with error covariances
cfa.model18_2 <- 
  '
# Factor Loadings
islamophobia18 =~ Muslim2018c1 +Muslim2018c2+ Muslim2018c3 +Muslim2018c4+ Muslim2018c5+ Muslim2018c6

Muslim2018c2~~Muslim2018c5; Muslim2018c3 ~~ Muslim2018c4; ###### more error covariances?'

# Model Estimation
cfa.islamophobia18_2 <- cfa(cfa.model18_2, data = islamophobia, estimator= "MLR", missing= "fiml")

# Model Summary
summary(cfa.islamophobia18_2, fit.measures = TRUE, standardized = TRUE, rsquare = TRUE)


#extract factor scores, and integrate into dataset

fs <- lavPredict(cfa.islamophobia18_2)  # matrix
fs_df <- islamophobia %>%
  transmute(pid, islam_att = as.numeric(fs[, "islamophobia18"]))

# check correlation with an item I know is "more anti-Muslim" when higher
cor(fs_df$islam_att, islamophobia$Muslim2018c1, use="pairwise.complete.obs")
#check with other non factor items
cor(fs_df$islam_att, islamophobia$rankmuslovrl, use="pairwise.complete.obs")
#good

#data_fs <- data %>% left_join(fs_df, by = "pid")


#check whether members of cohort 3 have answered Muslim battery

sum(data$cohort == 3, na.rm = TRUE)

sum(data$cohort == 3 & !is.na(data$Muslim2017f4), na.rm = TRUE)

sum(data$cohort == 3 & !is.na(data$Muslim2018c4), na.rm = TRUE)

sum(data$cohort == 3 & !is.na(data$GRD2016b), na.rm = TRUE)

#how many fully complete observations on all variables of interest - except GRD
sum(complete.cases(data$IRD_combined,data$income2017f,data$finansat2017a,data$ineqjust2018c,
                   data$age2018,data$sex,data$state,data$cob,
                   data$Muslim2018c1, data$Muslim2018c2, data$Muslim2018c3, data$Muslim2018c4, data$Muslim2018c5, data$Muslim2018c6
                   , data$afd2019))

# complete cases wih LOCF questions about muslims
sum(complete.cases(data$afd2019,  data$Muslim_1, data$Muslim_2, data$Muslim_3, data$Muslim_4, data$Muslim_5, data$Muslim_6,
data$IRD_combined, data$income2017f, data$finansat2017a, data$ineqjust2018c)) 
#how many complete predictors
sum(complete.cases(data$IRD_combined,data$income2017f,data$finansat2017a,data$ineqjust2018c,
                   data$age2018,data$sex,data$state,data$cob 
                   ))

#how many partially complete cases
sum(rowSums(!is.na(cbind(data$afd2019, data$income2017f, data$finansat2017a, data$ineqjust2018c, data$GRD2017e,
                         data$Muslim2018c1, data$Muslim2018c2, data$Muslim2018c3, data$Muslim2018c4, data$Muslim2018c5, data$Muslim2018c6,
                         data$Muslim2017f1, data$Muslim2017f2, data$Muslim2017f3, data$Muslim2017f4, data$Muslim2017f5, data$Muslim2017f6,
                         data$Muslim2017c1, data$Muslim2017c2, data$Muslim2017c3, data$Muslim2017c4, data$Muslim2017c5, data$Muslim2017c6,
                         data$Muslim2016f1, data$Muslim2016f2, data$Muslim2016f3, data$Muslim2016f4, data$Muslim2016f5, data$Muslim2016f6
                         ))) > 0)
#including IRD because it is asked in welcome survey
sum(rowSums(!is.na(cbind(data$afd2019, data$income2017f, data$finansat2017a, data$ineqjust2018c, data$GRD2017e,data$IRD_combined,
                         data$Muslim2018c1, data$Muslim2018c2, data$Muslim2018c3, data$Muslim2018c4, data$Muslim2018c5, data$Muslim2018c6,
                         data$Muslim2017f1, data$Muslim2017f2, data$Muslim2017f3, data$Muslim2017f4, data$Muslim2017f5, data$Muslim2017f6,
                         data$Muslim2017c1, data$Muslim2017c2, data$Muslim2017c3, data$Muslim2017c4, data$Muslim2017c5, data$Muslim2017c6,
                         data$Muslim2016f1, data$Muslim2016f2, data$Muslim2016f3, data$Muslim2016f4, data$Muslim2016f5, data$Muslim2016f6
                         ))) > 0)
vars_partial <- c(
  "afd2019", "income2017f", "finansat2017a", "ineqjust2018c", "GRD2017e", "IRD_combined",
  "Muslim2018c1", "Muslim2018c2", "Muslim2018c3", "Muslim2018c4", "Muslim2018c5", "Muslim2018c6",
  "Muslim2017f1", "Muslim2017f2", "Muslim2017f3", "Muslim2017f4", "Muslim2017f5", "Muslim2017f6",
  "Muslim2017c1", "Muslim2017c2", "Muslim2017c3", "Muslim2017c4", "Muslim2017c5", "Muslim2017c6",
  "Muslim2016f1", "Muslim2016f2", "Muslim2016f3", "Muslim2016f4", "Muslim2016f5", "Muslim2016f6"
)

data <- data[rowSums(!is.na(data[vars_partial])) > 0, ]

#how many complete cases for individual variables
sum(!is.na(data$afd2019))
sum(!is.na(data$income2017f))
sum(!is.na(data$finansat2017a))
sum(!is.na(data$ineqjust2018c))
sum(!is.na(data$IRD_combined))


## mediation analysis dataset prep
sem_df <- data

table(sem_df$afd2019, useNA = "ifany")

#how many missings for key predictors/binary outcomes
colSums(is.na(sem_df[, c("IRD_combined","income2017f","finansat2017a","ineqjust2018c","afd2019", "afd2024", "GRD2017e")]))

# only test direct paths
logistic_model <- glm(afd2018 ~  IRD_combined + income2017f +finansat2017a + ineqjust2018c +
                        age2018 + sex + state + cob #+ rankmuslovrl #(adding it makes finansat and ineqjust negligable)
                      ,data = sem_df,
                      family = binomial)

summary(logistic_model)
exp(coef(logistic_model))


#basic model with financial satisfaction 2017 as predictor and the last wave of islamophobia as outcome variable
model1 <- '
#Latent factor
islam18 =~ Muslim2018c1 + Muslim2018c2 + Muslim2018c3 + Muslim2018c4 + Muslim2018c5 + Muslim2018c6
Muslim2018c2~~Muslim2018c5;Muslim2018c3 ~~ Muslim2018c4;

 
 # mediator: islam18
  islam18 ~ a*finansat2017a  # finansat2017a or finansat2018a

  # outcome: AfD later (2019)
  afd2019 ~ b*islam18 + c*finansat2017a  # finansat2017a or finansat2018a

  ind := a*b
  tot := c + ind
'

fit1 <- sem(
  model1, data = sem_df,
  estimator = "WLSMV",
  ordered = c("afd2019"),
  missing = "pairwise"
)

summary(fit1, standardized = TRUE, fit.measures = TRUE)


#model with baseline islamopbobia added
model1.1 <- '
  # measurement: baseline islamophobia (2016f)
  islam16 =~ Muslim2016f1 + Muslim2016f2 + Muslim2016f3 + Muslim2016f4 + Muslim2016f5 + Muslim2016f6
  Muslim2016f2 ~~ Muslim2016f5

  # measurement: mediator islamophobia (2018c)
  islam18 =~ Muslim2018c1 + Muslim2018c2 + Muslim2018c3 + Muslim2018c4 + Muslim2018c5 + Muslim2018c6
Muslim2018c2~~Muslim2018c5;Muslim2018c3 ~~ Muslim2018c4;

  # structural
  islam18 ~ a*finansat2017a + s*islam16
  afd2019 ~ b*islam18 + c*finansat2017a + islam16

  ind := a*b
  tot := c + ind
'

fit1.1 <- sem(
  model1.1, data = sem_df,
  estimator = "WLSMV",
  ordered = c("afd2019"),
  missing = "pairwise"
)
summary(fit1.1, standardized=TRUE, fit.measures=TRUE)




##mediation for multiple paths
#"income2017f","GRD2017e", "incsat2017a", "incdistjust2017a1"
#inc
model_3 <- '
#Latent factor
islam18 =~ Muslim2018c1 + Muslim2018c2 + Muslim2018c3 + Muslim2018c4 + Muslim2018c5 + Muslim2018c6
Muslim2018c2~~Muslim2018c5;Muslim2018c3 ~~ Muslim2018c4;

 
 # mediator: islam18
  islam18 ~ a*income2017f 

  # outcome: AfD later (2019)
  afd2019 ~ b*islam18 + c*income2017f 

  ind := a*b
  tot := c + ind
'

fit_3 <- sem(
  model_3, data = sem_df,
  estimator = "WLSMV",
  ordered = c("afd2019"),
  missing = "pairwise"
)

summary(fit_3, standardized = TRUE, fit.measures = TRUE)


#GRD
model_4 <- '
#Latent factor
islam18 =~ Muslim2018c1 + Muslim2018c2 + Muslim2018c3 + Muslim2018c4 + Muslim2018c5 + Muslim2018c6
Muslim2018c2~~Muslim2018c5;Muslim2018c3 ~~ Muslim2018c4;

 
 # mediator: islam18
  islam18 ~ a*GRD2017e 

  # outcome: AfD later (2019)
  afd2019 ~ b*islam18 + c*GRD2017e 

  ind := a*b
  tot := c + ind
'

fit_4 <- sem(
  model_4, data = sem_df,
  estimator = "WLSMV",
  ordered = c("afd2019"),
  missing = "pairwise"
)

summary(fit_4, standardized = TRUE, fit.measures = TRUE)


#ineqjust2018c
model_5 <- '
#Latent factor
islam18 =~ Muslim2018c1 + Muslim2018c2 + Muslim2018c3 + Muslim2018c4 + Muslim2018c5 + Muslim2018c6
Muslim2018c2~~Muslim2018c5;Muslim2018c3 ~~ Muslim2018c4;

 
 # mediator: islam18
  islam18 ~ a*ineqjust2018c 

  # outcome: AfD later (2019)
  afd2019 ~ b*islam18 + c*ineqjust2018c 

  ind := a*b
  tot := c + ind
'

fit_5 <- sem(
  model_5, data = sem_df,
  estimator = "WLSMV",
  ordered = c("afd2019"),
  missing = "pairwise"
)

summary(fit_5, standardized = TRUE, fit.measures = TRUE)

#incsat2017a
model_6 <- '
#Latent factor
islam18 =~ Muslim2018c1 + Muslim2018c2 + Muslim2018c3 + Muslim2018c4 + Muslim2018c5 + Muslim2018c6
Muslim2018c2~~Muslim2018c5;Muslim2018c3 ~~ Muslim2018c4;

 
 # mediator: islam18
  islam18 ~ a*incsat2017a 

  # outcome: AfD later (2019)
  afd2019 ~ b*islam18 + c*incsat2017a 

  ind := a*b
  tot := c + ind
'

fit_6 <- sem(
  model_6, data = sem_df,
  estimator = "WLSMV",
  ordered = c("afd2019"),
  missing = "pairwise"
)

summary(fit_6, standardized = TRUE, fit.measures = TRUE)


#IRD
model_7 <- '
#Latent factor
islam18 =~ Muslim2018c1 + Muslim2018c2 + Muslim2018c3 + Muslim2018c4 + Muslim2018c5 + Muslim2018c6
Muslim2018c2~~Muslim2018c5;Muslim2018c3 ~~ Muslim2018c4;

 
 # mediator: islam18
  islam18 ~ a*IRD_combined

  # outcome: AfD later (2019)
  afd2019 ~ b*islam18 + c*IRD_combined 

  ind := a*b
  tot := c + ind
'

fit_7 <- sem(
  model_7, data = sem_df,
  estimator = "WLSMV",
  ordered = c("afd2019"),
  missing = "pairwise"
)

summary(fit_7, standardized = TRUE, fit.measures = TRUE)



#all at once -< case deletion, especially if GRD is added
model_8 <- '
#Measurement part:
#Latent factor
islam18 =~ Muslim2018c1 + Muslim2018c2 + Muslim2018c3 + Muslim2018c4 + Muslim2018c5 + Muslim2018c6
Muslim2018c2~~Muslim2018c5;Muslim2018c3 ~~ Muslim2018c4;

#structural part 
 # mediator: islam18
  islam18 ~ a2*IRD_combined + a3*income2017f + a4*finansat2018a + a5*ineqjust2018c
  afd2019 ~ b*islam18

  # outcome: direct path to AfD later (2019)
  afd2019 ~  c2*IRD_combined + c3*income2017f + c4*finansat2018a + c5*ineqjust2018c
  
  #total/indirect effects
  
    # IRD
  indIRD := a2*b
  totIRD := c2 + indIRD
  
    # income
  indinc := a3*b
  totinc := c3 + indinc
  
    # finansat
  indfinansat := a4*b
  totfinansat := c4 + indfinansat
  
    # Inequjust
  indineqjust := a5*b
  totineqjust := c5 + indineqjust
'

fit_8 <- sem(
  model_8, data = sem_df,
  estimator = "WLSMV",
  ordered = c("afd2019"),
  missing = "pairwise"
)

summary(fit_8, standardized = TRUE, fit.measures = TRUE)


#all at once AfD 2023
model_9 <- '
#Latent factor
islam18 =~ Muslim2018c1 + Muslim2018c2 + Muslim2018c3 + Muslim2018c4 + Muslim2018c5 + Muslim2018c6
Muslim2018c2~~Muslim2018c5;Muslim2018c3 ~~ Muslim2018c4;

 
 # mediator: islam18
  islam18 ~ a2*IRD_combined + a3*income2017f + a4*finansat2018a + a5*ineqjust2018c
  afd2023 ~ b*islam18

  # outcome: direct path to AfD later (2024)
  afd2023 ~  c2*IRD_combined + c3*income2017f + c4*finansat2018a + c5*ineqjust2018c
  
  #total/indirect effects
  
    # IRD
  indIRD := a2*b
  totIRD := c2 + indIRD
  
    # income
  indinc := a3*b
  totinc := c3 + indinc
  
    # finansat
  indfinansat := a4*b
  totfinansat := c4 + indfinansat
  
    # Inequjust
  indineqjust := a5*b
  totineqjust := c5 + indineqjust
'

fit_9 <- sem(
  model_9, data = sem_df,
  estimator = "WLSMV",
  ordered = c("afd2024"),
  missing = "pairwise"
)

summary(fit_9, standardized = TRUE, fit.measures = TRUE)


# add confounders such as : age, sex

model_10 <- '
#Measurement part:
#Latent factor
islam18 =~ Muslim2018c1 + Muslim2018c2 + Muslim2018c3 + Muslim2018c4 + Muslim2018c5 + Muslim2018c6
Muslim2018c2~~Muslim2018c5;Muslim2018c3 ~~ Muslim2018c4;

#structural part 
 # mediator: islam18
  islam18 ~ a2*IRD_combined + a3*income2017f + a4*finansat2017a + a5*ineqjust2018c + 
  age2018 + sex + state + cob #maybe negatively square age to have young middle agged old distinction, also think about income
  afd2019 ~ b*islam18

  # outcome: direct path to AfD later (2019)
  afd2019 ~ c2*IRD_combined + c3*income2017f + c4*finansat2017a + c5*ineqjust2018c +
  age2018 + sex + state + cob
  
  #total/indirect effects
  
    # IRD
  indIRD := a2*b
  totIRD := c2 + indIRD
  
    # income
  indinc := a3*b
  totinc := c3 + indinc
  
    # finansat
  indfinansat := a4*b
  totfinansat := c4 + indfinansat
  
    # Inequjust
  indineqjust := a5*b
  totineqjust := c5 + indineqjust
'

fit_10 <- sem(
  model_10, data = sem_df,
  estimator = "WLSMV",
  ordered = c("afd2019"),
  missing = "pairwise", 
)

summary(fit_10, standardized = TRUE, fit.measures = TRUE)


# same but MLR and fiml
sem_df_num <- sem_df
sem_df_num$afd2019 <- as.numeric(sem_df_num$afd2019)
fit_11 <- sem(
  model_10, data = sem_df_num,
  estimator = "MLR",
  missing = "fiml"
)

summary(fit_11, standardized = TRUE, fit.measures = TRUE)


#afd 2023
model_10_2023 <- '
#Measurement part:
#Latent factor
islam18 =~ Muslim2018c1 + Muslim2018c2 + Muslim2018c3 + Muslim2018c4 + Muslim2018c5 + Muslim2018c6
Muslim2018c2~~Muslim2018c5;Muslim2018c3 ~~ Muslim2018c4;

#structural part 
 # mediator: islam18
  islam18 ~ a2*IRD_combined + a3*income2017f + a4*finansat2017a + a5*ineqjust2018c + 
  age2018 + sex + state + cob #maybe negatively square age to have young middle agged old distinction, also think about income
  afd2023 ~ b*islam18

  # outcome: direct path to AfD later (2019)
  afd2023 ~ c2*IRD_combined + c3*income2017f + c4*finansat2017a + c5*ineqjust2018c +
  age2018 + sex + state + cob
  
  #total/indirect effects
      # income
  indinc := a3*b
  totinc := c3 + indinc
  
    # finansat
  indfinansat := a4*b
  totfinansat := c4 + indfinansat
  
    # IRD
  indIRD := a2*b
  totIRD := c2 + indIRD
  
    # Inequjust
  indineqjust := a5*b
  totineqjust := c5 + indineqjust
'

fit_10_2023 <- sem(
  model_10_2023, data = sem_df,
  estimator = "WLSMV",
  ordered = c("afd2019"),
  missing = "pairwise", 
)

summary(fit_10_2023, standardized = TRUE, fit.measures = TRUE)


# add AfD 2017 as robustness predictor <- does not work because of heywood cases

model_12 <- '
#Measurement part:
#Latent factor
islam18 =~ Muslim2018c1 + Muslim2018c2 + Muslim2018c3 + Muslim2018c4 + Muslim2018c5 + Muslim2018c6
Muslim2018c2~~Muslim2018c5;Muslim2018c3 ~~ Muslim2018c4;

#structural part 
 # mediator: islam18
  islam18 ~ a2*IRD_combined + a3*income2017f + a4*finansat2017a + a5*ineqjust2018c + 
  age2018 + sex + state + cob 
  afd2019 ~ b*islam18

  # outcome: direct path to AfD later (2019)
  afd2019 ~ c2*IRD_combined + c3*income2017f + c4*finansat2017a + c5*ineqjust2018c +
  age2018 + sex + state + cob + afd2017
  
  #total/indirect effects
  
    # IRD
  indIRD := a2*b
  totIRD := c2 + indIRD
  
    # income
  indinc := a3*b
  totinc := c3 + indinc
  
    # finansat
  indfinansat := a4*b
  totfinansat := c4 + indfinansat
  
    # Inequjust
  indineqjust := a5*b
  totineqjust := c5 + indineqjust
'

fit_12 <- sem(
  model_12, data = sem_df,
  estimator = "WLSMV",
  ordered = c("afd2019"),
  missing = "pairwise", 
)

summary(fit_12, standardized = TRUE, fit.measures = TRUE)


##robustness, use answers of earlier iterations if no answer to Muslim attitude items in 2018c
data <- data %>%
  mutate(
    Muslim_1 = coalesce(Muslim2018c1, Muslim2017f1, Muslim2017c1, Muslim2016f1),
    Muslim_2 = coalesce(Muslim2018c2, Muslim2017f2, Muslim2017c2, Muslim2016f2),
    Muslim_3 = coalesce(Muslim2018c3, Muslim2017f3, Muslim2017c3, Muslim2016f3),
    Muslim_4 = coalesce(Muslim2018c4, Muslim2017f4, Muslim2017c4, Muslim2016f4),
    Muslim_5 = coalesce(Muslim2018c5, Muslim2017f5, Muslim2017c5, Muslim2016f5),
    Muslim_6 = coalesce(Muslim2018c6, Muslim2017f6, Muslim2017c6, Muslim2016f6)
  )


sum(complete.cases(data$Muslim_1, data$Muslim_2, data$Muslim_3,data$Muslim_4, data$Muslim_5, data$Muslim_6))
sum(is.na(data$Muslim_1))
sum(is.na(data$Muslim_2))
sum(is.na(data$Muslim_3))
sum(is.na(data$Muslim_4))
sum(is.na(data$Muslim_5))
sum(is.na(data$Muslim_6))
sum(is.na(data$Muslim_6)&is.na(data$Muslim_5)&is.na(data$Muslim_4)&is.na(data$Muslim_3)&is.na(data$Muslim_2)&is.na(data$Muslim_1))

# IRD_combined + income2017f + finansat2017a + ineqjust2018c +  age2018 + sex + state + cob + afd2019
#use answers of earlier predictors if 2017 not available
colSums(!is.na(cbind(data$afd2019,  data$Muslim_1, data$Muslim_2, data$Muslim_3, data$Muslim_4, data$Muslim_5, data$Muslim_6,
                     data$IRD_combined, data$income2017f, data$finansat2017a, data$ineqjust2018c, data$GRD2017e)))

##use answers of earlier incomes
sum(!is.na(data$income2017f))
sum(!is.na(data$income2016f))
cor(data$income2016f, data$income2017f, use = "complete.obs")
cor(data$income2013base, data$income2017f, use = "complete.obs")

data <- data %>%
  mutate(
    income_combined = coalesce(income2017f, income2016f, income2016base),
  )
sum(!is.na(data$income_combined))



#use answers of earlier financial satisfaction
sum(!is.na(data$finansat2018a))
sum(!is.na(data$finansat2017a))
sum(!is.na(data$finansat2016a))
cor(data$finansat2017a, data$finansat2018a, use = "complete.obs")
cor(data$finansat2016a, data$finansat2017a, use = "complete.obs")

data <- data %>%
  mutate(
    finansat_combined = coalesce(finansat2018a, finansat2017a, finansat2016a),
  )

sum(!is.na(data$finansat_combined))

#use earlier inequality just iterations
sum(!is.na(data$ineqjust2018c))
sum(!is.na(data$ineqjust2017f))
sum(!is.na(data$ineqjust2017c))
sum(!is.na(data$ineqjust2016f))
cor(data$ineqjust2018c, data$ineqjust2016f, use = "complete.obs")
cor(data$ineqjust2018c, data$ineqjust2017f, use = "complete.obs")
cor(data$ineqjust2017c, data$ineqjust2017f, use = "complete.obs")
cor(data$ineqjust2017c, data$ineqjust2016f, use = "complete.obs")

data <- data %>%
  mutate(
    ineqjust_combined = coalesce(ineqjust2018c, ineqjust2017f, ineqjust2017c, ineqjust2016f),
  )

sum(!is.na(data$ineqjust_combined))

#check missings after using last observation carried forward method
sum(rowSums(!is.na(cbind(data$afd2019, data$income_combined, data$finansat_combined, data$ineqjust_combined, data$GRD2017e,data$IRD_combined,
                         data$Muslim_1, data$Muslim_2, data$Muslim_3, data$Muslim_4, data$Muslim_5, data$Muslim_6
                        ))) > 0)

#rerun analysis with items that reduce na by combining answers with answers of earlier iterations
model_13 <- '
#Measurement part:
#Latent factor
islam18 =~ Muslim_1 + Muslim_2 + Muslim_3 + Muslim_4 + Muslim_5 + Muslim_6
Muslim_2~~Muslim_5;Muslim_3 ~~ Muslim_4;

#structural part 
 # mediator: islam18
  islam18 ~ a2*IRD_combined + a3*income_combined + a4*finansat_combined + a5*ineqjust_combined + 
  age2018 + sex + state + cob
  afd2019 ~ b*islam18

  # outcome: direct path to AfD later (2019)
  afd2019 ~ c2*IRD_combined + c3*income_combined + c4*finansat_combined + c5*ineqjust_combined +
  age2018 + sex + state + cob
  
  #total/indirect effects
  
    # IRD
  indIRD := a2*b
  totIRD := c2 + indIRD
  
    # income
  indinc := a3*b
  totinc := c3 + indinc
  
    # finansat
  indfinansat := a4*b
  totfinansat := c4 + indfinansat
  
    # Inequjust
  indineqjust := a5*b
  totineqjust := c5 + indineqjust
'

fit_13 <- sem(
  model_13, data = data,
  estimator = "WLSMV",
  ordered = c("afd2019"),
  missing = "pairwise", 
)

summary(fit_13, standardized = TRUE, fit.measures = TRUE)

#same but with MLR
sem_df_num <- data
sem_df_num$afd2019 <- as.numeric(sem_df_num$afd2019)
fit_13_2 <- sem(
  model_13, data = sem_df_num,
  estimator = "MLR",
  missing = "fiml"
)

summary(fit_13_2, standardized = TRUE, fit.measures = TRUE)

# prep multiple imputation dataset 
sem_vars <- c(
  "income2016base", "income2016f", "income2017f", "income2018f",
  "finansat2016a", "finansat2017a", "finansat2018a",
  
  "Muslim2016f1", "Muslim2017c1", "Muslim2017f1", "Muslim2018c1",
  "Muslim2016f2", "Muslim2017c2", "Muslim2017f2", "Muslim2018c2",
  "Muslim2016f3", "Muslim2017c3", "Muslim2017f3", "Muslim2018c3",
  "Muslim2016f4", "Muslim2017c4", "Muslim2017f4", "Muslim2018c4",
  "Muslim2016f5", "Muslim2017c5", "Muslim2017f5", "Muslim2018c5",
  "Muslim2016f6", "Muslim2017c6", "Muslim2017f6", "Muslim2018c6",
  
  "ineqjust2016f", "ineqjust2017c", "ineqjust2017f", "ineqjust2018c",
  
  "afd2017", "afd2018", "afd2019", "afd2023",
  
  "cohort", "cob", "state", "sex",
  "IRD_combined",
  "age2018"
)

ordered_vars <- c(
  "finansat2018a",
  "Muslim2018c1","Muslim2018c2","Muslim2018c3", "Muslim2018c4",
  "Muslim2018c5", "Muslim2018c6",
  "ineqjust2018c",
  
  "IRD_combined",
  "cohort"
)

binary_afd_vars <- c(
  "afd2017", "afd2018", "afd2019", "afd2023"
)

unordered_vars <- c(
  "cob", "state", "sex"
)
#I treat earlier iterations of predictors and latent as numeric as they are only auxiliary
numeric_vars <- c(
  "age2018", "income2016base", "income2016f", "income2017f", "income2018f",
  "Muslim2016f1", "Muslim2017c1", "Muslim2017f1", 
  "Muslim2016f2", "Muslim2017c2", "Muslim2017f2", 
  "Muslim2016f3", "Muslim2017c3", "Muslim2017f3", 
  "Muslim2016f4", "Muslim2017c4", "Muslim2017f4", 
  "Muslim2016f5", "Muslim2017c5", "Muslim2017f5", 
  "Muslim2016f6", "Muslim2017c6", "Muslim2017f6",
  "finansat2016a", "finansat2017a",
  "ineqjust2016f", "ineqjust2017c", "ineqjust2017f"
)

data_mi <- data %>%
  select(all_of(sem_vars)) %>%
  mutate(
    across(all_of(ordered_vars), ~ factor(.x, ordered = TRUE)),
    across(all_of(binary_afd_vars), ~ factor(.x, levels = c(0, 1), ordered = TRUE)),
    across(all_of(unordered_vars), ~ factor(.x, ordered = FALSE))
  )

#multiple imputation
imp30 <- mice(
  data_mi,
  m = 30,
  maxit = 20,
  seed = 23109
)

#check
imp30$loggedEvents
plot(imp30, c( "age2018","income2017f"))
stripplot(imp30, income2017f ~ .imp)
complete(imp30)

densityplot(imp30, scales = list(x = list(relation = "free")),layout = c(2, 1))



model_mi <- '
# measurement
islam18 =~ Muslim2018c1 + Muslim2018c2 + Muslim2018c3 + Muslim2018c4 + Muslim2018c5 + Muslim2018c6
Muslim2018c2~~Muslim2018c5;Muslim2018c3 ~~ Muslim2018c4;

# structural
islam18 ~ a2*IRD_combined + a3*income2017f + a4*finansat2018a + a5*ineqjust2018c +
          age2018 + sex + state 

afd2019 ~ b*islam18 +
          c2*IRD_combined + c3*income2017f + c4*finansat2018a + c5*ineqjust2018c +
          age2018 + sex + state 

# indirect / total effects
indIRD      := a2*b
totIRD      := c2 + indIRD

indinc      := a3*b
totinc      := c3 + indinc

indfinansat := a4*b
totfinansat := c4 + indfinansat

indineqjust := a5*b
totineqjust := c5 + indineqjust
'

fit_mi <- lavaan.mi::sem.mi(
  model = model_mi,
  data = imp30,
  ordered = c(paste0("Muslim2018c", 1:6), "afd2019"),
  estimator = "WLSMV"
)

pe_mi <- lavaan.mi::parameterEstimates.mi(
  fit_mi,
  se = TRUE,
  zstat = TRUE,
  pvalue = TRUE,
  ci = TRUE,
  fmi = TRUE,
  standardized = "std.all",
  output = "data.frame",
  remove.def = FALSE
)

effects_mi <- pe_mi %>%
  filter(
    label %in% c("b", "c2", "c3", "c4", "c5") |
      lhs %in% c(
        "indIRD", "totIRD",
        "indinc", "totinc",
        "indfinansat", "totfinansat",
        "indineqjust", "totineqjust"
      )
  ) %>%
  select(
    lhs, op, rhs, label,
    est, se, t, df, pvalue,
    ci.lower, ci.upper,
    std.all,
    fmi, riv
  ) %>%
  mutate(across(where(is.numeric), ~ round(.x, 3)))

effects_mi


#Model with GRD
model_14 <- '
#Measurement part:
#Latent factor
islam18 =~ Muslim2018c1 + Muslim2018c2 + Muslim2018c3 + Muslim2018c4 + Muslim2018c5 + Muslim2018c6
Muslim2018c2~~Muslim2018c5;Muslim2018c3 ~~ Muslim2018c4;

#structural part 
 # mediator: islam18
  islam18 ~ a2*IRD_combined + a3*income2017f + a4*finansat2017a + a5*ineqjust2018c_r + a6*GRD2017b +
  age2018 + sex + state + cob
  afd2019 ~ b*islam18

  # outcome: direct path to AfD later (2019)
  afd2019 ~ c2*IRD_combined + c3*income2017f + c4*finansat2017a + c5*ineqjust2018c_r + c6*GRD2017b +
  age2018 + sex + state + cob
  
  #total/indirect effects
  
    # IRD
  indIRD := a2*b
  totIRD := c2 + indIRD
  
    # income
  indinc := a3*b
  totinc := c3 + indinc
  
    # finansat
  indfinansat := a4*b
  totfinansat := c4 + indfinansat
  
    # Inequjust
  indineqjust := a5*b
  totineqjust := c5 + indineqjust
  
    # GRD
  indGRD := a6*b
  totGRD := c6 + indGRD
'

fit_14 <- sem(
  model_14, data = sem_df,
  estimator = "WLSMV",
  ordered = c("afd2019"),
  missing = "pairwise", 
)

summary(fit_14, standardized = TRUE, fit.measures = TRUE)

#








##same model with education

#create education variable
data <- data %>%
  mutate(
    education5_2017 = case_when(
      unied2017f == 5 ~ "5 University degree",
      unied2017f %in% c(2, 3, 4) ~ "4 Applied/other tertiary degree",
      
      unied2017f == 1 & education2017f %in% c(8, 9) ~ 
        "3 Upper secondary / university entrance, no tertiary",
      
      unied2017f == 1 & education2017f %in% c(5, 7) ~ 
        "2 Intermediate secondary",
      
      unied2017f == 1 & education2017f %in% c(2, 3, 4, 6) ~ 
        "1 Low / no lower secondary",
      
      education2017f == 1 ~ NA_character_,  # Schüler/-in / Student
      
      TRUE ~ NA_character_
    ),
    
    education5_2017 = factor(
      education5_2017,
      levels = c(
        "1 Low / no lower secondary",
        "2 Intermediate secondary",
        "3 Upper secondary / university entrance, no tertiary",
        "4 Applied/other tertiary degree",
        "5 University degree"
      ),
      ordered = TRUE
    )
  )

table(data$education5_2017, useNA = "ifany")
data <- data %>%
  mutate(
    education5_2018 = case_when(
      unied2018f == 5 ~ "5 University degree",
      unied2018f %in% c(2, 3, 4) ~ "4 Applied/other tertiary degree",
      
      unied2018f == 1 & education2018f %in% c(8, 9) ~ 
        "3 Upper secondary / university entrance, no tertiary",
      
      unied2018f == 1 & education2018f %in% c(5, 7) ~ 
        "2 Intermediate secondary",
      
      unied2018f == 1 & education2018f %in% c(2, 3, 4, 6) ~ 
        "1 Low / no lower secondary",
      
      education2018f == 1 ~ NA_character_,  # Schüler/-in / Student
      
      TRUE ~ NA_character_
    ),
    
    education5_2018 = factor(
      education5_2018,
      levels = c(
        "1 Low / no lower secondary",
        "2 Intermediate secondary",
        "3 Upper secondary / university entrance, no tertiary",
        "4 Applied/other tertiary degree",
        "5 University degree"
      ),
      ordered = TRUE
    )
  )

data <- data %>%
  mutate(
    education5_2016 = case_when(
      unied2016f == 5 ~ "5 University degree",
      unied2016f %in% c(2, 3, 4) ~ "4 Applied/other tertiary degree",
      
      unied2016f == 1 & education2016f %in% c(8, 9) ~ 
        "3 Upper secondary / university entrance, no tertiary",
      
      unied2016f == 1 & education2016f %in% c(5, 7) ~ 
        "2 Intermediate secondary",
      
      unied2016f == 1 & education2016f %in% c(2, 3, 4, 6) ~ 
        "1 Low / no lower secondary",
      
      education2016f == 1 ~ NA_character_,  # Schüler/-in / Student
      
      TRUE ~ NA_character_
    ),
    
    education5_2016 = factor(
      education5_2016,
      levels = c(
        "1 Low / no lower secondary",
        "2 Intermediate secondary",
        "3 Upper secondary / university entrance, no tertiary",
        "4 Applied/other tertiary degree",
        "5 University degree"
      ),
      ordered = TRUE
    )
  )

data <- data %>%
  mutate(
    education5_comb = coalesce(education5_2018, education5_2017, education5_2016),
  )


# central model with education included
model_15 <- '
#Measurement part:
#Latent factor
islam18 =~ Muslim_1 + Muslim_2 + Muslim_3 + Muslim_4 + Muslim_5 + Muslim_6
Muslim_2~~Muslim_5;Muslim_3 ~~ Muslim_4;

#structural part 
 # mediator: islam18
  islam18 ~ a2*IRD_combined + a3*income_combined + a4*finansat_combined + a5*ineqjust_combined + a6*education5_comb +
  age2018 + sex + state + cob
  afd2019 ~ b*islam18

  # outcome: direct path to AfD later (2019)
  afd2019 ~ c2*IRD_combined + c3*income_combined + c4*finansat_combined + c5*ineqjust_combined + c6*education5_comb +
  age2018 + sex + state + cob
  
  #total/indirect effects
  
    # IRD
  indIRD := a2*b
  totIRD := c2 + indIRD
  
    # income
  indinc := a3*b
  totinc := c3 + indinc
  
    # finansat
  indfinansat := a4*b
  totfinansat := c4 + indfinansat
  
    # Inequjust
  indineqjust := a5*b
  totineqjust := c5 + indineqjust
  
     # education
  indedu := a6*b
  totedu := c6 + indedu
'

fit_15 <- sem(
  model_15, data = data,
  estimator = "WLSMV",
  ordered = c("afd2019"),
  missing = "pairwise", 
)

summary(fit_15, standardized = TRUE, fit.measures = TRUE)



# central model with education included
model_16 <- '
#Measurement part:
#Latent factor
islam18 =~ Muslim2018c1 + Muslim2018c2 + Muslim2018c3 + Muslim2018c4 + Muslim2018c5 + Muslim2018c6
Muslim2018c2~~Muslim2018c5;Muslim2018c3 ~~ Muslim2018c4;

#structural part 
 # mediator: islam18
  islam18 ~ a2*IRD_combined + a3*income2017f + a4*finansat2017a + a5*ineqjust2018c + a6*education5_comb +
  age2018 + sex + state + cob #maybe negatively square age to have young middle agged old distinction, also think about income
  afd2019 ~ b*islam18

  # outcome: direct path to AfD later (2019)
  afd2019 ~ c2*IRD_combined + c3*income2017f + c4*finansat2017a + c5*ineqjust2018c + c6*education5_comb +
  age2018 + sex + state + cob
  
  #total/indirect effects
  
    # IRD
  indIRD := a2*b
  totIRD := c2 + indIRD
  
    # income
  indinc := a3*b
  totinc := c3 + indinc
  
    # finansat
  indfinansat := a4*b
  totfinansat := c4 + indfinansat
  
    # Inequjust
  indineqjust := a5*b
  totineqjust := c5 + indineqjust
  
       # education
  indedu := a6*b
  totedu := c6 + indedu
'


fit_16 <- sem(
  model_16, data = data,
  estimator = "WLSMV",
  ordered = c("afd2019"),
  missing = "pairwise", 
)

summary(fit_16, standardized = TRUE, fit.measures = TRUE)





##calculate some meaningful values















# check what would happen if you take islamophobia out of the model predicting afd

model_20 <- '
#Measurement part:
#Latent factor
islam18 =~ Muslim2018c1 + Muslim2018c2 + Muslim2018c3 + Muslim2018c4 + Muslim2018c5 + Muslim2018c6
Muslim2018c2~~Muslim2018c5;Muslim2018c3 ~~ Muslim2018c4;

#structural part 
 # mediator: islam18
  islam18 ~ a2*IRD_combined + a3*income2017f + a4*finansat2018a + a5*ineqjust2018c
  

  # outcome: direct path to AfD later (2019)
  afd2019 ~  c2*IRD_combined + c3*income2017f + c4*finansat2018a + c5*ineqjust2018c

'

fit_20 <- sem(
  model_20, data = sem_df,
  estimator = "WLSMV",
  ordered = c("afd2019"),
  missing = "pairwise"
)

summary(fit_20, standardized = TRUE, fit.measures = TRUE)


rm(list=setdiff(ls(), "datc"))
