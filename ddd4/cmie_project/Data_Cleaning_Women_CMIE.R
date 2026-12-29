# How are education, marital status, social group and household income 
# associated with women's employment in India between 2023 and 2025, 
# and how does the unpaid housework burden differ between employed and non-employed women?

# - Is women's employment U-shaped across education levels?
# - How does employment differ by marital status and social group, after controlling for age, urban or rural, and year?
# - Is household income associated with women's employment?
# - Do employed women carry a double burden: unpaid housework as well as paid work?

  
rm(list = ls())

library(rio)
library(dplyr)
library(labelled)
library(haven)

folder <- path.expand("~/CMIE/cmie-project/DATASETS")

POI_2023 <- import(file.path(folder, "POI/POI_JAN_APR_2023.csv"))
POI_2024 <- import(file.path(folder, "POI/POI_JAN_APR_2024.csv"))
POI_2025 <- import(file.path(folder, "POI/POI_JAN_APR_2025.csv"))

HI_JAN_2023 <- import(file.path(folder, "HI/HI_JAN_2023.csv"))
HI_FEB_2023 <- import(file.path(folder, "HI/HI_FEB_2023.csv"))
HI_MAR_2023 <- import(file.path(folder, "HI/HI_MAR_2023.csv"))
HI_APR_2023 <- import(file.path(folder, "HI/HI_APR_2023.csv"))

HI_JAN_2024 <- import(file.path(folder, "HI/HI_JAN_2024.csv"))
HI_FEB_2024 <- import(file.path(folder, "HI/HI_FEB_2024.csv"))
HI_MAR_2024 <- import(file.path(folder, "HI/HI_MAR_2024.csv"))
HI_APR_2024 <- import(file.path(folder, "HI/HI_APR_2024.csv"))

HI_JAN_2025 <- import(file.path(folder, "HI/HI_JAN_2025.csv"))
HI_FEB_2025 <- import(file.path(folder, "HI/HI_FEB_2025.csv"))
HI_MAR_2025 <- import(file.path(folder, "HI/HI_MAR_2025.csv"))
HI_APR_2025 <- import(file.path(folder, "HI/HI_APR_2025.csv"))


POI_2023 <- POI_2023 |>
  select(HH_ID, MEM_ID, RESPONSE_STATUS, MEM_STATUS, MONTH_SLOT, GENDER, AGE_YRS,
         MARITAL_STATUS, CASTE_CATEGORY, EDU, EMPLOYMENT_STATUS, TYPE_OF_EMPLOYMENT,
         TS_ON_WORK_FOR_HH_N_MEM, TS_ON_WORK_FOR_EMPLOYER, REGION_TYPE, STATE,
         R_GE15_MEM_WGT_FOR_COUNTRY_W) |>
  mutate(YEAR = 2023)

POI_2024 <- POI_2024 |>
  select(HH_ID, MEM_ID, RESPONSE_STATUS, MEM_STATUS, MONTH_SLOT, GENDER, AGE_YRS,
         MARITAL_STATUS, CASTE_CATEGORY, EDU, EMPLOYMENT_STATUS, TYPE_OF_EMPLOYMENT,
         TS_ON_WORK_FOR_HH_N_MEM, TS_ON_WORK_FOR_EMPLOYER, REGION_TYPE, STATE,
         R_GE15_MEM_WGT_FOR_COUNTRY_W) |>
  mutate(YEAR = 2024)

POI_2025 <- POI_2025 |>
  select(HH_ID, MEM_ID, RESPONSE_STATUS, MEM_STATUS, MONTH_SLOT, GENDER, AGE_YRS,
         MARITAL_STATUS, CASTE_CATEGORY, EDU, EMPLOYMENT_STATUS, TYPE_OF_EMPLOYMENT,
         TS_ON_WORK_FOR_HH_N_MEM, TS_ON_WORK_FOR_EMPLOYER, REGION_TYPE, STATE,
         R_GE15_MEM_WGT_FOR_COUNTRY_W) |>
  mutate(YEAR = 2025)

POI_ALL <- rbind(POI_2023, POI_2024, POI_2025)

POI_ALL <- POI_ALL |>
  rename(AGE = AGE_YRS,
         MEMBER_STATUS = MEM_STATUS,
         HOUSEWORK_HOURS = TS_ON_WORK_FOR_HH_N_MEM,
         PAID_WORK_HOURS = TS_ON_WORK_FOR_EMPLOYER,
         WEIGHT_RAW = R_GE15_MEM_WGT_FOR_COUNTRY_W)

dim(POI_ALL)
table(POI_ALL$YEAR)



POI_SAMPLE <- POI_ALL |>
  filter(RESPONSE_STATUS == "Accepted") |>
  filter(GENDER == "F") |>
  filter(AGE >= 15 & AGE <= 59) |>
  filter(MEMBER_STATUS != "Emigrated")

table(POI_SAMPLE$YEAR)         


HI_2023 <- rbind(HI_JAN_2023 |> select(HH_ID, RESPONSE_STATUS, TOT_INC),
                 HI_FEB_2023 |> select(HH_ID, RESPONSE_STATUS, TOT_INC),
                 HI_MAR_2023 |> select(HH_ID, RESPONSE_STATUS, TOT_INC),
                 HI_APR_2023 |> select(HH_ID, RESPONSE_STATUS, TOT_INC)) |>
  mutate(YEAR = 2023)

HI_2024 <- rbind(HI_JAN_2024 |> select(HH_ID, RESPONSE_STATUS, TOT_INC),
                 HI_FEB_2024 |> select(HH_ID, RESPONSE_STATUS, TOT_INC),
                 HI_MAR_2024 |> select(HH_ID, RESPONSE_STATUS, TOT_INC),
                 HI_APR_2024 |> select(HH_ID, RESPONSE_STATUS, TOT_INC)) |>
  mutate(YEAR = 2024)

HI_2025 <- rbind(HI_JAN_2025 |> select(HH_ID, RESPONSE_STATUS, TOT_INC),
                 HI_FEB_2025 |> select(HH_ID, RESPONSE_STATUS, TOT_INC),
                 HI_MAR_2025 |> select(HH_ID, RESPONSE_STATUS, TOT_INC),
                 HI_APR_2025 |> select(HH_ID, RESPONSE_STATUS, TOT_INC)) |>
  mutate(YEAR = 2025)

HI_ALL <- rbind(HI_2023, HI_2024, HI_2025) |>
  filter(RESPONSE_STATUS == "Accepted")

HOUSEHOLD_INCOME_YEAR <- HI_ALL |>
  group_by(HH_ID, YEAR) |>
  summarise(HOUSEHOLD_INCOME_AVERAGE = mean(TOT_INC),
            MONTHS_WITH_INCOME = n()) |>
  ungroup()

dim(HOUSEHOLD_INCOME_YEAR)      


WOMEN_DATA <- left_join(POI_SAMPLE, HOUSEHOLD_INCOME_YEAR, by = c("HH_ID", "YEAR"))

nrow(WOMEN_DATA) == nrow(POI_SAMPLE)                  
sum(is.na(WOMEN_DATA$HOUSEHOLD_INCOME_AVERAGE))       


WOMEN_DATA <- WOMEN_DATA |>
  mutate(HOUSEWORK_HOURS = ifelse(HOUSEWORK_HOURS < 0, NA, HOUSEWORK_HOURS))

WOMEN_DATA <- WOMEN_DATA |>
  mutate(PAID_WORK_HOURS = ifelse(PAID_WORK_HOURS >= 0, PAID_WORK_HOURS,
                                  ifelse(EMPLOYMENT_STATUS == "Employed", NA, 0)))

WOMEN_DATA <- WOMEN_DATA |>
  mutate(CASTE_CATEGORY = ifelse(CASTE_CATEGORY == "Not Applicable" |
                                   CASTE_CATEGORY == "Not Stated", NA, CASTE_CATEGORY))

WOMEN_DATA <- WOMEN_DATA |>
  mutate(TOTAL_WORK_HOURS = HOUSEWORK_HOURS + PAID_WORK_HOURS)


WOMEN_DATA <- WOMEN_DATA |>
  mutate(EMPLOYMENT_GROUP = case_when(
    EMPLOYMENT_STATUS == "Employed" ~ "Employed",
    EMPLOYMENT_STATUS == "Unemployed, willing and looking for a job" ~ "Unemployed, willing to work",
    EMPLOYMENT_STATUS == "Unemployed, willing but not looking for a job" ~ "Unemployed, willing to work",
    EMPLOYMENT_STATUS == "Unemployed, not willing and not looking for a job" ~ "Out of labour force"))

WOMEN_DATA <- WOMEN_DATA |>
  mutate(IS_EMPLOYED = ifelse(EMPLOYMENT_GROUP == "Employed", 1, 0))

WOMEN_DATA <- WOMEN_DATA |>
  mutate(MARITAL_GROUP = case_when(
    MARITAL_STATUS == "Unmarried" ~ "Unmarried",
    MARITAL_STATUS == "Married" ~ "Married",
    MARITAL_STATUS == "Widowed" ~ "Widowed or divorced",
    MARITAL_STATUS == "Divorced/Separated" ~ "Widowed or divorced"))

WOMEN_DATA <- WOMEN_DATA |>
  mutate(EDUCATION_GROUP = case_when(
    EDU == "No Education" | EDU == "Pre School" ~ "No schooling / pre-school",
    EDU == "1st Std. Pass" | EDU == "2nd Std. Pass" | EDU == "3rd Std. Pass" |
      EDU == "4th Std. Pass" | EDU == "5th Std. Pass" ~ "Primary",
    EDU == "6th Std. Pass" | EDU == "7th Std. Pass" | EDU == "8th Std. Pass" ~ "Middle",
    EDU == "9th Std. Pass" | EDU == "10th Std. Pass" ~ "Secondary",
    EDU == "11th Std. Pass" | EDU == "12th Std. Pass" ~ "Higher secondary ",
    EDU == "Diploma" | EDU == "Graduate" | EDU == "Post Graduate" |
      EDU == "Ph.D / M.Phil" ~ "Graduate and above"))

WOMEN_DATA <- WOMEN_DATA |>
  mutate(SOCIAL_GROUP = case_when(
    CASTE_CATEGORY == "ST" ~ "ST",
    CASTE_CATEGORY == "SC" ~ "SC",
    CASTE_CATEGORY == "OBC" ~ "OBC",
    CASTE_CATEGORY == "Upper Caste" ~ "General",
    CASTE_CATEGORY == "Intermediate Caste" ~ "General"))

WOMEN_DATA <- WOMEN_DATA |>
  mutate(EMPLOYMENT_GROUP = factor(EMPLOYMENT_GROUP,
                                   levels = c("Employed", "Unemployed, willing to work", "Out of labour force")),
         MARITAL_GROUP = factor(MARITAL_GROUP,
                                levels = c("Unmarried", "Married", "Widowed or divorced")),
         EDUCATION_GROUP = factor(EDUCATION_GROUP,
                                  levels = c("Primary (1-5)", "No schooling / pre-school", "Middle (6-8)",
                                             "Secondary (9-10)", "Higher secondary (11-12)",
                                             "Graduate and above")),
         SOCIAL_GROUP = factor(SOCIAL_GROUP, levels = c("General", "ST", "SC", "OBC")))

WOMEN_DATA <- WOMEN_DATA |>
  mutate(IS_URBAN = ifelse(REGION_TYPE == "URBAN", 1, 0))

WOMEN_DATA <- WOMEN_DATA |>
  mutate(AGE_SQUARED = AGE^2,
         LOG_HOUSEHOLD_INCOME = log(1 + HOUSEHOLD_INCOME_AVERAGE))

WOMEN_DATA <- WOMEN_DATA |>
  mutate(IN_MAIN_HOUSEWORK_SAMPLE = ifelse(YEAR <= 2024, 1, 0))


WOMEN_DATA <- WOMEN_DATA |>
  group_by(YEAR) |>
  mutate(WEIGHT_ADJUSTED = WEIGHT_RAW / mean(WEIGHT_RAW),
         INCOME_QUINTILE = ntile(HOUSEHOLD_INCOME_AVERAGE, 5)) |>
  ungroup()

WOMEN_DATA <- WOMEN_DATA |>
  mutate(INCOME_QUINTILE = factor(INCOME_QUINTILE, levels = 1:5,
                                  labels = c("Q1 (lowest)", "Q2", "Q3", "Q4", "Q5 (highest)")))


var_label(WOMEN_DATA$IS_EMPLOYED)          <- "Employed (1 = Yes, 0 = No)"
var_label(WOMEN_DATA$EMPLOYMENT_GROUP)     <- "Employment status (3 groups)"
var_label(WOMEN_DATA$MARITAL_GROUP)        <- "Marital status (3 groups)"
var_label(WOMEN_DATA$EDUCATION_GROUP)      <- "Education level (6 groups)"
var_label(WOMEN_DATA$SOCIAL_GROUP)         <- "Social group (4 categories)"
var_label(WOMEN_DATA$IS_URBAN)             <- "Urban residence (1 = Urban, 0 = Rural)"
var_label(WOMEN_DATA$AGE_SQUARED)          <- "Age squared"
var_label(WOMEN_DATA$HOUSEWORK_HOURS)      <- "Daily unpaid housework hours"
var_label(WOMEN_DATA$PAID_WORK_HOURS)      <- "Daily paid work hours"
var_label(WOMEN_DATA$TOTAL_WORK_HOURS)     <- "Daily paid + unpaid work hours"
var_label(WOMEN_DATA$LOG_HOUSEHOLD_INCOME) <- "Log of (1 + average monthly household income)"
var_label(WOMEN_DATA$INCOME_QUINTILE)      <- "Household income group within year (5 groups)"
var_label(WOMEN_DATA$WEIGHT_ADJUSTED)      <- "Member weight, rescaled within year"


table(WOMEN_DATA$YEAR)                               
table(WOMEN_DATA$EMPLOYMENT_GROUP, useNA = "ifany")   
table(WOMEN_DATA$EDUCATION_GROUP, useNA = "ifany")    
table(WOMEN_DATA$MARITAL_GROUP, useNA = "ifany")      
table(WOMEN_DATA$SOCIAL_GROUP, useNA = "ifany")      
table(WOMEN_DATA$INCOME_QUINTILE, useNA = "ifany")    

sum(is.na(WOMEN_DATA$HOUSEWORK_HOURS))                
sum(WOMEN_DATA$TOTAL_WORK_HOURS > 24, na.rm = TRUE)   

summary(WOMEN_DATA$HOUSEWORK_HOURS)
summary(WOMEN_DATA$PAID_WORK_HOURS)
summary(WOMEN_DATA$HOUSEHOLD_INCOME_AVERAGE)


WOMEN_DATA_FINAL <- WOMEN_DATA |>
  select(YEAR, MONTH_SLOT, HH_ID, MEM_ID, STATE, AGE, AGE_SQUARED, IS_URBAN,
         EMPLOYMENT_GROUP, IS_EMPLOYED, TYPE_OF_EMPLOYMENT,
         EDUCATION_GROUP, MARITAL_GROUP, SOCIAL_GROUP,
         HOUSEWORK_HOURS, PAID_WORK_HOURS, TOTAL_WORK_HOURS, IN_MAIN_HOUSEWORK_SAMPLE,
         HOUSEHOLD_INCOME_AVERAGE, LOG_HOUSEHOLD_INCOME, INCOME_QUINTILE,
         MONTHS_WITH_INCOME, WEIGHT_RAW, WEIGHT_ADJUSTED)

export(WOMEN_DATA_FINAL, file.path(folder, "WOMEN_DATA_FINAL.rds"))

write_dta(WOMEN_DATA_FINAL, file.path(folder, "WOMEN_DATA_FINAL.dta"))

CHECK_RDS <- import(file.path(folder, "WOMEN_DATA_FINAL.rds"))
CHECK_DTA <- read_dta(file.path(folder, "WOMEN_DATA_FINAL.dta"))

dim(CHECK_RDS)                           
dim(CHECK_DTA)                          
class(CHECK_RDS$EDUCATION_GROUP)         
table(CHECK_RDS$YEAR)