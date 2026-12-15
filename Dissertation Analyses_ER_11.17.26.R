##################### load data and packages #################

.libPaths("C:/Users/Missy Dreier/Documents") # set library path

setwd("C:/Users/Missy Dreier/Box/The Hamilton Lab/Ongoing Studies/PLUS2/Data/Final Datasets/EMA/Raw Data Merged")


data <- read.csv("PLUS-2 EMA Long Format.csv") # load main dataset

# baseline data

BL <- read.csv("C:/Users/Missy Dreier/Box/The Hamilton Lab/Ongoing Studies/PLUS2/Data/Final Datasets/Baseline and CSSRS/Raw Data/PLUS-2_Baseline_Survey.csv")

# CSSRS

cssrs <- read.csv("C:/Users/Missy Dreier/Box/The Hamilton Lab/Ongoing Studies/PLUS2/Data/Final Datasets/Baseline and CSSRS/Raw Data/PLUS-2_Baseline_CSSRS.csv")


# packages

library(tidyverse)
library(summarytools)
library(parameters)
library(lme4)
library(lmerTest)
library(naniar)
library(effectsize)
library(sjPlot)
library(EMAtools)
library(nlme)
library(marginaleffects)





############################################ initial data cleaning ##################################################################

data$pid <- as.numeric(data$pid)

data <- subset(data, pid >= 2223) # subset to only my participants


data$pid <- as.factor(data$pid) # make ID a factor


## combine date and time to create "hours since study start" variable

data$submit_datetime_str <- paste(data$date, data$Survey.Submitted.Time) # bind date and time

data$submit_datetime <- as.POSIXct(data$submit_datetime_str, format = "%Y-%m-%d %H:%M:%S") # ensure correct date format

## create hours since study start variable

data <- data %>% 
  group_by(pid) %>%
  mutate(study_start_datetime = min(submit_datetime, na.rm=T),
         hours_since_study_start = as.numeric(difftime(submit_datetime, study_start_datetime, units = "hours"))) %>%
  ungroup()

## sort data by pid and chronologically for each participant 

data <- data %>%
  group_by(pid) %>%
  arrange(pid, hours_since_study_start)

################### ERSM/ERIRL vars #######################

## score ERSM negative
data <- data %>%
  mutate(across(starts_with("ERSM_"), ~ as.numeric(as.character(.x)))) # make ERSM vars numeric


items <- data[, c("ERSM_1", "ERSM_2", "ERSM_4", "ERSM_6")]

data$ERSM_sum <- rowSums(items, na.rm = TRUE)
data$ERSM_sum[rowSums(!is.na(items)) == 0] <- NA # imputes NA if none were answered

ERSM <- data %>% select("ERSM_1", "ERSM_2", "ERSM_4", "ERSM_6", "ERSM_sum")
#View(ERSM)


########################## create lagged Depression variable #########################################

  
data$mood_lag <- lag(data$Depression, n = 1, default = NA)


data$mood_c_lag <- pcenter(data$pid, data$mood_lag)

data_dep <- data %>% select("pid", "Depression", "mood_lag")

data$ERSM_center <- pcenter(data$pid, data$ERSM_sum)


################################# clean emo reg vars #####################################


### SM ER
data$sm_emoreg <- as.numeric(data$sm_emoreg)

data$ERStrategy <- as.numeric(data$sm_emoreg)

data$ERSM_yn <- ifelse(data$ERSM_sum > 0, 1, 0)


################ recode ER strategy to include doing nothing if had negative experience but no ER strategy #########

data$ERStrategy_recode <- ifelse(data$sm_emoreg==11 & data$ERSM_yn > 0, 10, data$sm_emoreg)

data$ERStrategy_recode <- ifelse(data$ERStrategy_recode==11 & data$ERSM_yn==0, NA, data$ERStrategy_recode) # code "did not have a negative SM experience" as NA

data$ERStrategy_recode <- as.factor(data$ERStrategy_recode)

data$ERStrategy_recode <- relevel(as.factor(data$ERStrategy_recode), ref = "10")
str(data$ERStrategy_recode)


### plain ER strategy without recoding

data$ERStrategy <- ifelse(data$sm_emoreg==11, NA, data$sm_emoreg) # code "did not have a negative SM experience" as NA

data$ERStrategy <- as.factor(data$ERStrategy)

data$sm_emoreg <- as.factor(data$sm_emoreg)




### relevel with "nothing" as reference category

data$ERStrategy <- relevel(as.factor(data$ERStrategy), ref = "10")




### randomized as factor
data$randomized_yn <- as.factor(data$randomized_yn)



######## merge with BL ###################

## clean gender variable

## create new transgender variable

BL$Gender_11_clean <- ifelse(BL$Gender_11=="", NA, 1)


BL$everything_but_girl <- ifelse(rowSums(BL[, c("Gender_2", "Gender_3", "Gender_4", "Gender_5", "Gender_6", "Gender_7", "Gender_8", 
                                                              "Gender_9", "Gender_10", "Gender_11_clean")], na.rm = T) >= 1, 1, 
                                        ifelse(is.na(rowSums(BL[, c("Gender_1", "Gender_2", "Gender_3", "Gender_4", "Gender_5", "Gender_6", "Gender_7", "Gender_8", 
                                                                           "Gender_9", "Gender_10", "Gender_11_clean")], na.rm = T)), NA, 0))

BL$everything_but_boy <- ifelse(rowSums(BL[, c("Gender_1", "Gender_3", "Gender_4", "Gender_5", "Gender_6", "Gender_7", "Gender_8", 
                                                             "Gender_9", "Gender_10", "Gender_11_clean")], na.rm = T) >= 1, 1,
                                       ifelse(is.na(rowSums(BL[, c("Gender_1", "Gender_2", "Gender_3", "Gender_4", "Gender_5", "Gender_6", "Gender_7", "Gender_8", 
                                                                          "Gender_9", "Gender_10", "Gender_11_clean")], na.rm = T)), NA, 0))

BL$Trans_clean <- ifelse(!is.na(BL$everything_but_girl) & BL$Sex==0 & BL$everything_but_girl==0 | (!is.na(BL$everything_but_girl) & BL$Sex==1  & BL$everything_but_boy==0), "Cisgender", 
                                ifelse(is.na(BL$everything_but_boy) | is.na(BL$everything_but_girl), "Not reported", "Transgender"))

BL <- BL %>%
  mutate(gender_clean = case_when(
    is.na(rowSums(BL[, c("Gender_1", "Gender_2", "Gender_3", "Gender_4", "Gender_5", "Gender_6", "Gender_7", "Gender_8", 
                                "Gender_9", "Gender_10", "Gender_11_clean")], na.rm = T)) ~ "Not reported",
    !is.na(Gender_1) & everything_but_girl==0 & Sex==0 ~ "Cisgender Girl",
    !is.na(Gender_2) & everything_but_boy==0 & Sex==1 ~ "Cisgender Boy",
    !is.na(Gender_1) & everything_but_girl==0 & Sex==1 ~ "Transgender Girl",
    !is.na(Gender_2) & everything_but_boy==0 & Sex==0 ~ "Transgender Boy",
    .default = "Nonbinary"
  ))

BL$gender_3 <- ifelse(BL$gender_clean=="Transgender Girl" | BL$gender_clean=="Transgender Boy" | BL$gender_clean=="Nonbinary", "Trans", BL$gender_clean)

table(BL$gender_clean)

table(BL$gender_3)

BL <- BL %>% rename("pid" = "ID")




### clean race variable 

BL <- BL %>% 
  mutate(race_clean = case_when(
    rowSums(select(., "Race_1":"Race_6"), na.rm=T) > 1 ~ "Multiracial",
    !is.na(Race_1) & rowSums(select(., "Race_1":"Race_6"), na.rm=T) == 1 ~ "American Indian/Alaska Native",
    !is.na(Race_2) & rowSums(select(., "Race_1":"Race_6"), na.rm=T) == 1 ~ "Asian",
    !is.na(Race_3) & rowSums(select(., "Race_1":"Race_6"), na.rm=T) == 1 ~ "Black",
    !is.na(Race_4) & rowSums(select(., "Race_1":"Race_6"), na.rm=T) == 1 ~ "HPI",
    !is.na(Race_5)  & rowSums(select(., "Race_1":"Race_6"), na.rm=T) == 1 ~ "White",
    !is.na(Race_6)  & rowSums(select(., "Race_1":"Race_6"), na.rm=T) == 1 ~ "Hispanic",
    !is.na(Race_7)  & rowSums(select(., "Race_1":"Race_6"), na.rm=T) == 1 ~ "Other",
    .default = "Not reported"
    
    
  ))



data_BL <- left_join(data, BL, by = "pid")


############################ missing data #########################################

mcar_df <- data %>%
  ungroup() %>%
  filter(Response.Type=="Submission") %>%
  select(-c(1:6, 8:28, 38:52, 64, 65, 70:99)) # subset to question vars asked at all prompts - once ER prompts added


mcar_df[] <- lapply(mcar_df, as.numeric)



mcar_test(mcar_df) # p = .03
vis_miss(mcar_df) # visualize missingness

gg_miss_upset(mcar_df)            # patterns of co-missingness - includes no primary study variables, indicating that primary study variables are not prominently skipped



##########################################descriptives ##################################################################
#########################################################################################################################
#########################################################################################################################

############# social media ###############

library(tidyr)

### 0) Ensure variables are in the right type
effects_ER_flex <- data %>%
  mutate(
    pid = as.character(pid),
    randomized_yn = as.integer(as.character(randomized_yn)),   # or factor; but we use 0/1 below
    ERStrategy_recode = factor(
      ERStrategy_recode,
      levels = c(1,2,3,4,5,6,7,8,9,10),
      labels = c(
        "Acceptance",
        "Problem Solving",
        "Social Support",
        "Reappraisal",
        "Emotional Expression",
        "Rumination",
        "Cognitive Avoidance",
        "Behavioral Avoidance",
        "Something Else",
        "Nothing"
      )
    )
  )

### 1) Count unique strategies per person (raw)
unique_counts <- effects_ER_flex %>%
  group_by(pid) %>%
  summarise(
    n_unique_ER_strategies = n_distinct(ERStrategy_recode[!is.na(ERStrategy_recode)]),
    .groups = "drop"
  )

### 2) Create person x strategy counts (this is your missing `er_counts`)
er_counts <- effects_ER_flex %>%
  filter(!is.na(ERStrategy_recode), !is.na(randomized_yn)) %>%
  group_by(pid, randomized_yn, ERStrategy_recode) %>%
  summarise(n = dplyr::n(), .groups = "drop")

### 3) Get overall strategy proportions within randomized_yn groups
# (overall across people, using counts)
p_yes <- er_counts %>%
  filter(randomized_yn == 1) %>%
  group_by(ERStrategy_recode) %>%
  summarise(n = sum(n), .groups = "drop") %>%
  mutate(p_yes = n / sum(n)) %>%
  select(ERStrategy_recode, p_yes)

p_no <- er_counts %>%
  filter(randomized_yn == 0) %>%
  group_by(ERStrategy_recode) %>%
  summarise(n = sum(n), .groups = "drop") %>%
  mutate(p_no = n / sum(n)) %>%
  select(ERStrategy_recode, p_no)

### 4) Weight map: how common strategy is in randomized vs nonrandomized
# Use a small epsilon to avoid divide-by-zero if a strategy is absent in one group.
eps <- 1e-8

w_map <- full_join(p_no, p_yes, by = "ERStrategy_recode") %>%
  mutate(
    p_no  = tidyr::replace_na(p_no,  0),
    p_yes = tidyr::replace_na(p_yes, 0),
    w = (p_yes + eps) / (p_no + eps)
  ) %>%
  select(ERStrategy_recode, w)

### 5) Apply weights to NONrandomized counts only
er_counts_adj <- er_counts %>%
  left_join(w_map, by = "ERStrategy_recode") %>%
  mutate(
    w = tidyr::replace_na(w, 1),
    n_adj = if_else(randomized_yn == 0, n * w, as.numeric(n))
  )

################################# plot strategy use SM ER strategies #########################

alpha_levels <- sort(unique(as.character(er_counts_adj$ERStrategy_recode)))

plot_df_adj <- er_counts_adj %>%
  mutate(
    total_n_adj_group = sum(n_adj),
    prop_adj = n_adj / total_n_adj_group
  ) %>%
  ungroup() %>%
  mutate(ERStrategy_recode = factor(as.character(ERStrategy_recode), levels = rev(alpha_levels)))

ggplot(plot_df_adj, aes(x = prop_adj, y = ERStrategy_recode)) +
  geom_col() +
  scale_x_continuous(labels = scales::percent_format()) +
  labs(
    x = "Proportion of strategies",
    y = NULL,
    title = "SM emotion regulation strategy use"
  ) +
  theme_minimal()




############### get table summmmary ################


SM_ER_summary <- plot_df_adj %>% 
  group_by(ERStrategy_recode) %>%
  summarise(N = sum(n_adj)) %>%
  mutate(Percent = N / 3735)
View(SM_ER_summary)




############################## EMA compliance ##########################################


table(data$Response.Type) # 6760 submitted/ 8820 total

####################### add week in study var ########################

## dates in correct format
data <- data %>%
  mutate(
    date = ymd(date),
    aa_start_date = ymd(aa_start_date) # parses YYYY-MM-DD safely
  )




### create max days/weeks for checking later ##################
data <- data %>%
  group_by(pid) %>%
         max_days = max(day_in_study)



data <- data %>%
  ungroup() %>%
  mutate(
    days_since_start = as.numeric(date - aa_start_date),
    week_in_study = if_else(
      days_since_start >= 0,
      floor(days_since_start / 7) + 1,
      NA_real_
    )
  )


data_days <- data %>%
  group_by(pid) %>%
  summarise(max_days = mean(max_days))

mean(data_days$max_days) # 51.10 / 7.3 weeks
sd(data_days$max_days) # 13.04

min(data_days$max_days) # 3 days (.43 weeks)
max(data_days$max_days) # 64 days (9.14 weeks)


######################################### rates of negative experiences vs. prompts #################################
### overall endorsements/completion

data$ERSM_yn <- ifelse(data$ERSM_sum > 0, 1, 0)
table(data$ERSM_yn) #  total prompts, 3735 endorsed something on 55.3% of submitted prompts, 42.3% of possible prompts (including missed)


#### check randomized prompts

table(data$randomized_yn) # total = 8820, 47% randomized, 53% unrandomized

completed <- subset(data, Response.Type == "Submission")

table(completed$randomized_yn) # total = 6760, 53.2% not randomized, 46.8% randomized


table(data$Response.Type) # 6760 submitted, 8820 total, 76.6% completion



# aren't as good/attractive/accomplished as others
length(which(data$ERSM_1 > 0)) # 2607, 29.6% of all prompts, 38.6% of submitted prompts, 69.8% of endorsements

# FOMO
length(which(data$ERSM_2 > 0)) # 2892, 32.8% of all prompts, 42.8% of submitted prompts, 77.4% of endorsements

# nervous to post
length(which(data$ERSM_4 > 0)) # 2293, 26% of all prompts, 33.9% of submitted prompts, 61.4% of endorsements

# sad or hurt bc of negative interaction
length(which(data$ERSM_6 > 0)) # 1238, 14% of all prompts, 18.3% of submitted prompts, 33.1% of endorsements

length(which(!is.na(data$ERStrategy))) # 1858,  21.1% of possible prompts endorsed some coping strategy, 27.5% of submitted prompts
length(which(data$ERStrategy==10)) # 504 = "nothing", so  true strategies, 15.4% of possible prompts and 20% of submitted prompts


### endorsed ERSM but said "didn't have a negative experience"
length(which(data$sm_emoreg==11 & data$ERSM_yn > 0)) # 2446 - 65.5% of the time they endorsed ERSM, did not acknowledge/were not aware!!




############################### RQ 1 - SM ER ############################################





m1_a <- lme(
  fixed = Depression ~ as.factor(ERStrategy_recode) + mood_c_lag + ERSM_center + randomized_yn,
  random = ~ 1 | pid,
  correlation = corCAR1(form = ~ hours_since_study_start | pid),
  data = data,
  na.action = na.omit
)


model_parameters(m1_a)



### get standardized estimates

vars <- c("Depression", "ERStrategy_recode", "mood_c_lag", "ERSM_center",
          "randomized_yn", "hours_since_study_start", "pid")

d <- data[complete.cases(data[, vars]), ]

d$Depression_z <- as.numeric(scale(d$Depression))
d$mood_c_lag_z <- as.numeric(scale(d$mood_c_lag))
d$ERSM_center_z <- as.numeric(scale(d$ERSM_center))


m1_std <- update(
  m1_a,
  fixed = Depression_z ~ as.factor(ERStrategy_recode) + mood_c_lag_z + ERSM_center_z + randomized_yn,
  data  = d
)

model_parameters(m1_std)


############## demographics ############################


data_BL[data_BL$pid == 2228, "SexOrientation"] <- 0
data_BL[data_BL$pid == 2254, "Race_2"] <- 1
data_BL[data_BL$pid == 2254, "Race_7"] <- NA

### make multiracial variable



data_BL$Multiracial <- ifelse(rowSums(data_BL[, c("Race_1", "Race_2", "Race_3", "Race_7", "Race_4", "Race_5", "Race_6")], na.rm = T) >= 2, 1, 0)



data_BL <- data_BL %>% 
  ungroup() %>%
  mutate(race_clean = case_when(
    rowSums(select(., "Race_1":"Race_6"), na.rm=T) > 1 ~ "Multiracial",
    !is.na(Race_1) & rowSums(select(., "Race_1":"Race_6"), na.rm=T) == 1 ~ "American Indian/Alaska Native",
    !is.na(Race_2) & rowSums(select(., "Race_1":"Race_6"), na.rm=T) == 1 ~ "Asian",
    !is.na(Race_3) & rowSums(select(., "Race_1":"Race_6"), na.rm=T) == 1 ~ "Black",
    !is.na(Race_4) & rowSums(select(., "Race_1":"Race_6"), na.rm=T) == 1 ~ "HPI",
    !is.na(Race_5)  & rowSums(select(., "Race_1":"Race_6"), na.rm=T) == 1 ~ "White",
    !is.na(Race_6)  & rowSums(select(., "Race_1":"Race_6"), na.rm=T) == 1 ~ "Hispanic",
    !is.na(Race_7)  & rowSums(select(., "Race_1":"Race_6"), na.rm=T) == 1 ~ "Other",
    .default = "Not reported"
    
    
  ))

table(data_BL$race_clean)





data_BL$Sexorient_clean <- ifelse(data_BL$SexOrientation==0, 0, 
                                    ifelse(is.na(data_BL$SexOrientation), NA, 1)) # clean

bl_wide <- data_BL %>%
  group_by(pid) %>%
  slice(1) %>% 
  ungroup()

table(bl_wide$race_clean)


mean(bl_wide$Age, na.rm=T)

sd(bl_wide$Age, na.rm=T)



n_white <- n_distinct(which(bl_wide$Race_5==1 & bl_wide$multiracial==0))

n_white # get number white


table(bl_wide$gender_3)


############ Cronbach's alpha MFQ #################################

MFQ <- bl_wide %>% select("MFQ_1":"MFQ_33")

psych::alpha(MFQ)




############################ further missing data analysis ############################

data_BL <- data_BL %>%
  ungroup() %>%
  mutate(
    MFQ_total = rowSums(
      select(., "MFQ_1":"MFQ_33"),
      na.rm = TRUE
    )
    
  )

data_BL$Submitted <- ifelse(data_BL$Response.Type=="Submission", 1,
                             ifelse(data_BL$Response.Type=="Missed", 0, NA))

# Predictors of missed surveys (repeated-measures version)
library(lme4)
test_completion <- glmer(Submitted ~ day_in_study + SES_Society + Age + gender_3 + race_clean + MFQ_total + (1 | pid),
              data = data_BL, family = binomial)

summary(test_completion)


data_BL$ERSM_1_miss <- as.factor(ifelse(is.na(data_BL$ERSM_1.x), 1, 0))
data_BL$ERSM_2_miss <- as.factor(ifelse(is.na(data_BL$ERSM_2.x), 1, 0))
data_BL$ERSM_4_miss <- as.factor(ifelse(is.na(data_BL$ERSM_4.x), 1, 0))
data_BL$ERSM_6_miss <- as.factor(ifelse(is.na(data_BL$ERSM_6.x), 1, 0))

data_BL$sm_emoreg_miss <- as.factor(ifelse(is.na(data_BL$sm_emoreg), 1, 0))

data_BL$Depression_miss <- as.factor(ifelse(is.na(data_BL$Depression), 1, 0))


data_BL_complete <- subset(data_BL, Response.Type=="Submission")

ERSM_1_miss <- glmer(ERSM_1_miss ~ day_in_study + Source.Name + SES_Society + Age + gender_3 + race_clean + Sexorient_clean + MFQ_total + (1 | pid),
                         data = data_BL_complete, family = binomial)

summary(ERSM_1_miss)


ERSM_2_miss <- glmer(ERSM_2_miss ~ day_in_study + Source.Name + SES_Society + Age + gender_3 + race_clean + MFQ_total + (1 | pid),
                     data = data_BL_complete, family = binomial)


summary(ERSM_2_miss)

ERSM_4_miss <- glmer(ERSM_4_miss ~ day_in_study + Source.Name +  SES_Society + Age + gender_3 + race_clean + MFQ_total + (1 | pid),
                     data = data_BL_complete, family = binomial)

summary(ERSM_4_miss)


ERSM_6_miss <- glmer(ERSM_6_miss ~ day_in_study + Source.Name + SES_Society + Age + gender_3 + race_clean + MFQ_total + (1 | pid),
                     data = data_BL_complete, family = binomial)

summary(ERSM_6_miss)


emo_reg_miss <- glmer(sm_emoreg_miss ~ day_in_study + Source.Name + SES_Society + Age + gender_3 + race_clean + MFQ_total + (1 | pid),
                     data = data_BL_complete, family = binomial)

summary(emo_reg_miss)

depression_miss <- glmer(Depression_miss ~ day_in_study + Source.Name + SES_Society + Age + gender_3 + race_clean + MFQ_total + (1 | pid),
                      data = data_BL_complete, family = binomial)

summary(depression_miss)
