# Author: Selene Banuelos with help from Alejandro Schuler
# Date: 3/10/2024
# Description: estimate allostatic load (AL) scores under various modified 
# treatment policies (MTPs) in which annual average ambient PM2.5 concentrations
# are reduced by set amounts

# setup
################################################################################
# load libraries
library(dplyr)
library(lmtp) # use version 1.4.0 of 'lmtp' package for reproducibility
library(gbm) # gradient boosted regression models
library(earth) # multivariate adaptive regression splines
library(ranger) # random forests

# import custom functions
source('code/functions.R')

# import data
################################################################################
analysis_data <- read.csv('data-processed/pearls_AL_PM2.5_analysis_ready.csv')

# data wrangling
################################################################################
# factor caregiver education level
data$caregiver_edu_4groups <- factor(data$caregiver_edu_4groups,
                                     levels=c('College', # reference
                                              'Some college',
                                              'High school',
                                              'Some high school or less'))

# factor family income below 25k
data$income_FPL_100 <- factor(data$income_FPL_100,
                              levels=c(0,1),
                              labels=c('No', # reference
                                       'Yes'))

# create vector of covariate names
covariates <- c('child_age_years_exam', 
                'child_gender',
                'caregiver_edu_4groups', 
                'income_FPL_100', 
                'ndvi')

# create library of candidate learners
SL_lib <- c('SL.glm', 
            'SL.ranger', 
            'SL.earth',
            'SL.gbm')

# estimation (TMLE)
################################################################################
# create policy functions
three_unit <- policy(3)
four_unit <- policy(4)
five_unit <- policy(5)
six_unit <- policy(6)
seven_unit <- policy(7)

# estimate allostatic load scores under MTPs
# 3 ug/m3 reduction in PM2.5
set.seed(666)
reduced_3 <- lmtp_tmle(
    data = data, 
    trt = 'average_annual_pm2.5',
    outcome = 'AL_score', 
    baseline = covariates, 
    shift = three_unit, 
    outcome_type = 'continuous', 
    bounds = c(0, 10),
    learners_outcome = SL_lib,
    learners_trt = SL_lib,
    folds = 20, 
    mtp = TRUE
)

# 4 ug/m3 reduction in PM2.5
set.seed(666)
reduced_4 <- lmtp_tmle(
    data = data, 
    trt = 'average_annual_pm2.5',
    outcome = 'AL_score', 
    baseline = covariates, 
    shift = four_unit, 
    outcome_type = 'continuous', 
    bounds = c(0, 10),
    learners_outcome = SL_lib,
    learners_trt = SL_lib,
    folds = 20, 
    mtp = TRUE
)

# 5 ug/m3 reduction in PM2.5
set.seed(666)
reduced_5 <- lmtp_tmle(
    data = data, 
    trt = 'average_annual_pm2.5',
    outcome = 'AL_score', 
    baseline = covariates, 
    shift = five_unit, 
    outcome_type = 'continuous', 
    bounds = c(0, 10),
    learners_outcome = SL_lib,
    learners_trt = SL_lib,
    folds = 20, 
    mtp = TRUE
)

# 6 ug/m3 reduction in PM2.5
set.seed(666)
reduced_6 <- lmtp_tmle(
    data = data, 
    trt = 'average_annual_pm2.5',
    outcome = 'AL_score', 
    baseline = covariates, 
    shift = six_unit, 
    outcome_type = 'continuous', 
    bounds = c(0, 10),
    learners_outcome = SL_lib,
    learners_trt = SL_lib,
    folds = 20, 
    mtp = TRUE
)

# 7 ug/m3 reduction in PM2.5
set.seed(666)
reduced_7 <- lmtp_tmle(
    data = data, 
    trt = 'average_annual_pm2.5',
    outcome = 'AL_score', 
    baseline = covariates, 
    shift = seven_unit, 
    outcome_type = 'continuous', 
    bounds = c(0, 10),
    learners_outcome = SL_lib,
    learners_trt = SL_lib,
    folds = 20, 
    mtp = TRUE
)

# summarize
################################################################################
# list all results
all <- list(reduced_3,
            reduced_4,
            reduced_5,
            reduced_6,
            reduced_7
            )

# create summary of all findings
summary <- purrr::map_df(all, 
                  summarize_results, 
                  exposure = 'annual',
                  data = analysis_data
                  )

# output
################################################################################
# save all objects so they don't need to be generated again in the future
save.image('data-processed/estimation.RData')

# save summary of estimates
write.csv(summary,
          file = 'data-processed/estimation-results.csv',
          row.names = FALSE
          )

# end