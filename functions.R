# Author: Selene Banuelos
# Date: 3/10/2024
# Description: functions created for analyses

# function factory that creates modified treatment policy (MTP) functions
policy <- function(shift) { # (integer) shift amount under policy
    
    function(data, # (df) analysis data
             x # (char) observed exposure var name will be passed into 'x'
             ) {
        
        lb <- 3 # truncate shifts at lower bound of 3ug/m3 
        
        ifelse(
            data[[x]] >= (shift + lb),
            data[[x]] - shift, 
            ifelse(
                ( (shift+lb) > data[[x]] & data[[x]] > lb ),
                lb,
                data[[x]]
                )
            ) 
    } 
}

# function that creates summary of estimation results
summarize_results <- function(results, # lmtp object
                              exposure, # (char) category name for results
                              data # (df) original analysis data
                              ) {
    
    # modified treatment policy name
    policy <- results$shift %>% stringr::str_sub(2, -2)
    
    # estimated average AL score
    estimate <- results$theta
    
    # standard error
    estimate_se <- results$standard_error
    
    # 95% confidence interval
    estimate_ci_low <- results$low
    estimate_ci_high <- results$high
    
    # calculate difference between estimated and observed average AL scores
    diff <- results$theta - mean(data$AL_score)
    
    # calculate standard error from the influence function
    diff_se <- sd(results$eif - data$AL_score) / sqrt(nrow(data))
    
    # create 95% confidence interval
    diff_ci_low <- (results$theta - mean(data$AL_score) + (-1*1.96*diff_se))
    diff_ci_high <- (results$theta - mean(data$AL_score) + (1.96*diff_se))
    
    return <- data.frame(exposure, 
                         policy, 
                         estimate, 
                         estimate_se, 
                         estimate_ci_low, 
                         estimate_ci_high, 
                         diff, 
                         diff_se, 
                         diff_ci_low, 
                         diff_ci_high
                         )
}