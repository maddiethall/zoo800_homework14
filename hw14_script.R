####################################
####### HOMEWORK 14 SCRIPT #########
########### MADDIE THALL ###########
####################################

library(lmtest)

baboon_df = read.csv("baboon_sim_data (2).csv")


### OBJECTIVE 1

# full model with interaction
mod1 = lm(time_spent_resting ~ time_spent_foraging * group, data = baboon_df)

# reduced model with no interaction
mod2 = lm(time_spent_resting ~ time_spent_foraging + group, data = baboon_df)

# log-likelihoods
LL1 = logLik(mod1)
LL2 = logLik(mod2)

# negative log-likelihoods
NLL1 = -as.numeric(LL1)
NLL2 = -as.numeric(LL2)

NLL1 # 195.65
NLL2 # 206.22

## model 1 has a lower NLL, so it fits the data better

lrtest(mod1, mod2)
## The interaction term significantly improves the model fit (p < 0.001)
## Ecologically, this means that the relationship between foraging time and resting time
## depends on group membership. Backward model selection also preferred the full model with interaction.


### OBJECTIVE 2

m_full = lm(time_spent_resting ~ time_spent_foraging * group, data = baboon_df)
m_main = lm(time_spent_resting ~ time_spent_foraging + group, data = baboon_df)
m_x1 = lm(time_spent_resting ~ time_spent_foraging, data = baboon_df)
m_x2 = lm(time_spent_resting ~ group, data = baboon_df)
m_int = lm(time_spent_resting ~ 1, data = baboon_df)

aic_table = data.frame(
  Model = c("Full (X1 * X2)", 
            "Main effects (X1 + X2)",
            "X1 only",
            "X2 only",
            "Intercept only"),
  AIC = c(
    AIC(m_full),
    AIC(m_main),
    AIC(m_x1),
    AIC(m_x2),
    AIC(m_int)
  )
)

aic_table[order(aic_table$AIC), ]
## The best model according to AIC is the full model with interaction
## This indicates that the effect of foraging time on resting time strongly
## depends on group membership, consistent with the likelihood ratio test results.