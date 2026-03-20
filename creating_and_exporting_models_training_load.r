##This script creates and exports each model and two spreadsheets containing estimated means and all comparisons with p<0.05 for all models

library(emmeans)
library(tibble)
library(dplyr)
library(tidyr)
library(stringr)
library(jtools)
library(lmerTest)
library(writexl)
rm(list=ls()) 

###CHANGE HERE FOR ACTUAL ROOT DIRECTORY
root=""

source(paste0(root,"/chosen_models_training_load.r")) 

rm(list = setdiff(ls(), c("root","models_list")))




results_single_model = function(model, export_directory){

#estimated means

emmean_group=(emmeans(model,~group))


#post-hoc tests



post_hoc_group=as.data.frame(pairs(emmean_group,adjust="bonferroni"))



emmean_group=as.data.frame(emmean_group)



##model data
formula_model=formula(model) 



    if (class(model)[1] == "lm") {
    distribution="gaussian"

    } else {
    distribution=model$family[1]

    
    }



#Fixed Effects
fixed_effects=as.data.frame(summary(model)$coefficients)
fixed_effects <- rownames_to_column(fixed_effects, var = "contrast")

#####When gamma distribution is used, there is no df column on fixed effects coeficients
#This column needs to be added here so we can later on use rbind() to have a summary from the results

if(length(fixed_effects) == 5){  
    fixed_effects$df=NA
    fixed_effects <- fixed_effects[, c(1:3, ncol(fixed_effects), 4:(ncol(fixed_effects) - 1))] 
} 



model_data=data.frame(
distribution=distribution,
formula_model=paste(as.character(formula_model)[2],
as.character(formula_model)[1],
as.character(formula_model)[3]),
aic=AIC(model),
total_observations=nobs(model))



# Observed and predicted data

fitted_data = fitted(model)
observed_data = model.frame(model)
observed_data$observed = fitted_data

#number of observations by group
number_observation=observed_data %>%
     count(group)


#adding n_obs in emms
#group
nobs_group=number_observation %>%
     group_by(group) %>%
     summarise(n_obs = max(n), .groups = "drop")
emmean_group = emmean_group %>%
     left_join(nobs_group, by = "group")




####adicionando o desvio padrao
emmean_group$sd=emmean_group$SE*sqrt(emmean_group$n_obs)



####Cohens d

  #group only
  post_hoc_group_expanded <- post_hoc_group %>%
  mutate(contrast_temp = contrast) %>%
  separate(contrast_temp, into = c("group1", "group2"), sep = " - ") %>%
  relocate(group1, group2, .after = last_col())

  post_hoc_group_expanded<- post_hoc_group_expanded %>%
  left_join(
    emmean_group %>%
      select(group, n_obs) %>%
      rename(group1 = group, n1 = n_obs),
    by = "group1"
  ) %>%
  left_join(
    emmean_group %>%
      select(group, n_obs) %>%
      rename(group2 = group, n2 = n_obs),
    by = "group2"
  ) %>%
  left_join(
    emmean_group %>%
      select(group, sd) %>%
      rename(group1 = group, sd1 = sd),
    by = "group1"
  ) %>%
  left_join(
    emmean_group %>%
      select(group, sd) %>%
      rename(group2 = group, sd2 = sd),
    by = "group2"
  )


  post_hoc_group_expanded$sd_pooled=sqrt(((post_hoc_group_expanded$n1-1)*post_hoc_group_expanded$sd1^2 +
  (post_hoc_group_expanded$n2-1)*post_hoc_group_expanded$sd2^2)/
  (post_hoc_group_expanded$n1+post_hoc_group_expanded$n2-2)
  )

  post_hoc_group_expanded$cohensd_unpaired=post_hoc_group_expanded$estimate/post_hoc_group_expanded$sd_pooled

  post_hoc_group_expanded$CI_cohensd_unpaired=1.96*sqrt(
    ((post_hoc_group_expanded$n1+post_hoc_group_expanded$n2)/(post_hoc_group_expanded$n1*post_hoc_group_expanded$n2)) +
    (post_hoc_group_expanded$cohensd_unpaired^2/(2*(post_hoc_group_expanded$n1+post_hoc_group_expanded$n2)))
  )





  ##### renaming collumns 
  names(post_hoc_group_expanded)[names(post_hoc_group_expanded)== "cohensd_unpaired"] = "cohensd_model"
  names(post_hoc_group_expanded)[names(post_hoc_group_expanded)== "CI_cohensd_unpaired"] = "CI_cohensd_model"

  #####

  ##adding upper and lower CI for cohens d and for estimates
  
  post_hoc_group_expanded$lower_CI_cohends_model= post_hoc_group_expanded$cohensd_model -
  post_hoc_group_expanded$CI_cohensd_model

  post_hoc_group_expanded$upper_CI_cohends_model= post_hoc_group_expanded$cohensd_model +
  post_hoc_group_expanded$CI_cohensd_model


###Removing unused columns and adjusting DFs for p<0.05

 ##############


post_hoc_group=post_hoc_group_expanded[,names(post_hoc_group_expanded) %in% c(
   "contrast"  ,        "estimate"   ,       "SE"  ,             
 "df"       ,         "z.ratio"     , "t.ratio",     "p.value"   ,       
 "cohensd_model"  ,  "CI_cohensd_model" , 
 "lower_CI_cohends_model","upper_CI_cohends_model" 
)]





column_names=c("tested_difference","estimate","SE","df","tvalue_zvalue","pvalue",       
 "cohensd_model"  ,  "CI_cohensd_model" ,
 "lower_CI_cohends_model","upper_CI_cohends_model","post_hoc","estimate_CI",
"upperCI_estimate","lowerCI_estimate")


#no cohens d or CI
fixed_effects$cohensd_model=NA
fixed_effects$CI_cohensd_model=NA 
fixed_effects$upper_CI_cohends_model=NA 
fixed_effects$lower_CI_cohends_model=NA 






fixed_effects$post_hoc="fixed_effect"

post_hoc_group$post_hoc="group"


fixed_effects$estimate_CI=NA 
fixed_effects$upperCI_estimate=NA 
fixed_effects$lowerCI_estimate=NA 




post_hoc_group$estimate_CI=post_hoc_group$SE*1.96
post_hoc_group$upperCI_estimate=post_hoc_group$estimate + post_hoc_group$estimate_CI
post_hoc_group$lowerCI_estimate=post_hoc_group$estimate - post_hoc_group$estimate_CI





names(post_hoc_group)=column_names

names(fixed_effects)=column_names




results_all_p_values=rbind(fixed_effects,post_hoc_group)
results_all_p_values$variable=as.character(formula(model))[2]
results_p_005=subset(results_all_p_values,results_all_p_values$pvalue < 0.05)

#removing intercept hypothesis test
results_p_005=subset(results_p_005,results_p_005$tested_difference != "(Intercept)")





#random effects
random_effects=as.data.frame(summ(model)$rcoeftable)



#results
results_model=list("model"=model_data,
"N obs" = number_observation,
"Fixed effects" = fixed_effects,
"Random effects"= random_effects,
"Predicted"= observed_data,

"Emm group" = emmean_group,



"Post hoc group"= post_hoc_group
)


file_name=paste(as.character(formula_model)[2])


emmean_group$variable = as.character(formula_model)[2]








write_xlsx(results_model,paste0(export_directory,"/",file_name,".xlsx"))

return(list(
emmean_group = emmean_group,

results_p_005=results_p_005))

}








#######################
######
###
##
#
##### Creating output DFs




emm_group=data.frame(
    group=character(0),
    emmean=numeric(0),
    SE=numeric(0),
    df=numeric(0),
    lower.CL=numeric(0),
    upper.CL=numeric(0),
    n_obs=numeric(0),
    sd=numeric(0),
    variable=character(0)
)

p_005=data.frame(
    tested_difference=character(0),
    estimate=numeric(0),
    SE=numeric(0),
    df=numeric(0),
    tvalue_zvalue=numeric(0),
    pvalue=numeric(0),
    cohensd_model=numeric(0),
    CI_cohensd_model=numeric(0),
    lower_CI_cohends_model=numeric(0),
    upper_CI_cohends_model=numeric(0),
    post_hoc = character(0),
    estimate_CI=numeric(0),
    upperCI_estimate=numeric(0),
    lowerCI_estimate=numeric(0),
    variable=character(0)
)




####output directory
output_directory=paste0(root,"/created models – training load")

if (!dir.exists(output_directory)) {
  dir.create(output_directory)
}





for (i in 1:length(models_list)) { 

model=models_list[[i]]
formula_model=formula(model)
print(formula_model)

    output_model=results_single_model(model,output_directory)
    print(formula_model)

    emm_group=rbind(emm_group,output_model[[1]])
    print(formula_model)
    p_005=rbind(p_005,output_model[[1]])
    print(formula_model)

}





estimated_means=list("Emm group"=emm_group


)


#Emmeans package uses asymp.LCL or lower.CL to indicate confidence limits depending on distribution.
#This next function will join both columns. 
estimated_means= lapply(estimated_means, function(emm_data){

if(!"lower.CL" %in% names(emm_data)) {
    emm_data$lower.CL=emm_data$asymp.LCL
    emm_data$upper.CL=emm_data$asymp.UCL
}

emm_data$lower.CL=ifelse(is.na(emm_data$lower.CL), emm_data$asymp.LCL,emm_data$lower.CL)
emm_data$upper.CL=ifelse(is.na(emm_data$upper.CL), emm_data$asymp.UCL,emm_data$upper.CL)

emm_data$CI=emm_data$emmean-emm_data$lower.CL
emm_data=emm_data[,!names(emm_data) %in% c("asymp.LCL","asymp.UCL")]

 return(emm_data) 
})



if (!dir.exists(paste0(root,"/models summary - training load"))) {
  dir.create(paste0(root,"/models summary - training load"))
}

write_xlsx(p_005,paste0(root,"/models summary - training load/p_005.xlsx"))
write_xlsx(estimated_means,paste0(root,"/models summary - training load/emms.xlsx"))