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

source(paste0(root,"/chosen_models.r")) 

rm(list = setdiff(ls(), c("root","models_list")))




results_single_model = function(model, export_directory){

#estimated means
emmean_group_time=(emmeans(model,~group:time))
emmean_group=(emmeans(model,~group))
emmean_time=(emmeans(model,~time))

#comparisons and post-hoc tests
contrast_emmean_group_time=as.data.frame(contrast(emmean_group_time, method = "pairwise", interaction = TRUE,adjust="bonferroni"))
contrast_emmean_group_time$contrast = paste(contrast_emmean_group_time[[1]], contrast_emmean_group_time[[2]])
contrast_emmean_group_time <- contrast_emmean_group_time[, !(names(contrast_emmean_group_time) %in% names(contrast_emmean_group_time)[1:2])]
contrast_emmean_group_time <- contrast_emmean_group_time[, c("contrast", setdiff(names(contrast_emmean_group_time), "contrast"))]


post_hoc_group_time=as.data.frame(pairs(emmean_group_time,adjust="bonferroni"))
post_hoc_group=as.data.frame(pairs(emmean_group,adjust="bonferroni"))
post_hoc_time=as.data.frame(pairs(emmean_time,adjust="bonferroni"))

emmean_group_time=as.data.frame(emmean_group_time)
emmean_group=as.data.frame(emmean_group)
emmean_time=as.data.frame(emmean_time)


##model data
formula_model=formula(model) 



if (class(model)[1] == "lmerModLmerTest") {
    distribution="gaussiana"
    conf_int_fixed_effects=as.data.frame(confint(model))
} else {
    distribution=model@resp$family[1]
    conf_int_fixed_effects=as.data.frame(confint(model,method = "Wald"))
    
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

#numero de observacoes por group e time
number_observation=observed_data %>%
     count(time, group)


#adicionando o numero de observacoes nos emms
#group - amostras pareadas nos times.
nobs_group=number_observation %>%
     group_by(group) %>%
     summarise(n_obs = max(n), .groups = "drop")
emmean_group = emmean_group %>%
     left_join(nobs_group, by = "group")


#time - é diferente pq precisa somar os groups
nobs_time=number_observation %>%
     group_by(time) %>%
     summarise(n_obs = sum(n), .groups = "drop")
emmean_time = emmean_time %>%
     left_join(nobs_time, by = "time")

#group - time
nobs_group_time=number_observation %>%
     group_by(group,time) %>%
     summarise(n_obs = n, .groups = "drop")
emmean_group_time = emmean_group_time %>%
     left_join(nobs_group_time, by = c("group", "time"))


####adicionando o desvio padrao
emmean_group$sd=emmean_group$SE*sqrt(emmean_group$n_obs)
emmean_time$sd=emmean_time$SE*sqrt(emmean_time$n)
emmean_group_time$sd=emmean_group_time$SE*sqrt(emmean_group_time$n)


####Cohens d
  #group and time comparisons
  post_hoc_group_time_expanded <- post_hoc_group_time %>%
  mutate(contrast_temp = contrast) %>%
  separate(contrast_temp, into = c("group_time1", "group_time2"), sep = " - ") %>%
  relocate(group_time1, group_time2, .after = last_col())

    #adding group_time key to emmean and posthoc DFs
  emmean_group_time$group_time=paste(emmean_group_time$group,emmean_group_time$time)


  post_hoc_group_time_expanded <- post_hoc_group_time_expanded %>%
  left_join(
    emmean_group_time %>%
      select(group_time, n_obs) %>%
      rename(group_time1 = group_time, n1 = n_obs),
    by = "group_time1"
  ) %>%
  left_join(
    emmean_group_time %>%
      select(group_time, n_obs) %>%
      rename(group_time2 = group_time, n2 = n_obs),
    by = "group_time2"
  ) %>%
  left_join(
    emmean_group_time %>%
      select(group_time, sd) %>%
      rename(group_time1 = group_time, sd1 = sd),
    by = "group_time1"
  ) %>%
  left_join(
    emmean_group_time %>%
      select(group_time, sd) %>%
      rename(group_time2 = group_time, sd2 = sd),
    by = "group_time2"
  )  
  
  #pooled sd

  post_hoc_group_time_expanded$sd_pooled=sqrt(((post_hoc_group_time_expanded$n1-1)*post_hoc_group_time_expanded$sd1^2 +
  (post_hoc_group_time_expanded$n2-1)*post_hoc_group_time_expanded$sd2^2)/
  (post_hoc_group_time_expanded$n1+post_hoc_group_time_expanded$n2-2)
  )

  post_hoc_group_time_expanded$cohensd_unpaired=post_hoc_group_time_expanded$estimate/post_hoc_group_time_expanded$sd_pooled
  post_hoc_group_time_expanded$cohensd_paired=(post_hoc_group_time_expanded$estimate/(post_hoc_group_time_expanded$SE*sqrt(min(post_hoc_group_time_expanded$n1,post_hoc_group_time_expanded$n2))))

  #Confidence interval for cohens d

  post_hoc_group_time_expanded$CI_cohensd_unpaired=1.96*sqrt(
    ((post_hoc_group_time_expanded$n1+post_hoc_group_time_expanded$n2)/(post_hoc_group_time_expanded$n1*post_hoc_group_time_expanded$n2)) +
    (post_hoc_group_time_expanded$cohensd_unpaired^2/(2*(post_hoc_group_time_expanded$n1+post_hoc_group_time_expanded$n2)))
  )

  post_hoc_group_time_expanded$CI_cohensd_paired=1.96*sqrt(
    (1/min(post_hoc_group_time_expanded$n1,post_hoc_group_time_expanded$n2)) +
    (post_hoc_group_time_expanded$cohensd_paired^2/(2*min(post_hoc_group_time_expanded$n1,post_hoc_group_time_expanded$n2)))
  )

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

  #time only (repeated measures)

  post_hoc_time_expanded <- post_hoc_time %>%
  mutate(contrast_temp = contrast) %>%
  separate(contrast_temp, into = c("time1", "time2"), sep = " - ") %>%
  relocate(time1, time2, .after = last_col())

  post_hoc_time_expanded<- post_hoc_time_expanded %>%
  left_join(
    emmean_time %>%
      select(time, n_obs) %>%
      rename(time1 = time, n1 = n_obs),
    by = "time1"
  ) %>%
  left_join(
    emmean_time %>%
      select(time, n_obs) %>%
      rename(time2 = time, n2 = n_obs),
    by = "time2"
  ) %>%
  left_join(
    emmean_time %>%
      select(time, sd) %>%
      rename(time1 = time, sd1 = sd),
    by = "time1"
  ) %>%
  left_join(
    emmean_time %>%
      select(time, sd) %>%
      rename(time2 = time, sd2 = sd),
    by = "time2"
  )


  post_hoc_time_expanded$sd_pooled=sqrt(((post_hoc_time_expanded$n1-1)*post_hoc_time_expanded$sd1^2 +
  (post_hoc_time_expanded$n2-1)*post_hoc_time_expanded$sd2^2)/
  (post_hoc_time_expanded$n1+post_hoc_time_expanded$n2-2)
  )


  post_hoc_time_expanded$cohensd_paired=(post_hoc_time_expanded$estimate/(post_hoc_time_expanded$SE*sqrt(min(post_hoc_time_expanded$n1,post_hoc_time_expanded$n2))))

  #confidence interval for cohens d

  post_hoc_time_expanded$CI_cohensd_paired=1.96*sqrt(
    (1/min(post_hoc_time_expanded$n1,post_hoc_time_expanded$n2)) +
    (post_hoc_time_expanded$cohensd_paired^2/(2*min(post_hoc_time_expanded$n1,post_hoc_time_expanded$n2)))
  )



#####Adjusting paired/unpaired cohens d for group and time comparisons

  post_hoc_group_time_expanded <- post_hoc_group_time_expanded %>%
  separate(group_time1, into = c("group1", "time1"), sep = " ") %>%
  relocate(group1, time1, .after = p.value)


  post_hoc_group_time_expanded <- post_hoc_group_time_expanded %>%
  separate(group_time2, into = c("group2", "time2"), sep = " ") %>%
  relocate(group2, time2, .after = time1) 

  post_hoc_group_time_expanded$paired_unpaired=post_hoc_group_time_expanded$group1 == post_hoc_group_time_expanded$group2
  post_hoc_group_time_expanded$cohensd_model=ifelse(
  post_hoc_group_time_expanded$paired_unpaired,
  post_hoc_group_time_expanded$cohensd_paired,
  post_hoc_group_time_expanded$cohensd_unpaired)

  post_hoc_group_time_expanded$CI_cohensd_model=ifelse(
  post_hoc_group_time_expanded$paired_unpaired,
  post_hoc_group_time_expanded$CI_cohensd_paired,
  post_hoc_group_time_expanded$CI_cohensd_unpaired)


  post_hoc_group_time_expanded$upper_CI_cohends_model= post_hoc_group_time_expanded$cohensd_model +
  post_hoc_group_time_expanded$CI_cohensd_model

  post_hoc_group_time_expanded$lower_CI_cohends_model= post_hoc_group_time_expanded$cohensd_model -
  post_hoc_group_time_expanded$CI_cohensd_model





  post_hoc_group_time_expanded=post_hoc_group_time_expanded[,!names(post_hoc_group_time_expanded) %in% c("key",
  "cohensd_unpaired",    "cohensd_paired",       
  "CI_cohensd_unpaired", "CI_cohensd_paired","paired_unpaired")]



  ##### renaming collumns 
  names(post_hoc_group_expanded)[names(post_hoc_group_expanded)== "cohensd_unpaired"] = "cohensd_model"
  names(post_hoc_group_expanded)[names(post_hoc_group_expanded)== "CI_cohensd_unpaired"] = "CI_cohensd_model"

  names(post_hoc_time_expanded)[names(post_hoc_time_expanded)== "cohensd_paired"] = "cohensd_model"   
  names(post_hoc_time_expanded)[names(post_hoc_time_expanded)== "CI_cohensd_paired"] = "CI_cohensd_model"
  #####

  ##adding upper and lower CI for cohens d and for estimates
  post_hoc_time_expanded$lower_CI_cohends_model= post_hoc_time_expanded$cohensd_model -
  post_hoc_time_expanded$CI_cohensd_model

  post_hoc_time_expanded$upper_CI_cohends_model= post_hoc_time_expanded$cohensd_model +
  post_hoc_time_expanded$CI_cohensd_model

  post_hoc_group_expanded$lower_CI_cohends_model= post_hoc_group_expanded$cohensd_model -
  post_hoc_group_expanded$CI_cohensd_model

  post_hoc_group_expanded$upper_CI_cohends_model= post_hoc_group_expanded$cohensd_model +
  post_hoc_group_expanded$CI_cohensd_model


###Removing unused columns and adjusting DFs for p<0.05

 ##############
post_hoc_group_time=post_hoc_group_time_expanded[,names(post_hoc_group_time_expanded) %in% c(
   "contrast"  ,        "estimate"   ,       "SE"  ,             
 "df"       ,         "z.ratio"     , "t.ratio",      "p.value"   ,       
 "cohensd_model"  ,  "CI_cohensd_model",
  "lower_CI_cohends_model","upper_CI_cohends_model"
)]


post_hoc_group=post_hoc_group_expanded[,names(post_hoc_group_expanded) %in% c(
   "contrast"  ,        "estimate"   ,       "SE"  ,             
 "df"       ,         "z.ratio"     , "t.ratio",     "p.value"   ,       
 "cohensd_model"  ,  "CI_cohensd_model" , 
 "lower_CI_cohends_model","upper_CI_cohends_model" 
)]

post_hoc_time=post_hoc_time_expanded[,names(post_hoc_time_expanded) %in% c(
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



contrast_emmean_group_time$cohensd_model=NA
contrast_emmean_group_time$CI_cohensd_model=NA 
contrast_emmean_group_time$upper_CI_cohends_model=NA 
contrast_emmean_group_time$lower_CI_cohends_model=NA 






fixed_effects$post_hoc="fixed_effect"
post_hoc_group_time$post_hoc="group_time"
post_hoc_group$post_hoc="group"
post_hoc_time$post_hoc="time"
contrast_emmean_group_time$post_hoc="slope"

contrast_emmean_group_time$estimate_CI=NA 
contrast_emmean_group_time$upperCI_estimate=NA 
contrast_emmean_group_time$lowerCI_estimate=NA 


fixed_effects$estimate_CI=NA 
fixed_effects$upperCI_estimate=NA 
fixed_effects$lowerCI_estimate=NA 



post_hoc_group_time$estimate_CI=post_hoc_group_time$SE*1.96
post_hoc_group_time$upperCI_estimate=post_hoc_group_time$estimate + post_hoc_group_time$estimate_CI
post_hoc_group_time$lowerCI_estimate=post_hoc_group_time$estimate - post_hoc_group_time$estimate_CI

post_hoc_group$estimate_CI=post_hoc_group$SE*1.96
post_hoc_group$upperCI_estimate=post_hoc_group$estimate + post_hoc_group$estimate_CI
post_hoc_group$lowerCI_estimate=post_hoc_group$estimate - post_hoc_group$estimate_CI

post_hoc_time$estimate_CI=post_hoc_time$SE*1.96
post_hoc_time$upperCI_estimate=post_hoc_time$estimate + post_hoc_time$estimate_CI
post_hoc_time$lowerCI_estimate=post_hoc_time$estimate - post_hoc_time$estimate_CI



names(post_hoc_group_time)=column_names
names(post_hoc_group)=column_names
names(post_hoc_time)=column_names
names(fixed_effects)=column_names
names(contrast_emmean_group_time)=column_names



results_all_p_values=rbind(fixed_effects,post_hoc_group_time,post_hoc_group,post_hoc_time,contrast_emmean_group_time)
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
"Emm group time"=emmean_group_time,
"Emm group" = emmean_group,
"Emm time"= emmean_time,
"Contr group time"=contrast_emmean_group_time,
"Post hoc group time"= post_hoc_group_time,
"Post hoc group"= post_hoc_group,
"Post hoc time"= post_hoc_time)


file_name=paste(as.character(formula_model)[2])

emmean_group_time$variable=as.character(formula_model)[2]
emmean_group$variable = as.character(formula_model)[2]
emmean_time$variable = as.character(formula_model)[2]







write_xlsx(results_model,paste0(export_directory,"/",file_name,".xlsx"))

return(list(emmean_group_time=emmean_group_time,
emmean_group = emmean_group,
emmean_time = emmean_time,
results_p_005=results_p_005))

}








#######################
######
###
##
#
##### Creating output DFs

emm_group_time=data.frame(
    group=character(0),
    time=character(0),
    emmean=numeric(0),
    SE=numeric(0),
    df=numeric(0),
    lower.CL=numeric(0),
    upper.CL=numeric(0),
    n_obs=numeric(0),
    sd=numeric(0),
    variable=character(0),
    group_time=character(0)
)

emm_time=data.frame(
    time=character(0),
    emmean=numeric(0),
    SE=numeric(0),
    df=numeric(0),
    lower.CL=numeric(0),
    upper.CL=numeric(0),
    n_obs=numeric(0),
    sd=numeric(0),
    variable=character(0)
)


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
output_directory=paste0(root,"/created models")

if (!dir.exists(output_directory)) {
  dir.create(output_directory)
}





for (i in 1:length(models_list)) { 

model=models_list[[i]]
formula_model=formula(model)

    output_model=results_single_model(model,output_directory)
    
    emm_group_time=rbind(emm_group_time,output_model[[1]])
    
    emm_group=rbind(emm_group,output_model[[2]])
    
    emm_time=rbind(emm_time,output_model[[3]])
    
    p_005=rbind(p_005,output_model[[4]])
    

}





estimated_means=list("Emm group"=emm_group,
"Emm group time"=emm_group_time,
"Emm time" = emm_time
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



if (!dir.exists(paste0(root,"/models summary"))) {
  dir.create(paste0(root,"/models summary"))
}

write_xlsx(p_005,paste0(root,"/models summary/p_005.xlsx"))
write_xlsx(estimated_means,paste0(root,"/models summary/emms.xlsx"))