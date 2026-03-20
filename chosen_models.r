##The models used in this script had their assumptions checked in the "tested_models.r" file. 
#This file exists just to clarify which model was actually used among the ones that were tested (on tested_models.r)

library(readxl)
library(dplyr)
library(lme4)


rm(list=ls())

###CHANGE HERE FOR ACTUAL ROOT DIRECTORY
root=""

data_frame_directory=paste0(root,"/data.xlsx")
data_frame=read_excel(data_frame_directory)

#Organizing DF

for (i in names(data_frame)[1:3]){
    
    data_frame[[i]]=as.factor(data_frame[[i]])
}


for (i in names(data_frame)[4:ncol(data_frame)]){
    
    data_frame[[i]]=as.numeric(data_frame[[i]])
}





levels(data_frame$time)=c("W0","W6","W8")

data_frame$group <- factor(data_frame$group, levels = c("N","H"))





#Changing scale to better fit 
data_frame$best_hj=100*data_frame$best_hj
data_frame$erythrocytes_x10=10*data_frame$erythrocytes
data_frame$total_fat_mass=data_frame$total_fat_mass/1000
data_frame$total_lean_mass=data_frame$total_lean_mass/1000

#changing to positive for gamma fitting
data_frame$sprint_dec=-1*data_frame$sprint_dec




controle1 = glmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 2e5))


chosen_models= matrix(
    data= c("mss","gamma",
    "asr","gaussian",
    "dist_yoyo","gaussian",
    "mas","gamma",
    "vo2max","gaussian",
    "best_time_rsa","gamma",
    "mean_time_rsa","gamma",
    "sprint_dec","gamma",
    "best_cmj","gamma",
    "best_hj","gamma",
    "bmi","gaussian",
    "total_fat_mass","gamma",
    "total_lean_mass","gamma",
    "fat_perc","gamma",
    "total_mass","gamma",
    "erythrocytes_x10","gamma",
    "hemog","gamma",
    "hmtc","gamma",
    "epo","gamma"


    ),
    byrow=TRUE,ncol=2)

chosen_models=as.data.frame(chosen_models)
names(chosen_models)= c("variable","distribution")



create_model=function (variable,distribution,data_frame) {

if (distribution == "gamma") {

    modelo = glmer(formula=as.formula(paste0(variable, "~ group + time + group:time + (1|id)")),
data=data_frame,
family=Gamma(link="identity"),
control=glmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 2e5)))
 

} else { 
     

modelo=lmer(formula=as.formula(paste0(variable, "~ group + time + group:time + (1|id)")),data=data_frame)
 }
return (modelo)
}


models_list=list()

for (i in c(1:nrow(chosen_models))) {

variable=  chosen_models$variable[i]
distribution=   chosen_models$distribution[i]

models_list[[variable]]=create_model(variable,distribution,data_frame)

}


