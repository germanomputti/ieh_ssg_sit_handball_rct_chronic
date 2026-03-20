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

data_frame=subset(data_frame,data_frame$time == "W0")
data_frame$group <- factor(data_frame$group, levels = c("N","H"))



chosen_models= matrix(
    data= c("hrmax_mean","gaussian",
    "rpe_session_time","gaussian",
    "hypoxic_dose","gamma"


    ),
    byrow=TRUE,ncol=2)

chosen_models=as.data.frame(chosen_models)
names(chosen_models)= c("variable","distribution")



create_model=function (variable,distribution,covariable,data_frame) {

if (distribution == "gamma") {

    modelo = glm(formula=as.formula(paste0(variable, "~ group ")),
data=data_frame,
family=Gamma(link="identity"))
 

} else { 
     

modelo=lm(formula=as.formula(paste0(variable, "~ group")),data=data_frame)
 }
return (modelo)
}


models_list=list()

for (i in c(1:nrow(chosen_models))) {

variable=  chosen_models$variable[i]
distribution=   chosen_models$distribution[i]

models_list[[variable]]=create_model(variable,distribution,data_frame=data_frame)

}


