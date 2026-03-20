###This code was used exclusively for testing the possible models, in accordance with the methodology described in the article.

library(readxl)
library(dplyr)
library(writexl)
library(lme4)
library(ggResidpanel)
library(lattice)
library(ggplot2)
library(lmerTest) 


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



##Function for exploratory visual analysis 

exploratory_graphs=function(variable,data_frame) {


boxplot(data_frame[[variable]] ~ group,data=data_frame,ylab=variable)


groups=levels(data_frame[["group"]])

for (i in c(1:length(groups))) {

     data_frame_filtrados <- data_frame[
      data_frame[["group"]] == groups[i],
    ]

graph=ggplot(data_frame_filtrados, 
aes(x = group, y = .data[[variable]], group = id, color = id)) +
  geom_line() +  
  geom_point() + 
  labs(
    title = paste(variable, "for",groups[i] ,"by id."),
    x = "Time",
    y = variable,
    color = "id"
  ) +
  theme_minimal()
print(graph)


}}





###Checking model assumption. 
  #This function was used directly in R terminal, after the creation of each model. 

check_models = function (model) {

print(formula(model))
    if (class(model)[1] == "lm") {
    print("gaussian")

    } else {
    print(model$family[1])

    
    }


residpanel=resid_panel(model, smoother = TRUE, qqbands = TRUE)
print(residpanel)

print(AIC(model))

return()

}

#Control for glmer()
controle1 = glmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 2e5))



###hrmax_mean

model_hrmax_mean_gaussian=lm(hrmax_mean ~ group, data=data_frame)

check_models(model_hrmax_mean_gaussian)

model_hrmax_mean_gamma=glm(hrmax_mean ~ group, data=data_frame, family=Gamma(link="identity")) 
check_models(model_hrmax_mean_gamma)

dev.off()
#pressupostos ok



##rpe_session_time
model_rpe_session_time_gaussian=lm(rpe_session_time ~ group, data=data_frame)

check_models(model_rpe_session_time_gaussian)

model_rpe_session_time_gamma=glm(rpe_session_time ~ group, data=data_frame, family=Gamma(link="identity")) 
check_models(model_rpe_session_time_gamma)

dev.off()

###hypoxic_dose

model_hypoxic_dose_gaussian=lm(hypoxic_dose ~ group, data=data_frame)

check_models(model_hypoxic_dose_gaussian)

model_hypoxic_dose_gamma=glm(hypoxic_dose ~ group, data=data_frame, family=Gamma(link="identity")) 
check_models(model_hypoxic_dose_gamma)

dev.off()