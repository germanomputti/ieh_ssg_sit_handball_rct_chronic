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

data_frame$group <- factor(data_frame$group, levels = c("N","H"))



##Function for exploratory visual analysis 

exploratory_graphs=function(variable,data_frame) {

boxplot(data_frame[[variable]] ~ time:group,data=data_frame,ylab=variable)
boxplot(data_frame[[variable]] ~ time,data=data_frame,ylab=variable)


groups=levels(data_frame[["group"]])

for (i in c(1:length(groups))) {

     data_frame_filtrados <- data_frame[
      data_frame[["group"]] == groups[i],
    ]

graph=ggplot(data_frame_filtrados, 
aes(x = time, y = .data[[variable]], group = id, color = id)) +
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

print(model@call$data)


residpanel=resid_panel(model, smoother = TRUE, qqbands = TRUE)
print(residpanel)

print(AIC(model))

return()

}

#Control for glmer()
controle1 = glmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 2e5))




#maximal sprint speed

exploratory_graphs("mss",data_frame)
model_gaussian_mss=lmer(formula=mss ~ group + time + group:time + (1|id),data=data_frame) 

check_models(model_gaussian_mss)

model_gamma_mss=glmer(formula=mss ~ group + time + group:time + (1|id),
data=data_frame,
family=Gamma(link="identity"),
control=controle1)


check_models(model_gamma_mss)

dev.off()

###ASR



exploratory_graphs("asr",data_frame)
model_gaussian_asr=lmer(formula=asr ~ group + time + group:time + (1|id),data=data_frame) 

check_models(model_gaussian_asr)

model_gamma_asr=glmer(formula=asr ~ group + time + group:time + (1|id),
data=data_frame,
family=Gamma(link="identity"),
control=controle1)


check_models(model_gamma_asr)



######dist_yoyo
exploratory_graphs("dist_yoyo",data_frame)

model_gaussian_dist_yoyo=lmer(formula=dist_yoyo ~ group + time + group:time + (1|id),data=data_frame) 

check_models(model_gaussian_dist_yoyo)

model_gamma_dist_yoyo=glmer(formula=dist_yoyo ~ group + time + group:time + (1|id),
data=data_frame,
family=Gamma(link="identity"),
control=controle1)

check_models(model_gamma_dist_yoyo)


dev.off()
#######mas
exploratory_graphs("mas",data_frame)

model_gaussian_mas=lmer(formula=mas ~ group + time + group:time + (1|id),data=data_frame) 

check_models(model_gaussian_mas)

model_gamma_mas=glmer(formula=mas ~ group + time + group:time + (1|id),
data=data_frame,
family=Gamma(link="identity"),
control=controle1)

check_models(model_gamma_mas)



dev.off()
######vo2max
exploratory_graphs("vo2max",data_frame)

model_gaussian_vo2max=lmer(formula=vo2max ~ group + time + group:time + (1|id),data=data_frame) 

check_models(model_gaussian_vo2max)

model_gamma_vo2max=glmer(formula=vo2max ~ group + time + group:time + (1|id),
data=data_frame,
family=Gamma(link="identity"),
control=controle1)

check_models(model_gamma_vo2max)



dev.off()
#####best_time_rsa
exploratory_graphs("best_time_rsa",data_frame)

model_gaussian_best_time_rsa=lmer(formula=best_time_rsa ~ group + time + group:time + (1|id),data=data_frame) 

check_models(model_gaussian_best_time_rsa)

model_gamma_best_time_rsa=glmer(formula=best_time_rsa ~ group + time + group:time + (1|id),
data=data_frame,
family=Gamma(link="identity"),
control=controle1)

check_models(model_gamma_best_time_rsa)



dev.off()
######mean_time_rsa

exploratory_graphs("mean_time_rsa",data_frame)

model_gaussian_mean_time_rsa=lmer(formula=mean_time_rsa ~ group + time + group:time + (1|id),data=data_frame) 

check_models(model_gaussian_mean_time_rsa)

model_gamma_mean_time_rsa=glmer(formula=mean_time_rsa ~ group + time + group:time + (1|id),
data=data_frame,
family=Gamma(link="identity"),
control=controle1)

check_models(model_gamma_mean_time_rsa)



dev.off()

#########sprint_dec
#x(-1) for gamma distribution. 

data_frame$sprint_dec=-1*data_frame$sprint_dec

exploratory_graphs("sprint_dec",data_frame)

model_gaussian_sprint_dec=lmer(formula=sprint_dec ~ group + time + group:time + (1|id),data=data_frame) 

check_models(model_gaussian_sprint_dec)

model_gamma_sprint_dec=glmer(formula=sprint_dec ~ group + time + group:time + (1|id),
data=data_frame,
family=Gamma(link="identity"),
control=controle1)

check_models(model_gamma_sprint_dec)


dev.off()

##### best_cmj

exploratory_graphs("best_cmj",data_frame)

model_gaussian_best_cmj=lmer(formula=best_cmj ~ group + time + group:time + (1|id),data=data_frame) 

check_models(model_gaussian_best_cmj)

model_gamma_best_cmj=glmer(formula=best_cmj ~ group + time + group:time + (1|id),
data=data_frame,
family=Gamma(link="identity"),
control=controle1)

check_models(model_gamma_best_cmj)




dev.off()


######best_hj 
#in cm
data_frame$best_hj=100*data_frame$best_hj


exploratory_graphs("best_hj",data_frame)

model_gaussian_best_hj=lmer(formula=best_hj ~ group + time + group:time + (1|id),data=data_frame) 

check_models(model_gaussian_best_hj)

model_gamma_best_hj=glmer(formula=best_hj ~ group + time + group:time + (1|id),
data=data_frame,
family=Gamma(link="identity"),
control=controle1)

check_models(model_gamma_best_hj)




dev.off()


#####bmi
exploratory_graphs("bmi",data_frame)

model_gaussian_bmi=lmer(formula=bmi ~ group + time + group:time + (1|id),data=data_frame) 

check_models(model_gaussian_bmi)

model_gamma_bmi=glmer(formula=bmi ~ group + time + group:time + (1|id),
data=data_frame,
family=Gamma(link="identity"),
control=controle1)

check_models(model_gamma_bmi)



dev.off()

#####total_fat_mass
#in kg
data_frame$total_fat_mass=data_frame$total_fat_mass/1000
exploratory_graphs("total_fat_mass",data_frame)

model_gaussian_total_fat_mass=lmer(formula=total_fat_mass ~ group + time + group:time + (1|id),data=data_frame) 

check_models(model_gaussian_total_fat_mass)

model_gamma_total_fat_mass=glmer(formula=total_fat_mass ~ group + time + group:time + (1|id),
data=data_frame,
family=Gamma(link="identity"),
control=controle1)

check_models(model_gamma_total_fat_mass)



dev.off()
####total_lean_mass

#in kg
data_frame$total_lean_mass=data_frame$total_lean_mass/1000
exploratory_graphs("total_lean_mass",data_frame)

model_gaussian_total_lean_mass=lmer(formula=total_lean_mass ~ group + time + group:time + (1|id),data=data_frame) 

check_models(model_gaussian_total_lean_mass)

model_gamma_total_lean_mass=glmer(formula=total_lean_mass ~ group + time + group:time + (1|id),
data=data_frame,
family=Gamma(link="identity"),
control=controle1)

check_models(model_gamma_total_lean_mass)


dev.off()

#####fat_perc


exploratory_graphs("fat_perc",data_frame)

model_gaussian_fat_perc=lmer(formula=fat_perc ~ group + time + group:time + (1|id),data=data_frame) 

check_models(model_gaussian_fat_perc)

model_gamma_fat_perc=glmer(formula=fat_perc ~ group + time + group:time + (1|id),
data=data_frame,
family=Gamma(link="identity"),
control=controle1)

check_models(model_gamma_fat_perc)


dev.off()

########total_mass



exploratory_graphs("total_mass",data_frame)

model_gaussian_total_mass=lmer(formula=total_mass ~ group + time + group:time + (1|id),data=data_frame) 

check_models(model_gaussian_total_mass)

model_gamma_total_mass=glmer(formula=total_mass ~ group + time + group:time + (1|id),
data=data_frame,
family=Gamma(link="identity"),
control=controle1)

check_models(model_gamma_total_mass)

dev.off()
####erythrocytes


#x10 for better fitting

data_frame$erythrocytes_x10=10*data_frame$erythrocytes

exploratory_graphs("erythrocytes_x10",data_frame)

model_gaussian_erythrocytes_x10=lmer(formula=erythrocytes_x10 ~ group + time + group:time + (1|id),data=data_frame) 

check_models(model_gaussian_erythrocytes_x10)

model_gamma_erythrocytes_x10=glmer(formula=erythrocytes_x10 ~ group + time + group:time + (1|id),
data=data_frame,
family=Gamma(link="identity"),
control=controle1)

check_models(model_gamma_erythrocytes_x10)




dev.off()
#######hemog




exploratory_graphs("hemog",data_frame)

model_gaussian_hemog=lmer(formula=hemog ~ group + time + group:time + (1|id),data=data_frame) 

check_models(model_gaussian_hemog)

model_gamma_hemog=glmer(formula=hemog ~ group + time + group:time + (1|id),
data=data_frame,
family=Gamma(link="identity"),
control=controle1)

check_models(model_gamma_hemog)




dev.off()
######hmtc


exploratory_graphs("hmtc",data_frame)

model_gaussian_hmtc=lmer(formula=hmtc ~ group + time + group:time + (1|id),data=data_frame) 

check_models(model_gaussian_hmtc)

model_gamma_hmtc=glmer(formula=hmtc ~ group + time + group:time + (1|id),
data=data_frame,
family=Gamma(link="identity"),
control=controle1)

check_models(model_gamma_hmtc)



dev.off()

#epo

exploratory_graphs("epo",data_frame)

model_gaussian_epo=lmer(formula=epo ~ group + time + group:time + (1|id),data=data_frame) ###singular fit

check_models(model_gaussian_epo)

model_gamma_epo=glmer(formula=epo ~ group + time + group:time + (1|id),
data=data_frame,
family=Gamma(link="identity"),
control=controle1)

check_models(model_gamma_epo)

