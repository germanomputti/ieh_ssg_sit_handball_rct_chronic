library(readxl)
library(writexl)
library(ggResidpanel)
library(dplyr)
library(ggplot2)
library(ggpmisc)


rm(list=ls()) 


#Change here for actual root directory
root=""

figures_directory=paste0(root,"/figures")

if (!dir.exists(figures_directory)) {
  dir.create(figures_directory)
}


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
data_frame=subset(data_frame,data_frame$group == "H" & data_frame$time == "W0")

data_frame$total_lean_mass=data_frame$total_lean_mass/1000
data_frame$lower_limb_lean_mass=data_frame$lower_limb_lean_mass/1000



modelo_lower_limb_lean_mass=lm(formula = hypoxic_dose ~ lower_limb_lean_mass,data=data_frame)
resid_panel(modelo_lower_limb_lean_mass,qqbands=TRUE)

modelo_total_lean_mass=lm(formula = hypoxic_dose ~ total_lean_mass ,data=data_frame)
resid_panel(modelo_total_lean_mass,qqbands=TRUE)

modelo_total_mass=lm(formula = hypoxic_dose ~ total_mass,data=data_frame) 
resid_panel(modelo_total_mass,qqbands=TRUE)


modelo_lower_limb_total_mass=lm(formula = hypoxic_dose ~ lower_limb_total_mass,data=data_frame)
resid_panel(modelo_lower_limb_total_mass,qqbands=TRUE)



data_frame$y=data_frame$hypoxic_dose


data_frame$x=data_frame$lower_limb_lean_mass
graph_lower_limb_lean_mass=ggplot(data_frame, aes(x = x, y = y)) +
  geom_point() +  
  geom_smooth(method = "lm", se = FALSE, color = "red",size=0.5) +  # regression line
  stat_poly_eq(
    aes(label = paste(..eq.label.., ..rr.label.., sep = "~~~")), # equation and r2
    formula = y ~ x,
    parse = TRUE,
    size = 4,
   family = "Times New Roman" # equation here
  ) +
  theme_classic()+
  theme(
    axis.title = element_text(family = "Times New Roman",size=12),
    axis.text = element_text(family = "Times New Roman",size=12),
    strip.text = element_text(family = "Times New Roman",size=13),
    legend.text = element_text(family = "Times New Roman",size=13),
    legend.title = element_text(family = "Times New Roman",size=13)
  )+
  scale_x_continuous(breaks = seq(20, 30, by = 2))+
  labs(x = "Lower limbs lean mass (kg)", y = "Hypoxic dose (%.h)")




data_frame$x=data_frame$total_lean_mass
graph_total_lean_mass=ggplot(data_frame, aes(x = x, y = y)) +
  geom_point() +  # dispersion
  geom_smooth(method = "lm", se = FALSE, color = "red",size=0.5) +  # regression line
  stat_poly_eq(
    aes(label = paste(..eq.label.., ..rr.label.., sep = "~~~")), # equation and r2
    formula = y ~ x,
    parse = TRUE,
    size = 4,
   family = "Times New Roman" # equation here
  ) +
  theme_classic()+
  theme(
    axis.title = element_text(family = "Times New Roman",size=12),
    axis.text = element_text(family = "Times New Roman",size=12),
    strip.text = element_text(family = "Times New Roman",size=13),
    legend.text = element_text(family = "Times New Roman",size=13),
    legend.title = element_text(family = "Times New Roman",size=13)
  )+
  #scale_x_continuous(breaks = seq(20, 30, by = 2))+
  labs(x = "Total lean mass (kg)", y = "Hypoxic dose (%.h)")






data_frame$x=data_frame$total_mass
graph_total_mass=ggplot(data_frame, aes(x = x, y = y)) +
  geom_point() +  # dispersion
  geom_smooth(method = "lm", se = FALSE, color = "red",size=0.5) +  # regression line
  stat_poly_eq(
    aes(label = paste(..eq.label.., ..rr.label.., sep = "~~~")), # equation and r2
    formula = y ~ x,
    parse = TRUE,
    size = 4,
   family = "Times New Roman" # equation here
  ) +
  theme_classic()+
  theme(
    axis.title = element_text(family = "Times New Roman",size=12),
    axis.text = element_text(family = "Times New Roman",size=12),
    strip.text = element_text(family = "Times New Roman",size=13),
    legend.text = element_text(family = "Times New Roman",size=13),
    legend.title = element_text(family = "Times New Roman",size=13)
  )+
  scale_x_continuous(breaks = seq(80, 130, by = 10))+
  labs(x = "Total mass (kg)", y = "Hypoxic dose (%.h)")



data_frame$x=data_frame$lower_limb_total_mass
graph_lower_limb_total_mass=ggplot(data_frame, aes(x = x, y = y)) +
  geom_point() +  # dispersion
  geom_smooth(method = "lm", se = FALSE, color = "red",size=0.5) +  # regression line
  stat_poly_eq(
    aes(label = paste(..eq.label.., ..rr.label.., sep = "~~~")), # equation and r2
    formula = y ~ x,
    parse = TRUE,
    size = 4,
   family = "Times New Roman" # equation here
  ) +
  theme_classic()+
  theme(
    axis.title = element_text(family = "Times New Roman",size=12),
    axis.text = element_text(family = "Times New Roman",size=12),
    strip.text = element_text(family = "Times New Roman",size=13),
    legend.text = element_text(family = "Times New Roman",size=13),
    legend.title = element_text(family = "Times New Roman",size=13)
  )+
#  scale_x_continuous(breaks = seq(80, 130, by = 10))+
  labs(x = "Lower limbs total mass (kg)", y = "Hypoxic dose (%.h)")

dev.size(units = "in")  # inches

  figure8= (graph_total_mass | graph_total_lean_mass)/(graph_lower_limb_total_mass|graph_lower_limb_lean_mass) + 
     plot_annotation(
              tag_levels = "A",
              theme = theme(
                plot.tag = element_text(family = "Times New Roman", face = "bold", size = 14)
              )
            )



ggsave(paste0(figures_directory,"/figure8.tiff"),plot=figure8, width = 7.5, height = 5.5,dpi=300)

