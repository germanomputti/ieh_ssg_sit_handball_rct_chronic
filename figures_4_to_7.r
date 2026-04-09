library(tibble)
library(emmeans)
library(dplyr)
library(cowplot)
library(tidyr)
library(stringr)
library(ggplot2)
library(readxl)
library(extrafont)
library(gridExtra)
library(patchwork)

rm(list=ls()) 


#Change here for actual root directory
root=""

source(paste0(root,"/chosen_models.r")) 

rm(list = setdiff(ls(), c("root","models_list")))

figures_directory=paste0(root,"/figures")

if (!dir.exists(figures_directory)) {
  dir.create(figures_directory)
}



#figure4 dist yoyo, vo2max




plot_variable_vo2max <- function(variable) {

model=models_list[[variable]]

df_individual = model.frame(model)
df_emmean = as.data.frame(emmeans(model,~group:time))
if( sum(names(df_emmean)[c(6,7)] == c("asymp.LCL", "asymp.UCL")) == 2) {
names(df_emmean)[c(6,7)] = c("lower.CL","upper.CL")
}
levels(df_emmean$time)= c("W0","W6","W7")
levels(df_individual$time)= c("W0","W6","W7")
levels(df_emmean$group)=c("NOR","IEH")
levels(df_individual$group)=c("NOR","IEH")
df_individual$group <- factor(df_individual$group, levels = c("IEH", "NOR"))
df_emmean$group <- factor(df_emmean$group, levels = c("IEH", "NOR"))

names(df_individual) [1] = "valor_id"
  

  ggplot() +
    # Individual lines
    geom_line(data = df_individual,
              aes(x = time, y = valor_id, group = id, color = group), 
              alpha = 0.3, position = position_dodge(width = 0.2)) +
    
    # Individual points
    geom_point(data = df_individual,
               aes(x = time, y = valor_id, group = id,color = group,shape=group), 
                alpha = 0.3,
                size=2, position = position_dodge(width = 0.2)) +


        # Mean lines
    geom_line(data = df_emmean, 
              aes(x = time, y = emmean, group = group, color = group), 
              size = 1.0,
              position = position_dodge(width = 0.3)) +
    
    #Mean points
    geom_point(data = df_emmean, 
               aes(x = time, y = emmean, color = group,shape=group), 
               size = 4, fill = "white",
               position = position_dodge(width = 0.3)) +
    
    # Confidence intervals
 
    geom_errorbar(data = df_emmean, 
                aes(x = time, ymin = lower.CL, ymax = upper.CL, color = group), 
                width = 0.2, size = 0.7,
                position = position_dodge(width = 0.3))  +

    labs(title = NULL,
         x = "Week",
         y = expression(VO[2][MAX]*" (ml·kg"^{-1}*"·min"^{-1}*")")) 
}
graph_vo2 <- plot_variable_vo2max("vo2max")


     
#dist_yoyo

plot_variable_dist_yoyo <- function(variable) {

model=models_list[[variable]]

df_individual = model.frame(model)
df_emmean = as.data.frame(emmeans(model,~group:time))
if( sum(names(df_emmean)[c(6,7)] == c("asymp.LCL", "asymp.UCL")) == 2) {
names(df_emmean)[c(6,7)] = c("lower.CL","upper.CL")
}
levels(df_emmean$time)= c("W0","W6","W7")
levels(df_individual$time)= c("W0","W6","W7")
levels(df_emmean$group)=c("NOR","IEH")
levels(df_individual$group)=c("NOR","IEH")
df_individual$group <- factor(df_individual$group, levels = c("IEH", "NOR"))
df_emmean$group <- factor(df_emmean$group, levels = c("IEH", "NOR"))

names(df_individual) [1] = "valor_id"
  

  #ggplot(df_subset, aes(x = time, y = emmean, color = group, shape= group,group = group)) +
  ggplot() +
    # Individual lines
    geom_line(data = df_individual,
              aes(x = time, y = valor_id, group = id, color = group), 
              alpha = 0.3, position = position_dodge(width = 0.2)) +
    
    # Individual points
    geom_point(data = df_individual,
               aes(x = time, y = valor_id, group = id,color = group,shape=group), 
                alpha = 0.3,
                size=2, position = position_dodge(width = 0.2)) +


        # Mean lines
    geom_line(data = df_emmean, 
              aes(x = time, y = emmean, group = group, color = group), 
              size = 1.0,
              position = position_dodge(width = 0.3)) +
    
    #Mean points
    geom_point(data = df_emmean, 
               aes(x = time, y = emmean, color = group,shape=group), 
               size = 4, fill = "white",
               position = position_dodge(width = 0.3)) +
    
    # Confidence intervals
 
    geom_errorbar(data = df_emmean, 
                aes(x = time, ymin = lower.CL, ymax = upper.CL, color = group), 
                width = 0.2, size = 0.7,
                position = position_dodge(width = 0.3))  +

    labs(title = NULL,
         x = "Week",
         y = "Total distance – YoYo IR1 (m)") 

     
}

graph_dist_yoyo <- plot_variable_dist_yoyo("dist_yoyo")



## adjusting y axis limits
    graph_dist_yoyo = graph_dist_yoyo +
        scale_y_continuous(limits = c(100, 2100), breaks = seq(400, 2000, 400))

    graph_vo2= graph_vo2+
        scale_y_continuous(limits = c(37, 54), breaks = seq(30, 60, 2.5))
  
##differences

df_sig_dist_yoyo_groups <- data.frame(
  time = c("W6", "W7", "W6", "W7"),   #x axis names
  group = c("NOR", "NOR", "IEH", "IEH"), # groups
  y = c(1600, 1700, 1600, 1700),            #symbol above mean point
  label = c("*", "*", "*", "*")          # symbol
)

df_sig_dist_yoyo_pooled <- data.frame(
  time = c("W6", "W7"),   #x axis names
   y = c(2000, 2000),            #symbol above mean point
  label = c("#", "#")# symbol
)

graph_dist_yoyo= graph_dist_yoyo+
  geom_text(data = df_sig_dist_yoyo_groups, 
          aes(x = time, y = y, label = label, group=group),
          position = position_dodge(width = 0.3),
          size = 7,
          color = "black")+
  geom_text(data = df_sig_dist_yoyo_pooled, 
          aes(x = time, y = y, label = label),
          position = position_dodge(width = 0.3),
          size = 4,
          color = "black")    



          df_sig_dist_yoyo_groups <- data.frame(
  time = c("W6", "W7", "W6", "W7"),   #x axis names
  group = c("NOR", "NOR", "IEH", "IEH"), # groups
  y = c(1600, 1700, 1600, 1700),            #symbol above mean point
  label = c("*", "*", "*", "*")          # symbol
)

#vo2
df_sig_vo2_groups <- data.frame(
  time = c("W6", "W7", "W6", "W7"),   #x axis names
  group = c("NOR", "NOR", "IEH", "IEH"), # groups
  y = c(49, 50.7, 49, 50.7),            #symbol above mean point
  label = c("*", "*", "*", "*")          # symbol
)

df_sig_vo2_pooled <- data.frame(
  time = c("W6", "W7"),   #x axis names
   y = c(53, 53),            #symbol above mean point
  label = c("#", "#")# symbol
)

graph_vo2= graph_vo2+
  geom_text(data = df_sig_vo2_groups, 
          aes(x = time, y = y, label = label, group=group),
          position = position_dodge(width = 0.3),
          size = 7,
          color = "black")+
  geom_text(data = df_sig_vo2_pooled, 
          aes(x = time, y = y, label = label),
          position = position_dodge(width = 0.3),
          size = 4,
          color = "black")    

#adding standard_theme
standard_theme = theme_minimal() +
  theme(
    text = element_text(family = "serif", size = 12),
    axis.title.x = element_text(family = "serif", size = 12),
    axis.title.y = element_text(
      family = "serif", size = 12,
      margin = margin(t = 0, r = 10, b = 0, l = 0)
    ),
    axis.text = element_text(family = "serif", size = 11),
    panel.grid.major.x = element_blank(),
    legend.position="none"
  )

  graph_dist_yoyo = graph_dist_yoyo +
    standard_theme

 graph_vo2= graph_vo2+
  standard_theme


plots =  (graph_dist_yoyo | graph_vo2) +
  plot_annotation(tag_levels = "A") 

legend <- get_legend(
  graph_vo2 +
    theme(
      legend.position = "top",
      legend.direction = "horizontal",
      legend.title = element_blank(),
      
      legend.background = element_rect(
        color = "black",
        fill = "white",
        linewidth = 0.25
      ),
    legend.spacing.y = unit(0.05, "cm"),
      legend.key.height = unit(0.35, "cm")
    ) +
    guides(
      color = guide_legend(
        ncol = 1,
        override.aes = list(
          size = 2,
          linetype = 1
        )
      )
   
    )
)

figure4 <- ggdraw() +
  draw_plot(plots) +
  draw_plot(legend,
            x = 0.05,   # horizontal
            y = 0.8,  # vertical
            width = 0.3,
            height = 0.06)




######figura5: mas, mss, asr

############### mas
plot_variable_mas <- function(variable) {

    model=models_list[[variable]]

    df_individual = model.frame(model)
    df_emmean = as.data.frame(emmeans(model,~group:time))
    if( sum(names(df_emmean)[c(6,7)] == c("asymp.LCL", "asymp.UCL")) == 2) {
    names(df_emmean)[c(6,7)] = c("lower.CL","upper.CL")
    }
    names(df_individual) [1] = "valor_id"
levels(df_emmean$time)= c("W0","W6","W7")
levels(df_individual$time)= c("W0","W6","W7")
levels(df_emmean$group)=c("NOR","IEH")
levels(df_individual$group)=c("NOR","IEH")
df_individual$group <- factor(df_individual$group, levels = c("IEH", "NOR"))
df_emmean$group <- factor(df_emmean$group, levels = c("IEH", "NOR"))

  
  ggplot() +
    # Individual lines
    geom_line(data = df_individual,
              aes(x = time, y = valor_id, group = id, color = group), 
              alpha = 0.3, position = position_dodge(width = 0.2)) +
    
    # Individual points
    geom_point(data = df_individual,
               aes(x = time, y = valor_id, group = id,color = group,shape=group), 
                alpha = 0.3,
                size=2, position = position_dodge(width = 0.2)) +


        # Mean lines
    geom_line(data = df_emmean, 
              aes(x = time, y = emmean, group = group, color = group), 
              size = 1.0,
              position = position_dodge(width = 0.3)) +
    
    #Mean points
    geom_point(data = df_emmean, 
               aes(x = time, y = emmean, color = group,shape=group), 
               size = 4, fill = "white",
               position = position_dodge(width = 0.3)) +
    
    # Confidence intervals
 
    geom_errorbar(data = df_emmean, 
                aes(x = time, ymin = lower.CL, ymax = upper.CL, color = group), 
                width = 0.2, size = 0.7,
                position = position_dodge(width = 0.3))  +

     labs(title = NULL,
         x = "Week",
          y = expression("Maximal aerobic speed (km·h"^{-1}*")")) 
  
     
}

graph_mas <- plot_variable_mas("mas")

#Mss
plot_variable_mss <- function(variable) {

    model=models_list[[variable]]

    df_individual = model.frame(model)
    df_emmean = as.data.frame(emmeans(model,~group:time))
    if( sum(names(df_emmean)[c(6,7)] == c("asymp.LCL", "asymp.UCL")) == 2) {
    names(df_emmean)[c(6,7)] = c("lower.CL","upper.CL")
    }
    names(df_individual) [1] = "valor_id"
levels(df_emmean$time)= c("W0","W6","W7")
levels(df_individual$time)= c("W0","W6","W7")
levels(df_emmean$group)=c("NOR","IEH")
levels(df_individual$group)=c("NOR","IEH")
df_individual$group <- factor(df_individual$group, levels = c("IEH", "NOR"))
df_emmean$group <- factor(df_emmean$group, levels = c("IEH", "NOR"))

  
  ggplot() +
    # Individual lines
    geom_line(data = df_individual,
              aes(x = time, y = valor_id, group = id, color = group), 
              alpha = 0.3, position = position_dodge(width = 0.2)) +
    
    # Individual points
    geom_point(data = df_individual,
               aes(x = time, y = valor_id, group = id,color = group,shape=group), 
                alpha = 0.3,
                size=2, position = position_dodge(width = 0.2)) +


        # Mean lines
    geom_line(data = df_emmean, 
              aes(x = time, y = emmean, group = group, color = group), 
              size = 1.0,
              position = position_dodge(width = 0.3)) +
    
    #Mean points
    geom_point(data = df_emmean, 
               aes(x = time, y = emmean, color = group,shape=group), 
               size = 4, fill = "white",
               position = position_dodge(width = 0.3)) +
    
    # Confidence intervals
 
    geom_errorbar(data = df_emmean, 
                aes(x = time, ymin = lower.CL, ymax = upper.CL, color = group), 
                width = 0.2, size = 0.7,
                position = position_dodge(width = 0.3))  +

     labs(title = NULL,
         x = "Week",
          y = expression("Maximal sprint speed (km·h"^{-1}*")")) 
   
}

graph_mss <- plot_variable_mss("mss")

#ASR
plot_variable_asr <- function(variable) {

    model=models_list[[variable]]

    df_individual = model.frame(model)
    df_emmean = as.data.frame(emmeans(model,~group:time))
    if( sum(names(df_emmean)[c(6,7)] == c("asymp.LCL", "asymp.UCL")) == 2) {
    names(df_emmean)[c(6,7)] = c("lower.CL","upper.CL")
    }
    names(df_individual) [1] = "valor_id"
levels(df_emmean$time)= c("W0","W6","W7")
levels(df_individual$time)= c("W0","W6","W7")
levels(df_emmean$group)=c("NOR","IEH")
levels(df_individual$group)=c("NOR","IEH")
df_individual$group <- factor(df_individual$group, levels = c("IEH", "NOR"))
df_emmean$group <- factor(df_emmean$group, levels = c("IEH", "NOR"))

  
  ggplot() +
    # Individual lines
    geom_line(data = df_individual,
              aes(x = time, y = valor_id, group = id, color = group), 
              alpha = 0.3, position = position_dodge(width = 0.2)) +
    
    # Individual points
    geom_point(data = df_individual,
               aes(x = time, y = valor_id, group = id,color = group,shape=group), 
                alpha = 0.3,
                size=2, position = position_dodge(width = 0.2)) +


        # Mean lines
    geom_line(data = df_emmean, 
              aes(x = time, y = emmean, group = group, color = group), 
              size = 1.0,
              position = position_dodge(width = 0.3)) +
    
    #Mean points
    geom_point(data = df_emmean, 
               aes(x = time, y = emmean, color = group,shape=group), 
               size = 4, fill = "white",
               position = position_dodge(width = 0.3)) +
    
    # Confidence intervals
 
    geom_errorbar(data = df_emmean, 
                aes(x = time, ymin = lower.CL, ymax = upper.CL, color = group), 
                width = 0.2, size = 0.7,
                position = position_dodge(width = 0.3))  +

     labs(title = NULL,
         x = "Week",
          y = expression("Anaerobic speed reserve (km·h"^{-1}*")")) 
 
     
}

graph_asr <- plot_variable_asr("asr")

#########


## adjusting y axis limits
    graph_mas = graph_mas +
        scale_y_continuous(limits = c(13,16.7), breaks = seq(13, 16, 1))

     graph_mss = graph_mss +
        scale_y_continuous(limits = c(25,36), breaks = seq(25, 36, 1))
  
    graph_asr= graph_asr+
        scale_y_continuous(limits = c(10.5, 21), breaks = seq(11, 21, 1))
  
##differences

#mas

df_sig_mas_groups <- data.frame(
  time = c("W6", "W7", "W6", "W7"),   #x axis names
  group = c("NOR", "NOR", "IEH", "IEH"), # groups
  y = c(15.9, 16, 15.9, 16),            #symbol above mean point
  label = c("*", "*", "*", "*")          # symbol
)

df_sig_mas_pooled <- data.frame(
  time = c("W6", "W7"),   #x axis names
   y = c(16.4, 16.5),            #symbol above mean point
  label = c("#", "#")# symbol
)

graph_mas= graph_mas+
  geom_text(data = df_sig_mas_groups, 
          aes(x = time, y = y, label = label, group=group),
          position = position_dodge(width = 0.3),
          size = 7,
          color = "black")+
  geom_text(data = df_sig_mas_pooled, 
          aes(x = time, y = y, label = label),
          position = position_dodge(width = 0.3),
          size = 4,
          color = "black")    



###Asr


df_sig_asr_pooled <- data.frame(
  time = c("W6", "W7"),   #x axis names
   y = c(19, 19),            #symbol above mean point
  label = c("#", "#")# symbol
)

graph_asr= graph_asr+

  geom_text(data = df_sig_asr_pooled, 
          aes(x = time, y = y, label = label),
          position = position_dodge(width = 0.3),
          size = 4,
          color = "black")    

#adding standard_theme
 
standard_theme = theme_minimal() +
  theme(
    text = element_text(family = "serif", size = 12),
    axis.title.x = element_text(family = "serif", size = 12),
    axis.title.y = element_text(
      family = "serif", size = 12,
      margin = margin(t = 0, r = 10, b = 0, l = 0)
    ),
    axis.text = element_text(family = "serif", size = 11),
    panel.grid.major.x = element_blank(),
    legend.position="none"
  )

  graph_mas = graph_mas +
    standard_theme

graph_mss = graph_mss +
    standard_theme

 graph_asr= graph_asr+
  standard_theme

plots5 =  (graph_mas | graph_mss | graph_asr) + 
     plot_annotation(tag_levels = "A") 

legend5 <- get_legend(
  graph_mas +
    theme(
      legend.position = "top",legend.direction = "horizontal",legend.title = element_blank(),
      legend.background = element_rect(color = "black",fill = "white",linewidth = 0.25),
      
    legend.spacing.y = unit(0.05, "cm"),
      legend.key.height = unit(0.35, "cm")
    ) +
    guides(
      color = guide_legend(ncol = 1,override.aes = list(size = 2,linetype = 1))   
    )
)

figure5 <- ggdraw() +
  draw_plot(plots5) +
  draw_plot(legend5,
            x = 0.0001,   # horizontal
            y = 0.85,  # vertical
            width = 0.3,
            height = 0.06)











############# figura 6:mean time, best time, sprint dec RSA
#############


plot_variable_mean_time_rsa <- function(variable) {
    model=models_list[[variable]]

    df_individual = model.frame(model)
    df_emmean = as.data.frame(emmeans(model,~group:time))
    if( sum(names(df_emmean)[c(6,7)] == c("asymp.LCL", "asymp.UCL")) == 2) {
    names(df_emmean)[c(6,7)] = c("lower.CL","upper.CL")
    }
    names(df_individual) [1] = "valor_id"
levels(df_emmean$time)= c("W0","W6","W7")
levels(df_individual$time)= c("W0","W6","W7")
levels(df_emmean$group)=c("NOR","IEH")
levels(df_individual$group)=c("NOR","IEH")
df_individual$group <- factor(df_individual$group, levels = c("IEH", "NOR"))
df_emmean$group <- factor(df_emmean$group, levels = c("IEH", "NOR"))

  
  ggplot() +
    # Individual lines
    geom_line(data = df_individual,
              aes(x = time, y = valor_id, group = id, color = group), 
              alpha = 0.3, position = position_dodge(width = 0.2)) +
    
    # Individual points
    geom_point(data = df_individual,
               aes(x = time, y = valor_id, group = id,color = group,shape=group), 
                alpha = 0.3,
                size=2, position = position_dodge(width = 0.2)) +


        # Mean lines
    geom_line(data = df_emmean, 
              aes(x = time, y = emmean, group = group, color = group), 
              size = 1.0,
              position = position_dodge(width = 0.3)) +
    
    #Mean points
    geom_point(data = df_emmean, 
               aes(x = time, y = emmean, color = group,shape=group), 
               size = 4, fill = "white",
               position = position_dodge(width = 0.3)) +
    
    # Confidence intervals
 
geom_errorbar(data = df_emmean, 
                aes(x = time, ymin = lower.CL, ymax = upper.CL, color = group), 
                width = 0.2, size = 0.7,
                position = position_dodge(width = 0.3))  +
    labs(title = NULL,
         x = "Week",
         y = expression("Mean time - RSA (s)")) 
}

graph_mean_time_rsa=plot_variable_mean_time_rsa("mean_time_rsa")




###########
plot_variable_best_time_rsa <- function(variable) {
    model=models_list[[variable]]

    df_individual = model.frame(model)
    df_emmean = as.data.frame(emmeans(model,~group:time))
    if( sum(names(df_emmean)[c(6,7)] == c("asymp.LCL", "asymp.UCL")) == 2) {
    names(df_emmean)[c(6,7)] = c("lower.CL","upper.CL")
    }
    names(df_individual) [1] = "valor_id"
levels(df_emmean$time)= c("W0","W6","W7")
levels(df_individual$time)= c("W0","W6","W7")
levels(df_emmean$group)=c("NOR","IEH")
levels(df_individual$group)=c("NOR","IEH")
df_individual$group <- factor(df_individual$group, levels = c("IEH", "NOR"))
df_emmean$group <- factor(df_emmean$group, levels = c("IEH", "NOR"))

    ggplot() +
    # Individual lines
    geom_line(data = df_individual,
              aes(x = time, y = valor_id, group = id, color = group), 
              alpha = 0.3, position = position_dodge(width = 0.2)) +
    
    # Individual points
    geom_point(data = df_individual,
               aes(x = time, y = valor_id, group = id,color = group,shape=group), 
                alpha = 0.3,
                size=2, position = position_dodge(width = 0.2)) +


        # Mean lines
    geom_line(data = df_emmean, 
              aes(x = time, y = emmean, group = group, color = group), 
              size = 1.0,
              position = position_dodge(width = 0.3)) +
    
    #Mean points
    geom_point(data = df_emmean, 
               aes(x = time, y = emmean, color = group,shape=group), 
               size = 4, fill = "white",
               position = position_dodge(width = 0.3)) +
    
    # Confidence intervals
 
geom_errorbar(data = df_emmean, 
                aes(x = time, ymin = lower.CL, ymax = upper.CL, color = group), 
                width = 0.2, size = 0.7,
                position = position_dodge(width = 0.3))  +
    labs(title = NULL,
         x = "Week",
         y = expression("Best time - RSA (s)")) 
}

graph_best_time_rsa=plot_variable_best_time_rsa("best_time_rsa")


#sprint_dec
plot_variable_sprint_dec <- function(variable) {
    model=models_list[[variable]]

    df_individual = model.frame(model)
    df_emmean = as.data.frame(emmeans(model,~group:time))
    if( sum(names(df_emmean)[c(6,7)] == c("asymp.LCL", "asymp.UCL")) == 2) {
    names(df_emmean)[c(6,7)] = c("lower.CL","upper.CL")
    }
    names(df_individual) [1] = "valor_id"
levels(df_emmean$time)= c("W0","W6","W7")
levels(df_individual$time)= c("W0","W6","W7")
levels(df_emmean$group)=c("NOR","IEH")
levels(df_individual$group)=c("NOR","IEH")
df_individual$group <- factor(df_individual$group, levels = c("IEH", "NOR"))
df_emmean$group <- factor(df_emmean$group, levels = c("IEH", "NOR"))

  #ggplot(df_subset, aes(x = time, y = emmean, color = group, shape= group,group = group)) +
  ggplot() +
    # Individual lines
    geom_line(data = df_individual,
              aes(x = time, y = valor_id, group = id, color = group), 
              alpha = 0.3, position = position_dodge(width = 0.2)) +
    
    # Individual points
    geom_point(data = df_individual,
               aes(x = time, y = valor_id, group = id,color = group,shape=group), 
                alpha = 0.3,
                size=2, position = position_dodge(width = 0.2)) +


        # Mean lines
    geom_line(data = df_emmean, 
              aes(x = time, y = emmean, group = group, color = group), 
              size = 1.0,
              position = position_dodge(width = 0.3)) +
    
    #Mean points
    geom_point(data = df_emmean, 
               aes(x = time, y = emmean, color = group,shape=group), 
               size = 4, fill = "white",
               position = position_dodge(width = 0.3)) +
    
    # Confidence intervals
 
geom_errorbar(data = df_emmean, 
                aes(x = time, ymin = lower.CL, ymax = upper.CL, color = group), 
                width = 0.2, size = 0.7,
                position = position_dodge(width = 0.3))  +
    labs(title = NULL,
         x = "Week",
         y = expression("Percentage of sprint decrement (%)")) 
}

graph_sprint_dec=plot_variable_sprint_dec("sprint_dec")



## adjusting y axis limits
    graph_best_time_rsa = graph_best_time_rsa +
        scale_y_continuous(limits = c(5.6,7.5), breaks = seq(6.0, 7.5, 0.5))

     graph_mean_time_rsa = graph_mean_time_rsa +
        scale_y_continuous(limits = c(6,8), breaks = seq(6, 8, 0.5))
  
    graph_sprint_dec= graph_sprint_dec+
        scale_y_continuous(limits = c(2.4, 12.1), breaks = seq(3, 12, 1.5))
  
##differences

#mean time

df_sig_mean_time_rsa_groups <- data.frame(
  time = c("W7",  "W7"),   #x axis names
  group = c("NOR",  "IEH"), # groups
  y = c(7.15,7.15),            #symbol above mean point
  label = c("*", "*")          # symbol
)

df_sig_mean_time_rsa_pooled <- data.frame(
  time = c("W6", "W7"),   #x axis names
   y = c(7.4, 7.4),            #symbol above mean point
  label = c("#", "#")# symbol
)

graph_mean_time_rsa= graph_mean_time_rsa+
  geom_text(data = df_sig_mean_time_rsa_groups, 
          aes(x = time, y = y, label = label, group=group),
          position = position_dodge(width = 0.3),
          size = 7,
          color = "black")+
  geom_text(data = df_sig_mean_time_rsa_pooled, 
          aes(x = time, y = y, label = label),
          position = position_dodge(width = 0.3),
          size = 4,
          color = "black")    



###best_time_rsa


df_sig_best_time_rsa_pooled <- data.frame(
  time = c("W6", "W7"),   #x axis names
   y = c(7, 7),            #symbol above mean point
  label = c("#", "#")# symbol
)

graph_best_time_rsa= graph_best_time_rsa+

  geom_text(data = df_sig_best_time_rsa_pooled, 
          aes(x = time, y = y, label = label),
          position = position_dodge(width = 0.3),
          size = 4,
          color = "black")    

#adding standard_theme
#adding standard_theme
standard_theme = theme_minimal() +
  theme(
    text = element_text(family = "serif", size = 12),
    axis.title.x = element_text(family = "serif", size = 12),
    axis.title.y = element_text(
      family = "serif", size = 12,
      margin = margin(t = 0, r = 10, b = 0, l = 0)
    ),
    axis.text = element_text(family = "serif", size = 11),
    panel.grid.major.x = element_blank(),
    legend.position="none"
  )

  graph_best_time_rsa = graph_best_time_rsa +
    standard_theme

graph_mean_time_rsa = graph_mean_time_rsa +
    standard_theme

 graph_sprint_dec= graph_sprint_dec+
  standard_theme

plots6 =  (graph_best_time_rsa | graph_mean_time_rsa | graph_sprint_dec)+ 
     plot_annotation(tag_levels = "A") 

legend6 <- get_legend(
  graph_best_time_rsa +
    theme(
      legend.position = "top",legend.direction = "horizontal",legend.title = element_blank(),
      legend.background = element_rect(color = "black",fill = "white",linewidth = 0.25),
    legend.spacing.y = unit(0.05, "cm"),
      legend.key.height = unit(0.35, "cm")
    ) +
    guides(
      color = guide_legend(ncol = 1,override.aes = list(size = 2,linetype = 1))   
    )
)

figure6 <- ggdraw() +
  draw_plot(plots6) +
  draw_plot(legend6,
            x = 0.45,   # horizontal
            y = 0.85,  # vertical
            width = 0.3,
            height = 0.06)












###figure 7 

#
####best_hj
plot_variable_best_hj <- function(variable) {
    model=models_list[[variable]]

    df_individual = model.frame(model)
    df_emmean = as.data.frame(emmeans(model,~group:time))
    if( sum(names(df_emmean)[c(6,7)] == c("asymp.LCL", "asymp.UCL")) == 2) {
    names(df_emmean)[c(6,7)] = c("lower.CL","upper.CL")
    }
    names(df_individual) [1] = "valor_id"
levels(df_emmean$time)= c("W0","W6","W7")
levels(df_individual$time)= c("W0","W6","W7")
levels(df_emmean$group)=c("NOR","IEH")
levels(df_individual$group)=c("NOR","IEH")
df_individual$group <- factor(df_individual$group, levels = c("IEH", "NOR"))
df_emmean$group <- factor(df_emmean$group, levels = c("IEH", "NOR"))

  
  ggplot() +
    # Individual lines
    geom_line(data = df_individual,
              aes(x = time, y = valor_id, group = id, color = group), 
              alpha = 0.3, position = position_dodge(width = 0.2)) +
    
    # Individual points
    geom_point(data = df_individual,
               aes(x = time, y = valor_id, group = id,color = group,shape=group), 
                alpha = 0.3,
                size=2, position = position_dodge(width = 0.2)) +


        # Mean lines
    geom_line(data = df_emmean, 
              aes(x = time, y = emmean, group = group, color = group), 
              size = 1.0,
              position = position_dodge(width = 0.3)) +
    
    #Mean points
    geom_point(data = df_emmean, 
               aes(x = time, y = emmean, color = group,shape=group), 
               size = 4, fill = "white",
               position = position_dodge(width = 0.3)) +
    
    # Confidence intervals
 
geom_errorbar(data = df_emmean, 
                aes(x = time, ymin = lower.CL, ymax = upper.CL, color = group), 
                width = 0.2, size = 0.7,
                position = position_dodge(width = 0.3))  +
    labs(title = NULL,
         x = "Week",
         y = expression("Horizontal jump (cm)")) 
}

graph_best_hj=plot_variable_best_hj("best_hj")



#
####best_cmj
plot_variable_best_cmj <- function(variable) {
    model=models_list[[variable]]

    df_individual = model.frame(model)
    df_emmean = as.data.frame(emmeans(model,~group:time))
    if( sum(names(df_emmean)[c(6,7)] == c("asymp.LCL", "asymp.UCL")) == 2) {
    names(df_emmean)[c(6,7)] = c("lower.CL","upper.CL")
    }
    names(df_individual) [1] = "valor_id"
levels(df_emmean$time)= c("W0","W6","W7")
levels(df_individual$time)= c("W0","W6","W7")
levels(df_emmean$group)=c("NOR","IEH")
levels(df_individual$group)=c("NOR","IEH")
df_individual$group <- factor(df_individual$group, levels = c("IEH", "NOR"))
df_emmean$group <- factor(df_emmean$group, levels = c("IEH", "NOR"))

  
  ggplot() +
    # Individual lines
    geom_line(data = df_individual,
              aes(x = time, y = valor_id, group = id, color = group), 
              alpha = 0.3, position = position_dodge(width = 0.2)) +
    
    # Individual points
    geom_point(data = df_individual,
               aes(x = time, y = valor_id, group = id,color = group,shape=group), 
                alpha = 0.3,
                size=2, position = position_dodge(width = 0.2)) +


        # Mean lines
    geom_line(data = df_emmean, 
              aes(x = time, y = emmean, group = group, color = group), 
              size = 1.0,
              position = position_dodge(width = 0.3)) +
    
    #Mean points
    geom_point(data = df_emmean, 
               aes(x = time, y = emmean, color = group,shape=group), 
               size = 4, fill = "white",
               position = position_dodge(width = 0.3)) +
    
    # Confidence intervals
 
geom_errorbar(data = df_emmean, 
                aes(x = time, ymin = lower.CL, ymax = upper.CL, color = group), 
                width = 0.2, size = 0.7,
                position = position_dodge(width = 0.3))  +
    labs(title = NULL,
         x = "Semana",
         y = expression("Countermovement jump (cm)")) 
}

graph_best_cmj=plot_variable_best_cmj("best_cmj")








## adjusting y axis limits
    graph_best_hj = graph_best_hj +
        scale_y_continuous(limits = c(160,280), breaks = seq(175, 275, 25))

     graph_best_cmj = graph_best_cmj +
        scale_y_continuous(limits = c(30,56), breaks = seq(30, 55, 5))
  

##differences

#best_hj


df_sig_best_hj_pooled <- data.frame(
  time = c("W6", "W7"),   #x axis names
   y = c(280, 280),            #symbol above mean point
  label = c("#", "#")# symbol
)

graph_best_hj= graph_best_hj+

  geom_text(data = df_sig_best_hj_pooled, 
          aes(x = time, y = y, label = label),
          position = position_dodge(width = 0.3),
          size = 4,
          color = "black")    



###best_time_rsa




graph_best_cmj= graph_best_cmj+

  geom_text(aes(x = 2.5, y = 47.5, label = "a"),
          position = position_dodge(width = 0.3),
          size = 4,
          color = "black")    
#adding standard_theme
standard_theme = theme_minimal() +
  theme(
    text = element_text(family = "serif", size = 12),
    axis.title.x = element_text(family = "serif", size = 12),
    axis.title.y = element_text(
      family = "serif", size = 12,
      margin = margin(t = 0, r = 10, b = 0, l = 0)
    ),
    axis.text = element_text(family = "serif", size = 11),
    panel.grid.major.x = element_blank(),
    legend.position="none"
  )


  graph_best_hj = graph_best_hj +
    standard_theme



 graph_best_cmj= graph_best_cmj+
  standard_theme

plots7 =  (graph_best_hj | graph_best_cmj)+ 
     plot_annotation(tag_levels = "A") 

legend7 <- get_legend(
  graph_best_hj +
    theme(
      legend.position = "top",legend.direction = "horizontal",legend.title = element_blank(),
      legend.background = element_rect(color = "black",fill = "white",linewidth = 0.25),
    legend.spacing.y = unit(0.05, "cm"),
      legend.key.height = unit(0.35, "cm")
    ) +
    guides(
      color = guide_legend(ncol = 1,override.aes = list(size = 2,linetype = 1))   
    )
)

figure7 <- ggdraw() +
  draw_plot(plots7) +
  draw_plot(legend7,
            x = 0.02,   # horizontal
            y = 0.87,  # vertical
            width = 0.3,
            height = 0.06)



# Retorna o tamanho do dispositivo atual
dev.size(units = "in")  # em polegadas


ggsave(paste0(figures_directory,"/figure4.tiff"),plot=figure4, width = 8, height = 3.2,dpi=300)
ggsave(paste0(figures_directory,"/figure7.tiff"),plot=figure7, width = 8, height = 3.2,dpi=300)

ggsave(paste0(figures_directory,"/figure5.tiff"),plot=figure5, width = 11, height = 3.2,dpi=300)
ggsave(paste0(figures_directory,"/figure6.tiff"),plot=figure6, width = 11, height = 3.2,dpi=300)



