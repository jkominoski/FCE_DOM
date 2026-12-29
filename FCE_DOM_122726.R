#FCE LTER Dissolved Organic Matter 
# John Kominoski
# June 7, 2026
# Updated October 4, 2026
# Updated December 27. 2026


library(rstudioapi)
versionInfo()$citation

getwd()
library(tidyverse)
library(tidyr)
library(dplyr)
library(patchwork)
library(scales)
library(ggplot2)
library(gridExtra)
library(stats)
library(trend)
library(purrr)
library(lme4)
library(mgcv)
library(DescTools)
library(marginaleffects)
library(data.table)
library(zoo)
library(gratia)
library(ggpmisc)

remotes::install_github("jkominoski/repository")

dom <- read.csv("FCE_DOM_Compiled_060726.csv")
dom <-na.omit(dom)
dom <- read.csv("FCE_DOM_Compiled_100426.csv")
dom <-na.omit(dom)
View(dom)
dom$Site_ID=as.factor(dom$Site_ID)
dom$Ecosystem=as.factor(dom$Ecosystem)
dom$WaterLevel=as.numeric(dom$WaterLevel)
dom$Year=as.factor(dom$Year)
library(lubridate)
dom$Date <- ymd(dom$Date)# Use mdy() if Month-Day-Year, or dmy() if Day-Month-Year
dom$Date <- as.Date(dom$Date)

level<-read.csv("FCE.Level.2000.2022.csv")
level <-na.omit(level)
View(level)
level_mean<-tapply(level$level, level$Site, mean)
level_sd<-tapply(level$level, level$Site, sd)

# 1. Install and load required libraries
install.packages(c("ggplot2", "ggfortify"))
library(ggplot2)
library(ggfortify)

# 2. Perform PCA (only on the numeric columns, scaling is highly recommended)
pca_result <- prcomp(dom[, 10:29], scale. = TRUE)

# 3. Plot automatically using autoplot
autoplot(pca_result, data = dom, size = 3, shape = 'Ecosystem', colour = 'Ecosystem', frame = TRUE, frame.type = 'norm',
  loadings = TRUE, loadings.label.repel = TRUE,
  loadings.colour = 'blue', loadings.label.colour = 'blue', label.fontface = 'bold') +
  #scale_shape_manual(values = c(0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10)) +
  scale_shape_manual(values = c(21, 19, 15, 22, 17)) +
  #scale_color_manual(values = c("springgreen", "springgreen2", "springgreen4", "springgreen3", "seagreen1"))+
  scale_color_manual(values =c("lightgreen", "green2","brown","brown2","turquoise2"))+
  theme_minimal()+
  theme(text = element_text(face = "bold"))

#Figure  Boxplots showing the median, upper and lower quartiles of water level from 2012 to 2025.
  ggplot(dom, aes(x = factor(Ecosystem), y = WaterLevel), group = Year, colour = Year) +
  scale_color_manual(values =c("lightgreen", "green2","brown","brown2","turquoise2"))+
  geom_jitter(width = 0.2, size = 2, alpha = 0.8, aes(color = Year)) +
  scale_color_gradient(low = "lightblue", high = "darkblue")+
  xlab("") +
  ylab("Water Level (cm)") +
  theme_bw() +
  scale_x_discrete(labels = function(x) str_wrap(x, width = 5))+
  theme(
    plot.title = element_text(hjust = 0.5, size = 14),
    axis.title.y = element_text(vjust = 3),
    axis.title.x = element_text(vjust = -1),
    axis.text = element_text(size = 10)
  )

ggplot(dom, aes(x = factor(Year), y = WaterLevel), group = Ecosystem, colour = Ecosystem) +
  geom_boxplot(fill = "deepskyblue", color = "black", outlier.shape = NA, outlier.size = 2) +
  geom_jitter(width = 0.2, size = 2, alpha = 0.8, aes(color = Ecosystem)) +
  scale_color_manual(values =c("lightgreen", "green2","brown","brown2","turquoise2"))+
  xlab("") +
  ylab("Water Level (cm)") +
  theme_bw() +
  scale_x_discrete(labels = function(x) str_wrap(x, width = 5))+
  theme(
    plot.title = element_text(hjust = 0.5, size = 14),
    axis.title.y = element_text(vjust = 3),
    axis.title.x = element_text(vjust = -1),
    axis.text = element_text(size = 10)
  )

###Water Level by Ecosystem Time-Series Plot
df_dom.long <- dom %>% 
  select("Year", "Ecosystem", "WaterLevel") %>% 
  pivot_longer(c(-Ecosystem, -Year), names_to = "variable", values_to = "value")
head(df_dom.long)
View(df_dom.long)

a<- ggplot(df_dom.long, aes(factor(Year), value, group = variable, color=variable)) + 
  geom_point(alpha = 0.3) +
  #geom_line(linewidth=1)+
  theme_minimal() +
  stat_summary(aes(shape = Ecosystem),fun = max, geom = "point", size = 3) +
  scale_shape_manual(values = c(21, 19, 15, 22, 17)) +
  stat_summary(fun = max, geom = "line")+
  scale_color_manual(values =c("blue"))+
  facet_wrap(~ Ecosystem)+
  xlab("Year")+
  scale_x_discrete(limits = c("2012","2013","2014","2015","2016","2017","2018","2019","2020","2021","2022")) +
  ylab("Water Level (cm)")+
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1))

###DOC by Ecosystem Time-Series Plot
df_dom.long <- dom %>% 
  select("Year", "Ecosystem", "DOC") %>% 
  pivot_longer(c(-Ecosystem, -Year), names_to = "variable", values_to = "value")
head(df_dom.long)
View(df_dom.long)

a<- ggplot(df_dom.long, aes(factor(Year), value, group = variable, color=variable)) + 
  geom_point(alpha = 0.3) +
  #geom_line(linewidth=1)+
  theme_minimal() +
  stat_summary(aes(shape = Ecosystem),fun = max, geom = "point", size = 3) +
  scale_shape_manual(values = c(21, 19, 15, 22, 17)) +
  stat_summary(fun = max, geom = "line")+
  scale_color_manual(values =c("black"))+
  facet_wrap(~ Ecosystem)+
  xlab("Year")+
  scale_x_discrete(limits = c("2012","2013","2014","2015","2016","2017","2018","2019","2020","2021","2022")) +
  ylab(expression("DOC" ~ (mg ~ L^-1)))+
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1))

###DOC & HIX-BIX plot
a<- ggplot(dom, aes(x=Date, y=DOC))+
  geom_point()+
  theme_classic()+
  facet_wrap(~ Site_ID)+
  xlab("Date")+
  ylab(expression("DOC" ~ (mg ~ L^-1)))+
  ylim(0,30)+
  theme_bw() +
  theme(legend.position = "none")+
  scale_x_discrete(labels = function(x) str_wrap(x, width = 5))+
  theme(
    plot.title = element_text(hjust = 0.5, size = 14),
    axis.title.y = element_text(vjust = 3),
    axis.title.x = element_text(vjust = -1),
    axis.text = element_text(size = 10)
  )

b<- ggplot(dom, aes(x=Date, y=WaterLevel))+
  geom_point()+
  theme_classic()+
  facet_wrap(~ Site_ID)+
  xlab("Date")+
  ylab("Water Level (cm)")+
  ylim(-100,300)+
  theme_bw() +
  theme(legend.position = "none")+
  scale_x_discrete(labels = function(x) str_wrap(x, width = 5))+
  theme(
    plot.title = element_text(hjust = 0.5, size = 14),
    axis.title.y = element_text(vjust = 3),
    axis.title.x = element_text(vjust = -1),
    axis.text = element_text(size = 10)
  )

c<- ggplot(data=arrange(dom, DOC), aes(x=HIX, y=BIX))+
  geom_point(aes(shape = Ecosystem, color = DOC), size = 3, alpha = 1) +
  scale_shape_manual(values = c(21, 19, 15, 22, 17)) +
  scale_color_gradient(low = "lightblue", high = "darkblue")+
  theme_minimal() +
  theme(legend.position = "top")+
  #facet_wrap("Ecosystem")+
  theme_classic()+
  xlab("HIX")+
  ylab("BIX")+
  ylim(0.5,1.2)+
  xlim(0,25)+
  theme_bw() +
  theme(
    plot.title = element_text(hjust = 0.5, size = 14),
    axis.title.y = element_text(vjust = 3),
    axis.title.x = element_text(vjust = -1),
    axis.text = element_text(size = 10)
  )

####DOM Components vs Ecosystem
a<- ggplot(dom, aes(x = factor(Ecosystem), y = C1), group = Ecosystem, colour = Year) +
  geom_boxplot(fill = "tan", color = "black", outlier.shape = NA, outlier.size = 2) +
  geom_jitter(width = 0.2, size = 2, alpha = 0.8, aes(color = Year)) +
  #scale_color_gradient(low = "lightblue", high = "darkblue")+
  theme_minimal() +
  xlab("") +
  ylab("% C1") +
  ylim(0,50)+
  theme_bw() +
  theme(legend.position = "none")+
  scale_x_discrete(labels = function(x) str_wrap(x, width = 5))+
  theme(
    plot.title = element_text(hjust = 0.5, size = 14),
    axis.title.y = element_text(vjust = 3),
    axis.title.x = element_text(vjust = -1),
    axis.text = element_text(size = 10)
  )

b<- ggplot(dom, aes(x = factor(Ecosystem), y = C2), group = Ecosystem, colour = Year) +
  geom_boxplot(fill = "tan", color = "black", outlier.shape = NA, outlier.size = 2) +
  geom_jitter(width = 0.2, size = 2, alpha = 0.8, aes(color = Year)) +
  #scale_color_gradient(low = "lightblue", high = "darkblue")+
  theme_classic()+
  xlab("") +
  ylab("% C2") +
  ylim(0,30)+
  theme_bw() +
  theme(legend.position = c(0.13, 0.3))+
  scale_x_discrete(labels = function(x) str_wrap(x, width = 5))+
  theme(
    plot.title = element_text(hjust = 0.5, size = 14),
    axis.title.y = element_text(vjust = 3),
    axis.title.x = element_text(vjust = -1),
    axis.text = element_text(size = 10)
  )

c<- ggplot(dom, aes(x = factor(Ecosystem), y = C3), group = Ecosystem, colour = Year) +
  geom_boxplot(fill = "tan", color = "black", outlier.shape = NA, outlier.size = 2) +
  geom_jitter(width = 0.2, size = 2, alpha = 0.8, aes(color = Year)) +
  #scale_color_gradient(low = "lightblue", high = "darkblue")+
  theme_classic()+
  xlab("") +
  ylab("% C3") +
  ylim(0,20)+
  theme_bw() +
  theme(legend.position = "none")+
  scale_x_discrete(labels = function(x) str_wrap(x, width = 5))+
  theme(
    plot.title = element_text(hjust = 0.5, size = 14),
    axis.title.y = element_text(vjust = 3),
    axis.title.x = element_text(vjust = -1),
    axis.text = element_text(size = 10)
  )

d<- ggplot(dom, aes(x = factor(Ecosystem), y = C4), group = Ecosystem, colour = Year) +
  geom_boxplot(fill = "tan", color = "black", outlier.shape = NA, outlier.size = 2) +
  geom_jitter(width = 0.2, size = 2, alpha = 0.8, aes(color = Year)) +
  #scale_color_gradient(low = "lightblue", high = "darkblue")+
  theme_classic()+
  xlab("") +
  ylab("% C4") +
  ylim(0,20)+
  theme_bw() +
  theme(legend.position = "none")+
  scale_x_discrete(labels = function(x) str_wrap(x, width = 5))+
  theme(
    plot.title = element_text(hjust = 0.5, size = 14),
    axis.title.y = element_text(vjust = 3),
    axis.title.x = element_text(vjust = -1),
    axis.text = element_text(size = 10)
  )

e<- ggplot(dom, aes(x = factor(Ecosystem), y = C5), group = Ecosystem, colour = Year) +
  geom_boxplot(fill = "tan", color = "black", outlier.shape = NA, outlier.size = 2) +
  geom_jitter(width = 0.2, size = 2, alpha = 0.8, aes(color = Year)) +
  #scale_color_gradient(low = "lightblue", high = "darkblue")+
  theme_classic()+
  xlab("") +
  ylab("% C5") +
  ylim(0,20)+
  theme_bw() +
  theme(legend.position = "none")+
  scale_x_discrete(labels = function(x) str_wrap(x, width = 5))+
  theme(
    plot.title = element_text(hjust = 0.5, size = 14),
    axis.title.y = element_text(vjust = 3),
    axis.title.x = element_text(vjust = -1),
    axis.text = element_text(size = 10)
  )

f<- ggplot(dom, aes(x = factor(Ecosystem), y = C6), group = Ecosystem, colour = Year) +
  geom_boxplot(fill = "tan", color = "black", outlier.shape = NA, outlier.size = 2) +
  geom_jitter(width = 0.2, size = 2, alpha = 0.8, aes(color = Year)) +
  #scale_color_gradient(low = "lightblue", high = "darkblue")+
  theme_classic()+
  xlab("") +
  ylab("% C6") +
  ylim(0,20)+
  theme_bw() +
  theme(legend.position = "none")+
  scale_x_discrete(labels = function(x) str_wrap(x, width = 5))+
  theme(
    plot.title = element_text(hjust = 0.5, size = 14),
    axis.title.y = element_text(vjust = 3),
    axis.title.x = element_text(vjust = -1),
    axis.text = element_text(size = 10)
  )

grid.arrange(a,b,c,d,e,f,nrow=2,ncol=3)



####Percent DOM Components vs Year
df_dom.long <- dom %>% 
  select("Year", "Ecosystem", "C1","C2", "C3", "C4", "C5", "C6") %>% 
  pivot_longer(c(-Ecosystem, -Year), names_to = "variable", values_to = "value")
head(df_dom.long)
View(df_dom.long)

a<- ggplot(df_dom.long, aes(factor(Year), value, group = variable, color=variable)) + 
  geom_point(alpha = 0.3) +
  #geom_line(linewidth=1)+
  theme_minimal() +
  stat_summary(aes(shape = Ecosystem),fun = max, geom = "point", size = 3) +
  scale_shape_manual(values = c(21, 19, 15, 22, 17)) +
  stat_summary(fun = max, geom = "line")+
  scale_color_manual(values =c("springgreen4", "springgreen3","springgreen1","green1","turquoise","turquoise2"))+
  facet_wrap(~ Ecosystem)+
  xlab("Year")+
  ylab("% C1-C6")+
  scale_x_discrete(limits = c("2012","2013","2014","2015","2016","2017","2018","2019","2020","2021","2022")) +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1))

a<- ggplot(dom, aes(x = factor(Year), y = C1), group = Ecosystem, colour = Ecosystem) +  
  geom_boxplot(outlier.shape = NA)+
  geom_jitter(width = 0.2, size = 2, alpha = 0.8, aes(color = Ecosystem)) +
  scale_color_manual(values =c("springgreen", "springgreen3","springgreen4","seagreen3","turquoise"))+
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1))+
  xlab("")+
  ylab("% C1")+
  ylim(0,50)+
  theme(legend.position = "none")


b<- ggplot(dom, aes(x = factor(Year), y = C2), group = Ecosystem, colour = Ecosystem) +
  geom_boxplot(outlier.shape = NA) +
  geom_jitter(width = 0.2, size = 2, alpha = 0.8, aes(color = Ecosystem)) +
  scale_color_manual(values =c("springgreen", "springgreen3","springgreen4","seagreen3","turquoise"))+
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1))+
  xlab("") +
  ylab("% C2") +
  ylim(10,30)+
  theme(legend.position = c(0.25, 0.3))+
  theme(legend.background = element_rect(fill = "transparent", color = NA))

c<- ggplot(dom, aes(x = factor(Year), y = C3), group = Ecosystem, colour = Ecosystem) +
  geom_boxplot(outlier.shape = NA) +
  geom_jitter(width = 0.2, size = 2, alpha = 0.8, aes(color = Ecosystem)) +
  scale_color_manual(values =c("springgreen", "springgreen3","springgreen4","seagreen3","turquoise"))+
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1))+xlab("") +
  ylab("% C3") +
  ylim(0,20)+
  theme(legend.position = "none")

d<- ggplot(dom, aes(x = factor(Year), y = C4), group = Ecosystem, colour = Ecosystem) +
  geom_boxplot(outlier.shape = NA) +
  geom_jitter(width = 0.2, size = 2, alpha = 0.8, aes(color = Ecosystem)) +
  scale_color_manual(values =c("springgreen", "springgreen3","springgreen4","seagreen3","turquoise"))+
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1))+
  xlab("Year") +
  ylab("% C4") +
  ylim(0,20)+
  theme(legend.position = "none")

e<- ggplot(dom, aes(x = factor(Year), y = C5), group = Ecosystem, colour = Ecosystem) +
  geom_boxplot(outlier.shape = NA) +
  geom_jitter(width = 0.2, size = 2, alpha = 0.8, aes(color = Ecosystem)) +
  scale_color_manual(values =c("springgreen", "springgreen3","springgreen4","seagreen3","turquoise"))+
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1))+
  xlab("Year") +
  ylab("% C5") +
  ylim(0,20)+
  theme(legend.position = "none")

f<- ggplot(dom, aes(x = factor(Year), y = C6), group = Ecosystem, colour = Ecosystem) +
  geom_boxplot(outlier.shape = NA) +
  geom_jitter(width = 0.2, size = 2, alpha = 0.8, aes(color = Ecosystem)) +
  scale_color_manual(values =c("springgreen", "springgreen3","springgreen4","seagreen3","turquoise"))+
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1))+
  xlab("Year") +
  ylab("% C6") +
  ylim(0,20)+
  theme(legend.position = "none")

grid.arrange(a,b,c,d,e,f,nrow=2,ncol=3)

####Absolute Fluorescence Maximum of DOM Components vs Year
df_dom.long <- dom %>% 
  select("Year", "Ecosystem", "FMax_C1","FMax_C2", "FMax_C3", "FMax_C4", "FMax_C5", "FMax_C6") %>% 
  pivot_longer(c(-Ecosystem, -Year), names_to = "variable", values_to = "value")
head(df_dom.long)
View(df_dom.long)

a<- ggplot(df_dom.long, aes(factor(Year), value, group = variable, color=variable)) + 
  geom_point(alpha = 0.3) +
  #geom_line(linewidth=1)+
  theme_minimal() +
  stat_summary(aes(shape = Ecosystem),fun = max, geom = "point", size = 3) +
  scale_shape_manual(values = c(21, 19, 15, 22, 17)) +
  stat_summary(fun = max, geom = "line")+
  scale_color_manual(values =c("springgreen4", "springgreen3","springgreen1","green1","turquoise","turquoise2"))+
  facet_wrap(~ Ecosystem)+
  xlab("Year")+
  ylab("FMax C1-C6")+
  scale_x_discrete(limits = c("2012","2013","2014","2015","2016","2017","2018","2019","2020","2021","2022")) +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1))

a<- ggplot(dom, aes(x = factor(Year), y = C1), group = Ecosystem, colour = Ecosystem) +  
  geom_boxplot(outlier.shape = NA)+
  geom_jitter(width = 0.2, size = 2, alpha = 0.8, aes(color = Ecosystem)) +
  scale_color_manual(values =c("springgreen", "springgreen3","springgreen4","seagreen3","turquoise"))+
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1))+
  xlab("")+
  ylab("FMax C1")+
  ylim(0,50)+
  theme(legend.position = "none")


b<- ggplot(dom, aes(x = factor(Year), y = C2), group = Ecosystem, colour = Ecosystem) +
  geom_boxplot(outlier.shape = NA) +
  geom_jitter(width = 0.2, size = 2, alpha = 0.8, aes(color = Ecosystem)) +
  scale_color_manual(values =c("springgreen", "springgreen3","springgreen4","seagreen3","turquoise"))+
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1))+
  xlab("") +
  ylab("FMax C2") +
  ylim(10,30)+
  theme(legend.position = c(0.25, 0.3))+
  theme(legend.background = element_rect(fill = "transparent", color = NA))

c<- ggplot(dom, aes(x = factor(Year), y = C3), group = Ecosystem, colour = Ecosystem) +
  geom_boxplot(outlier.shape = NA) +
  geom_jitter(width = 0.2, size = 2, alpha = 0.8, aes(color = Ecosystem)) +
  scale_color_manual(values =c("springgreen", "springgreen3","springgreen4","seagreen3","turquoise"))+
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1))+xlab("") +
  ylab("FMax C3") +
  ylim(0,20)+
  theme(legend.position = "none")

d<- ggplot(dom, aes(x = factor(Year), y = C4), group = Ecosystem, colour = Ecosystem) +
  geom_boxplot(outlier.shape = NA) +
  geom_jitter(width = 0.2, size = 2, alpha = 0.8, aes(color = Ecosystem)) +
  scale_color_manual(values =c("springgreen", "springgreen3","springgreen4","seagreen3","turquoise"))+
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1))+
  xlab("Year") +
  ylab("FMax C4") +
  ylim(0,20)+
  theme(legend.position = "none")

e<- ggplot(dom, aes(x = factor(Year), y = C5), group = Ecosystem, colour = Ecosystem) +
  geom_boxplot(outlier.shape = NA) +
  geom_jitter(width = 0.2, size = 2, alpha = 0.8, aes(color = Ecosystem)) +
  scale_color_manual(values =c("springgreen", "springgreen3","springgreen4","seagreen3","turquoise"))+
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1))+
  xlab("Year") +
  ylab("FMax C5") +
  ylim(0,20)+
  theme(legend.position = "none")

f<- ggplot(dom, aes(x = factor(Year), y = C6), group = Ecosystem, colour = Ecosystem) +
  geom_boxplot(outlier.shape = NA) +
  geom_jitter(width = 0.2, size = 2, alpha = 0.8, aes(color = Ecosystem)) +
  scale_color_manual(values =c("springgreen", "springgreen3","springgreen4","seagreen3","turquoise"))+
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1))+
  xlab("Year") +
  ylab("FMax C6") +
  ylim(0,20)+
  theme(legend.position = "none")

grid.arrange(a,b,c,d,e,f,nrow=2,ncol=3)

####Absolute Fluorescence Maximum of DOM Components vs Water Level
df_dom.long <- dom %>% 
  select("Year", "Ecosystem", "WaterLevel", "FMax_C1","FMax_C2", "FMax_C3", "FMax_C4", "FMax_C5", "FMax_C6") %>% 
  pivot_longer(c(-Ecosystem, -Year, -WaterLevel), names_to = "variable", values_to = "value")
head(df_dom.long)
View(df_dom.long)

a<- ggplot(df_dom.long, aes(WaterLevel, value, group = variable, color=variable)) + 
  geom_point(alpha = 0.3) +
  geom_smooth(method = "lm", se = TRUE, linewidth = 0.8) +  # <-- adds linear trend lines
  theme_minimal() +
  stat_summary(aes(shape = Ecosystem),fun = max, geom = "point", size = 3) +
  scale_shape_manual(values = c(21, 19, 15, 22, 17)) +
  stat_summary(fun = max, geom = "line")+
  scale_color_manual(values =c("springgreen4", "springgreen3","springgreen1","green1","turquoise","turquoise2"))+
  facet_wrap(~ Ecosystem)+
  xlab("Water Level")+
  ylab("FMax C1-C6")+
  #scale_x_discrete(limits = c("2012","2013","2014","2015","2016","2017","2018","2019","2020","2021","2022")) +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1))

library(dplyr)
library(tidyr)
library(ggplot2)
library(gridExtra)
library(patchwork)

#### Absolute Fluorescence Maximum of DOM Components vs Water Level
df_dom.long <- dom %>%
  select("Year", "Ecosystem", "WaterLevel",
         "FMax_C1", "FMax_C2", "FMax_C3", "FMax_C4", "FMax_C5", "FMax_C6") %>%
  pivot_longer(c(-Ecosystem, -Year, -WaterLevel),
               names_to = "variable", values_to = "value") %>%
  mutate(WaterLevel = as.numeric(as.character(WaterLevel))) %>%
  filter(!is.na(WaterLevel), !is.na(value))

# Pre-compute max values per Ecosystem, variable, and WaterLevel (for max points & lines)
df_max <- df_dom.long %>%
  group_by(Ecosystem, variable, WaterLevel) %>%
  summarise(value = max(value, na.rm = TRUE), .groups = "drop")

# 1. Build plot (linear trends + 95% CI bands fit to all points)
a <- ggplot(df_dom.long, aes(x = WaterLevel, y = value, group = variable, color = variable)) +
  geom_point(alpha = 0.3) +
  geom_smooth(method = "lm", se = TRUE, linewidth = 0.8) +
  geom_point(data = df_max, aes(shape = Ecosystem), size = 3) +
  geom_line(data = df_max) +
  scale_shape_manual(values = c(21, 19, 15, 22, 17)) +
  scale_color_manual(values = c("springgreen4", "springgreen3", "springgreen1",
                                "green1", "turquoise", "turquoise2")) +
  facet_wrap(~ Ecosystem) +
  xlab("Water Level") +
  ylab("FMax C1-C6") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1))

print(a)

# 2. Extract linear trend statistics per Ecosystem & variable (matching geom_smooth)
trend_table <- df_dom.long %>%
  group_by(Ecosystem, variable) %>%
  summarise(
    n     = n(),
    model = list(lm(value ~ WaterLevel, data = pick(everything()))),
    .groups = "drop"
  ) %>%
  rowwise() %>%
  mutate(
    intercept = coef(model)[["(Intercept)"]],
    slope     = coef(model)[["WaterLevel"]],
    r2        = summary(model)$r.squared,
    p_value   = summary(model)$coefficients["WaterLevel", "Pr(>|t|)"]
  ) %>%
  ungroup() %>%
  select(Ecosystem, variable, n, intercept, slope, r2, p_value) %>%
  mutate(
    intercept = round(intercept, 3),
    slope     = round(slope, 4),
    r2        = round(r2, 3),
    p_value   = signif(p_value, 3)
  )

# Export table to CSV
write.csv(trend_table, "fmax_waterlevel_trend_summary.csv", row.names = FALSE)
print(trend_table)

# 3. Combine plot with summary table below
tbl_grob <- tableGrob(
  trend_table,
  rows = NULL,
  theme = ttheme_minimal(
    base_size = 8,
    core = list(bg_params = list(fill = c("#F8FAFC", "#FFFFFF"), col = "#E2E8F0")),
    colhead = list(bg_params = list(fill = "#E2E8F0", col = "#CBD5E1"))
  )
)

combined_plot <- a / wrap_elements(tbl_grob) + plot_layout(heights = c(2.5, 1))
ggsave("fmax_waterlevel_trends_with_table.png", combined_plot, width = 12, height = 10, dpi = 300)



####Percent of DOM Components vs Water Level
df_dom.long <- dom %>% 
  select("Year", "Ecosystem", "WaterLevel", "C1","C2", "C3", "C4", "C5", "C6") %>% 
  pivot_longer(c(-Ecosystem, -Year, -WaterLevel), names_to = "variable", values_to = "value")
head(df_dom.long)
View(df_dom.long)

a<- ggplot(df_dom.long, aes(WaterLevel, value, group = variable, color=variable)) + 
  geom_point(alpha = 0.3) +
  geom_smooth(method = "lm", se = TRUE, linewidth = 0.8) +  # <-- adds linear trend lines
  theme_minimal() +
  stat_summary(aes(shape = Ecosystem),fun = max, geom = "point", size = 3) +
  scale_shape_manual(values = c(21, 19, 15, 22, 17)) +
  stat_summary(fun = max, geom = "line")+
  scale_color_manual(values =c("springgreen4", "springgreen3","springgreen1","green1","turquoise","turquoise2"))+
  facet_wrap(~ Ecosystem)+
  xlab("Water Level")+
  ylab("% C1-C6")+
  #scale_x_discrete(limits = c("2012","2013","2014","2015","2016","2017","2018","2019","2020","2021","2022")) +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1))

  # install.packages(c("broom", "gridExtra", "patchwork")) # run once if needed
  library(dplyr)
  library(ggplot2)
  library(broom)
  library(gridExtra)
  library(patchwork)
  
  # 1. Extract trend statistics per Ecosystem & variable
  trend_table <- df_max %>%
    group_by(Ecosystem, variable) %>%
    summarise(
      n = n(),
      model = list(lm(value ~ WaterLevel, data = cur_data())),
      .groups = "drop"
    ) %>%
    rowwise() %>%
    mutate(
      intercept = coef(model)[["(Intercept)"]],
      slope     = coef(model)[["WaterLevel"]],
      r2        = summary(model)$r.squared,
      p_value   = summary(model)$coefficients["WaterLevel", "Pr(>|t|)"]
    ) %>%
    ungroup() %>%
    select(Ecosystem, variable, n, intercept, slope, r2, p_value) %>%
    mutate(
      intercept = round(intercept, 3),
      slope     = round(slope, 4),
      r2        = round(r2, 3),
      p_value   = signif(p_value, 3)
    )
  
  # Export to CSV
  write.csv(trend_table, "dom_waterlevel_trend_summary.csv", row.names = FALSE)
  print(trend_table)
  
  # 2. Optional: Place the table neatly underneath your ggplot
  tbl_grob <- tableGrob(
    trend_table,
    rows = NULL,
    theme = ttheme_minimal(
      base_size = 8,
      core = list(bg_params = list(fill = c("#F8FAFC", "#FFFFFF"), col = "#E2E8F0")),
      colhead = list(bg_params = list(fill = "#E2E8F0", col = "#CBD5E1"))
    )
  )
  
  # Combine plot `a` on top and table below (adjust heights as needed)
  combined_plot <- a / wrap_elements(tbl_grob) + plot_layout(heights = c(2.5, 1))
  ggsave("dom_waterlevel_trends_with_table.png", combined_plot, width = 12, height = 10, dpi = 300)  
  
  
  

####DOM Components vs Water Level
a<-plot(dom$WaterLevel,dom$C1)
b<-plot(dom$WaterLevel,dom$C2)
c<-plot(dom$WaterLevel,dom$C3)
d<-plot(dom$WaterLevel,dom$C4)
e<-plot(dom$WaterLevel,dom$C5)
f<-plot(dom$WaterLevel,dom$C6)

a<-plot(dom$WaterLevel,dom$DOC)
b<-plot(dom$WaterLevel,dom$SUVA254)
c<-plot(dom$WaterLevel,dom$SR)
d<-plot(dom$WaterLevel,dom$E2_E3)
e<-plot(dom$WaterLevel,dom$slp350_400)
f<-plot(dom$WaterLevel,dom$slp274_295)
g<-plot(dom$WaterLevel,dom$HIX)
h<-plot(dom$WaterLevel,dom$BIX)
i<-plot(dom$WaterLevel,dom$FI)



####DOM Components vs Water Level
df_dom.long <- dom %>% 
  select("Year", "Ecosystem", "WaterLevel", "FMax_C1","FMax_C2", "FMax_C3", "FMax_C4", "FMax_C5", "FMax_C6", "C1","C2", "C3", "C4", "C5", "C6", "DOC", "SUVA254", "SR", "E2_E3", "slp350_400", "slp274_295", "HIX", "BIX", "FI") %>% 
  pivot_longer(c(-Ecosystem, -Year, -WaterLevel), names_to = "variable", values_to = "value")
head(df_dom.long)
View(df_dom.long)

a<- ggplot(df_dom.long, aes(WaterLevel, value, group = Ecosystem, color=Ecosystem)) + 
  geom_point(alpha = 0.3) +
  geom_smooth(method = "lm", se = TRUE, linewidth = 0.8) +  # <-- adds linear trend lines
  theme_minimal() +
  stat_summary(aes(shape = Ecosystem),fun = max, geom = "point", size = 3) +
  scale_shape_manual(values = c(21, 19, 15, 22, 17)) +
  stat_summary(fun = max, geom = "line")+
  scale_color_manual(values = c("lightgreen", "green2","brown","brown2","turquoise2"))+
  facet_wrap(~ variable, scales = "free_y")+
  xlab("Water Level (cm)")+
  ylab("")+
  #scale_x_discrete(limits = c("2012","2013","2014","2015","2016","2017","2018","2019","2020","2021","2022")) +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1))

# install.packages(c("broom", "gridExtra", "patchwork")) # run once if needed
library(dplyr)
library(ggplot2)
library(broom)
library(gridExtra)
library(patchwork)

# 1. Extract trend statistics per Ecosystem & variable
trend_table <- df_max %>%
  group_by(Ecosystem, variable) %>%
  summarise(
    n = n(),
    model = list(lm(value ~ WaterLevel, data = cur_data())),
    .groups = "drop"
  ) %>%
  rowwise() %>%
  mutate(
    intercept = coef(model)[["(Intercept)"]],
    slope     = coef(model)[["WaterLevel"]],
    r2        = summary(model)$r.squared,
    p_value   = summary(model)$coefficients["WaterLevel", "Pr(>|t|)"]
  ) %>%
  ungroup() %>%
  select(Ecosystem, variable, n, intercept, slope, r2, p_value) %>%
  mutate(
    intercept = round(intercept, 3),
    slope     = round(slope, 4),
    r2        = round(r2, 3),
    p_value   = signif(p_value, 3)
  )

# Export to CSV
write.csv(trend_table, "all_dom_waterlevel_trend_summary.csv", row.names = FALSE)
print(trend_table)


library(dplyr)
library(tidyr)
library(ggplot2)

#### 1. Select & Pivot All DOM Variables vs Water Level
dom_vars <- c(
  "FMax_C1", "FMax_C2", "FMax_C3", "FMax_C4", "FMax_C5", "FMax_C6",
  "C1", "C2", "C3", "C4", "C5", "C6",
  "DOC", "SUVA254", "SR", "E2_E3", "slp350_400", "slp274_295",
  "HIX", "BIX", "FI"
)

df_dom.long <- dom %>%
  select(Year, Ecosystem, WaterLevel, all_of(dom_vars)) %>%
  pivot_longer(
    cols = all_of(dom_vars),
    names_to = "variable",
    values_to = "value"
  ) %>%
  mutate(
    WaterLevel = as.numeric(as.character(WaterLevel)),
    value      = as.numeric(value),
    variable   = factor(variable, levels = dom_vars)
  ) %>%
  filter(!is.na(WaterLevel), !is.na(value), !is.na(Ecosystem))

# Pre-compute max values per Ecosystem, variable, and WaterLevel
df_max <- df_dom.long %>%
  group_by(Ecosystem, variable, WaterLevel) %>%
  summarise(value = max(value, na.rm = TRUE), .groups = "drop")

#### 2. Faceted Scatter + Linear Trend Plot (free y-axis per variable)
a <- ggplot(df_dom.long, aes(x = WaterLevel, y = value, group = Ecosystem, color = Ecosystem)) +
  geom_point(alpha = 0.3) +
  geom_smooth(method = "loess", se = TRUE, linewidth = 0.8) +
  geom_point(data = df_max, aes(shape = Ecosystem), size = 2.5) +
  geom_line(data = df_max, linewidth = 0.5, alpha = 0.7) +
  scale_shape_manual(values = c(21, 19, 15, 22, 17)) +
  scale_color_manual(values = c("lightgreen", "green2", "brown", "brown2", "turquoise2")) +
  facet_wrap(~ variable, scales = "free_y", ncol = 5) +
  xlab("Water Level (cm)") +
  ylab("") +
  labs(title = "DOM Optical & Bulk Variables vs. Water Level by Ecosystem") +
  theme_minimal(base_size = 10) +
  theme(
    plot.title      = element_text(face = "bold"),
    legend.position = "top",
    strip.text      = element_text(face = "bold"),
    axis.text.x     = element_text(angle = 90, vjust = 0.5, hjust = 1)
  )

print(a)
ggsave("dom_all_vars_vs_waterlevel.png", plot = a, width = 16, height = 14, dpi = 300)

#### 3. Export Full Linear Trend Table (matching geom_smooth)
trend_table <- df_dom.long %>%
  group_by(variable, Ecosystem) %>%
  group_modify(~ {
    n_obs <- nrow(.x)
    n_x   <- n_distinct(.x$WaterLevel)
    if (n_obs >= 3 && n_x >= 2) {
      fit <- lm(value ~ WaterLevel, data = .x)
      sm  <- summary(fit)
      tibble(
        n         = n_obs,
        intercept = coef(fit)[["(Intercept)"]],
        slope     = coef(fit)[["WaterLevel"]],
        r2        = sm$r.squared,
        p_value   = sm$coefficients["WaterLevel", "Pr(>|t|)"]
      )
    } else {
      tibble(n = n_obs, intercept = NA_real_, slope = NA_real_, r2 = NA_real_, p_value = NA_real_)
    }
  }) %>%
  ungroup() %>%
  mutate(
    direction = case_when(
      is.na(slope) ~ NA_character_,
      slope > 0    ~ "Increasing",
      slope < 0    ~ "Decreasing",
      TRUE         ~ "Flat"
    ),
    sig = case_when(
      is.na(p_value)  ~ "",
      p_value < 0.001 ~ "***",
      p_value < 0.01  ~ "**",
      p_value < 0.05  ~ "*",
      TRUE            ~ ""
    ),
    signed_r2 = ifelse(slope >= 0, r2, -r2),
    intercept = round(intercept, 4),
    slope     = round(slope, 5),
    r2        = round(r2, 3),
    p_value   = signif(p_value, 3)
  )

write.csv(trend_table, "dom_all_vars_waterlevel_trends.csv", row.names = FALSE)
print(trend_table)

#### 4. Compact Comparison Heatmap: Signed R² & Significance (* p<0.05, ** p<0.01, *** p<0.001)
p_heat <- ggplot(trend_table, aes(x = Ecosystem, y = factor(variable, levels = rev(dom_vars)), fill = signed_r2)) +
  geom_tile(color = "white", linewidth = 0.6) +
  geom_text(
    aes(label = ifelse(is.na(r2), "NA", sprintf("%.2f%s", r2, sig))),
    size = 3, color = "#0F172A"
  ) +
  scale_fill_gradient2(
    low = "#2563EB", mid = "#F8FAFC", high = "#DC2626",
    midpoint = 0, limits = c(-1, 1), na.value = "#E2E8F0",
    name = "Signed R²\n(+ inc, − dec)"
  ) +
  labs(
    title    = "DOM Variable vs. Water Level Trend Summary by Ecosystem",
    subtitle = "Cell labels show R² (* p < 0.05, ** p < 0.01, *** p < 0.001)",
    x        = "Ecosystem",
    y        = NULL
  ) +
  theme_minimal(base_size = 11) +
  theme(
    plot.title  = element_text(face = "bold"),
    axis.text.x = element_text(angle = 30, hjust = 1),
    panel.grid  = element_blank()
  )

print(p_heat)
ggsave("dom_all_vars_waterlevel_heatmap.png", plot = p_heat, width = 9, height = 10, dpi = 300)


# Custom y-axis labels (all requested formatting updates)
label_map <- c(
  "FMax_C1"    = "FMax_C1",
  "FMax_C2"    = "FMax_C2",
  "FMax_C3"    = "FMax_C3",
  "FMax_C4"    = "FMax_C4",
  "FMax_C5"    = "FMax_C5",
  "FMax_C6"    = "FMax_C6",
  "C1"         = "%C1",
  "C2"         = "%C2",
  "C3"         = "%C3",
  "C4"         = "%C4",
  "C5"         = "%C5",
  "C6"         = "%C6",
  "DOC"        = "DOC",
  "SUVA254"    = expression(SUVA[254]),
  "SR"         = expression(italic(S)[R]),
  "E2_E3"      = "E2:E3",
  "slp350_400" = "slp350_400",
  "slp274_295" = "slp275_295",
  "HIX"        = "HIX",
  "BIX"        = "BIX",
  "FI"         = "FI"
)

# Updated heatmap
p_heat <- ggplot(
  trend_table,
  aes(x = Ecosystem, y = factor(variable, levels = rev(dom_vars)), fill = signed_r2)
) +
  geom_tile(color = "white", linewidth = 0.6) +
  geom_text(
    aes(label = ifelse(is.na(r2), "NA", sprintf("%.2f%s", r2, sig))),
    size = 3, color = "#0F172A"
  ) +
  scale_y_discrete(labels = label_map) +
  scale_fill_gradient2(
    low = "#2563EB", mid = "#F8FAFC", high = "#DC2626",
    midpoint = 0, limits = c(-1, 1), na.value = "#E2E8F0",
    name = "Signed R²\n(+ inc, − dec)"
  ) +
  labs(
    title    = "DOM Variable vs. Water Level Trend Summary by Ecosystem",
    subtitle = "Cell labels show R² (* p < 0.05, ** p < 0.01, *** p < 0.001)",
    x        = "Ecosystem",
    y        = NULL
  ) +
  theme_minimal(base_size = 11) +
  theme(
    plot.title  = element_text(face = "bold"),
    axis.text.x = element_text(angle = 30, hjust = 1),
    panel.grid  = element_blank()
  )

print(p_heat)
ggsave("dom_all_vars_waterlevel_heatmap.png", plot = p_heat, width = 9, height = 10, dpi = 300)


####DATA ANALYSIS
##DOC
qqnorm(dom$DOC)
gam_formula <- DOC ~ s(as.numeric(WaterLevel)) +s(as.numeric(Year)) + Ecosystem + Date
gam_model <- gam(
  gam_formula,
  data = dom,
  family = gaussian(),
  method = "REML"
)
summary(gam_model)
gam.check(gam_model, pch = 19, cex = 0.3)
DurbinWatsonTest(gam_model)
p1<-plot(gam_model, scheme = 2, pages = 1, shade = TRUE)

##Lag 1 Model
dom$DOC_lag1 <- c(NA, head(dom$DOC, -1))
lag_gam_formula <- DOC ~ s(as.numeric(WaterLevel)) +s(as.numeric(Year)) + Ecosystem + DOC_lag1
lag_gam_model <- gam(
  lag_gam_formula,
  data = dom,
  family = gaussian(),
  method = "REML"
)
summary(lag_gam_model)
gam.check(lag_gam_model, pch = 19, cex = 0.3)
DurbinWatsonTest(lag_gam_model)
p1<-plot(lag_gam_model, scheme = 2, pages = 1, shade = TRUE)

##GAMM - Generalized Additive Mixed Model
gamm_model <- gamm(DOC ~ s(as.numeric(WaterLevel), by = Ecosystem) + Year,
                   data = dom, method = "REML", random = list(Ecosystem = ~1), 
                   correlation = corAR1(form = ~ Date()))

summary(gamm_model$lme)
acf(residuals(gamm_model$lme, type = "normalized"))
pacf(residuals(gamm_model$lme, type = "normalized"))
summary(gamm_model$gam)
gam.check(gamm_model$gam, rep = 100)

# Generate conditional predictions and draw in one step
new_data <- with(dom, expand.grid(
  WaterLevel = seq(min(WaterLevel), max(WaterLevel), length.out = 100),
  Ecosystem = levels(Ecosystem),
  Year = levels(Year)
))

# Calculate predictions (on the scale of the response)
# Include the standard error (se.fit = TRUE)
preds <- predict(gamm_model$gam, newdata = new_data, type = "response", se.fit = TRUE)
new_data$fit <- preds$fit
new_data$se.fit <- preds$se.fit

# Plot the overlaid smooths with ggplot2
a<-ggplot(new_data, aes(x = WaterLevel, y = fit, color = Ecosystem, fill = Ecosystem)) +
  # Add confidence intervals
  geom_ribbon(aes(ymin = fit - 2*se.fit, ymax = fit + 2*se.fit), 
              alpha = 0.2, color = NA) +
  scale_color_manual(values =c("lightgreen", "green2","brown","brown2","turquoise2"))+
  # Add the smooth lines
  geom_line(aes(linetype = Ecosystem), linewidth = 1.5) +
  scale_linetype_manual(values = c("solid", "solid", "solid", "solid", "solid"))+
  labs(
    x = "Water Level (cm)",
    y = "DOC",
    color = "Group",
    fill = "Group"
  ) +
  theme_minimal()+
  theme(legend.position = "none")


##HIX
qqnorm(dom$HIX)
#p1<- ggplot(data = dom, aes(x = WaterLevel, y = HIX))+
#p1
gam_formula <- HIX ~ s(as.numeric(WaterLevel), by = Ecosystem) + Year 
gam_model <- gam(
  gam_formula,
  data = dom,
  family = gaussian(),
  method = "REML"
)
summary(gam_model)
gam.check(gam_model, pch = 19, cex = 0.3)
DurbinWatsonTest(gam_model)
#q1<- p1 + stat_smooth(method = "gam", formula = y ~ s(x, k = 12), linewidth = 1.5, color="indianred1") + theme(axis.text.x = element_blank()) 
p1<-plot(gam_model, scheme = 2, pages = 1, shade = TRUE)
library(gratia)
draw(gam_model)

##Lag 1 Model
dom$HIX_lag1 <- c(NA, head(dom$HIX, -1))
lag_gam_formula <- HIX ~ s(as.numeric(WaterLevel), by=Ecosystem) + Year + HIX_lag1
lag_gam_model <- gam(
  lag_gam_formula,
  data = dom,
  family = gaussian(),
  method = "REML"
)
summary(lag_gam_model)
gam.check(lag_gam_model, pch = 19, cex = 0.3)
DurbinWatsonTest(lag_gam_model)
p1<-plot(lag_gam_model, scheme = 2, pages = 1, shade = TRUE)

##GAMM - Generalized Additive Mixed Model
gamm_model <- gamm(HIX ~ s(as.numeric(WaterLevel), by = Ecosystem) + Year,
  data = dom, method = "REML", random = list(Ecosystem = ~1), 
  correlation = corAR1(form = ~ Date()))

summary(gamm_model$lme)
acf(residuals(gamm_model$lme, type = "normalized"))
pacf(residuals(gamm_model$lme, type = "normalized"))
summary(gamm_model$gam)
gam.check(gamm_model$gam, rep = 100)

# Generate conditional predictions and draw in one step
new_data <- with(dom, expand.grid(
  WaterLevel = seq(min(WaterLevel), max(WaterLevel), length.out = 100),
  Ecosystem = levels(Ecosystem),
  Year = levels(Year)
))

# Calculate predictions (on the scale of the response)
# Include the standard error (se.fit = TRUE)
preds <- predict(gamm_model$gam, newdata = new_data, type = "response", se.fit = TRUE)
new_data$fit <- preds$fit
new_data$se.fit <- preds$se.fit

# Plot the overlaid smooths with ggplot2
b<-ggplot(new_data, aes(x = WaterLevel, y = fit, color = Ecosystem, fill = Ecosystem)) +
  # Add confidence intervals
  geom_ribbon(aes(ymin = fit - 2*se.fit, ymax = fit + 2*se.fit), 
              alpha = 0.2, color = NA) +
  scale_color_manual(values =c("lightgreen", "green2","brown","brown2","turquoise2"))+
  # Add the smooth lines
  geom_line(aes(linetype = Ecosystem), linewidth = 1.5) +
  scale_linetype_manual(values = c("solid", "solid", "solid", "solid", "solid"))+
  labs(
    x = "Water Level (cm)",
    y = "HIX",
    color = "Group",
    fill = "Group"
  ) +
  theme_minimal()+
  theme(legend.position = "none")

##BIX
qqnorm(dom$BIX)
gam_formula <- BIX ~ s(as.numeric(WaterLevel)) +s(as.numeric(Year)) + Ecosystem 
gam_model <- gam(
  gam_formula,
  data = dom,
  family = gaussian(),
  method = "REML",
)
summary(gam_model)
gam.check(gam_model, pch = 19, cex = 0.3)
DurbinWatsonTest(gam_model)
p1<-plot(gam_model, scheme = 2, pages = 1, shade = TRUE)

##Lag 1 Model
dom$BIX_lag1 <- c(NA, head(dom$BIX, -1))
lag_gam_formula <- BIX ~ s(as.numeric(WaterLevel)) +s(as.numeric(Year)) + Ecosystem + BIX_lag1
lag_gam_model <- gam(
  lag_gam_formula,
  data = dom,
  family = gaussian(),
  method = "REML"
)
summary(lag_gam_model)
gam.check(lag_gam_model, pch = 19, cex = 0.3)
DurbinWatsonTest(lag_gam_model)
p1<-plot(lag_gam_model, scheme = 2, pages = 1, shade = TRUE)

##GAMM - Generalized Additive Mixed Model
gamm_model <- gamm(BIX ~ s(as.numeric(WaterLevel), by = Ecosystem) + Year,
                   data = dom, method = "REML", random = list(Ecosystem = ~1), 
                   correlation = corAR1(form = ~ Date()))

summary(gamm_model$lme)
acf(residuals(gamm_model$lme, type = "normalized"))
pacf(residuals(gamm_model$lme, type = "normalized"))
summary(gamm_model$gam)
gam.check(gamm_model$gam, rep = 100)

# Generate conditional predictions and draw in one step
new_data <- with(dom, expand.grid(
  WaterLevel = seq(min(WaterLevel), max(WaterLevel), length.out = 100),
  Ecosystem = levels(Ecosystem),
  Year = levels(Year)
))

# Calculate predictions (on the scale of the response)
# Include the standard error (se.fit = TRUE)
preds <- predict(gamm_model$gam, newdata = new_data, type = "response", se.fit = TRUE)
new_data$fit <- preds$fit
new_data$se.fit <- preds$se.fit

# Plot the overlaid smooths with ggplot2
c<-ggplot(new_data, aes(x = WaterLevel, y = fit, color = Ecosystem, fill = Ecosystem)) +
  # Add confidence intervals
  geom_ribbon(aes(ymin = fit - 2*se.fit, ymax = fit + 2*se.fit), 
              alpha = 0.2, color = NA) +
  scale_color_manual(values =c("lightgreen", "green2","brown","brown2","turquoise2"))+
  # Add the smooth lines
  geom_line(aes(linetype = Ecosystem), linewidth = 1.5) +
  scale_linetype_manual(values = c("solid", "solid", "solid", "solid", "solid"))+
  labs(
    x = "Water Level (cm)",
    y = "BIX",
    color = "Group",
    fill = "Group"
  ) +
  theme_minimal()+
  theme(legend.position = "none")

##FI
qqnorm(dom$FI)
gam_formula <- FI ~ s(as.numeric(WaterLevel)) +s(as.numeric(Year)) + Ecosystem
gam_model <- gam(
  gam_formula,
  data = dom,
  family = gaussian(),
  method = "REML"
)
summary(gam_model)
gam.check(gam_model, pch = 19, cex = 0.3)
DurbinWatsonTest(gam_model)
p1<-plot(gam_model, scheme = 2, pages = 1, shade = TRUE)

##Lag 1 Model
dom$FI_lag1 <- c(NA, head(dom$FI, -1))
lag_gam_formula <- FI ~ s(as.numeric(WaterLevel)) +s(as.numeric(Year)) + Ecosystem + FI_lag1
lag_gam_model <- gam(
  lag_gam_formula,
  data = dom,
  family = gaussian(),
  method = "REML"
)
summary(lag_gam_model)
gam.check(lag_gam_model, pch = 19, cex = 0.3)
DurbinWatsonTest(lag_gam_model)
p1<-plot(lag_gam_model, scheme = 2, pages = 1, shade = TRUE)


##GAMM - Generalized Additive Mixed Model
gamm_model <- gamm(FI ~ s(as.numeric(WaterLevel), by = Ecosystem) + Year,
                   data = dom, method = "REML", random = list(Ecosystem = ~1), 
                   correlation = corAR1(form = ~ Date()))

summary(gamm_model$lme)
acf(residuals(gamm_model$lme, type = "normalized"))
pacf(residuals(gamm_model$lme, type = "normalized"))
summary(gamm_model$gam)
gam.check(gamm_model$gam, rep = 100)

# Generate conditional predictions and draw in one step
new_data <- with(dom, expand.grid(
  WaterLevel = seq(min(WaterLevel), max(WaterLevel), length.out = 100),
  Ecosystem = levels(Ecosystem),
  Year = levels(Year)
))

# Calculate predictions (on the scale of the response)
# Include the standard error (se.fit = TRUE)
preds <- predict(gamm_model$gam, newdata = new_data, type = "response", se.fit = TRUE)
new_data$fit <- preds$fit
new_data$se.fit <- preds$se.fit

# Plot the overlaid smooths with ggplot2
d<-ggplot(new_data, aes(x = WaterLevel, y = fit, color = Ecosystem, fill = Ecosystem)) +
  # Add confidence intervals
  geom_ribbon(aes(ymin = fit - 2*se.fit, ymax = fit + 2*se.fit), 
              alpha = 0.2, color = NA) +
  scale_color_manual(values =c("lightgreen", "green2","brown","brown2","turquoise2"))+
  # Add the smooth lines
  geom_line(aes(linetype = Ecosystem), linewidth = 1.5) +
  scale_linetype_manual(values = c("solid", "solid", "solid", "solid", "solid"))+
  labs(
    x = "Water Level (cm)",
    y = "FI",
    color = "Group",
    fill = "Group"
  ) +
  theme_minimal()+
  theme(legend.position = "none")

##SUVA254
qqnorm(dom$SUVA254)
gam_formula <- SUVA254 ~ s(as.numeric(WaterLevel)) +s(as.numeric(Year)) + Ecosystem
gam_model <- gam(
  gam_formula,
  data = dom,
  family = quasi(),
  method = "REML"
)
summary(gam_model)
gam.check(gam_model, pch = 19, cex = 0.3)
DurbinWatsonTest(gam_model)
p1<-plot(gam_model, scheme = 2, pages = 1, shade = TRUE)

plot_predictions(gam_model, condition = "WaterLevel", points =.5)+
  theme_classic(base_size = 12)+
  xlab("Water Level (cm)")

##GAMM - Generalized Additive Mixed Model
gamm_model <- gamm(SUVA254 ~ s(as.numeric(WaterLevel), by = Ecosystem) + Year,
                   data = dom, method = "REML", random = list(Ecosystem = ~1), 
                   correlation = corAR1(form = ~ Date()))

summary(gamm_model$lme)
acf(residuals(gamm_model$lme, type = "normalized"))
pacf(residuals(gamm_model$lme, type = "normalized"))
summary(gamm_model$gam)
gam.check(gamm_model$gam, rep = 100)

# Generate conditional predictions and draw in one step
new_data <- with(dom, expand.grid(
  WaterLevel = seq(min(WaterLevel), max(WaterLevel), length.out = 100),
  Ecosystem = levels(Ecosystem),
  Year = levels(Year)
))

# Calculate predictions (on the scale of the response)
# Include the standard error (se.fit = TRUE)
preds <- predict(gamm_model$gam, newdata = new_data, type = "response", se.fit = TRUE)
new_data$fit <- preds$fit
new_data$se.fit <- preds$se.fit

# Plot the overlaid smooths with ggplot2
e<-ggplot(new_data, aes(x = WaterLevel, y = fit, color = Ecosystem, fill = Ecosystem)) +
  # Add confidence intervals
  geom_ribbon(aes(ymin = fit - 2*se.fit, ymax = fit + 2*se.fit), 
              alpha = 0.2, color = NA) +
  scale_color_manual(values =c("lightgreen", "green2","brown","brown2","turquoise2"))+
  # Add the smooth lines
  geom_line(aes(linetype = Ecosystem), linewidth = 1.5) +
  scale_linetype_manual(values = c("solid", "solid", "solid", "solid", "solid"))+
  labs(
    x = "Water Level (cm)",
    y = "SUVA254",
    color = "Group",
    fill = "Group"
  ) +
  theme_minimal()+
  theme(legend.position = "none")


##E2:E3
qqnorm(dom$E2_E3)
gam_formula <- E2_E3 ~ s(as.numeric(WaterLevel)) +s(as.numeric(Year)) + Ecosystem
gam_model <- gam(
  gam_formula,
  data = dom,
  family = quasi(),
  method = "REML"
)
summary(gam_model)
gam.check(gam_model, pch = 19, cex = 0.3)
DurbinWatsonTest(gam_model)
p1<-plot(gam_model, scheme = 2, pages = 1, shade = TRUE)

##Lag 1 Model
dom$E2_E3_lag1 <- c(NA, head(dom$E2_E3, -1))
lag_gam_formula <- E2_E3 ~ s(as.numeric(WaterLevel)) +s(as.numeric(Year)) + Ecosystem + E2_E3_lag1
lag_gam_model <- gam(
  lag_gam_formula,
  data = dom,
  family = gaussian(),
  method = "REML"
)
summary(lag_gam_model)
gam.check(lag_gam_model, pch = 19, cex = 0.3)
DurbinWatsonTest(lag_gam_model)
p1<-plot(lag_gam_model, scheme = 2, pages = 1, shade = TRUE)

##GAMM - Generalized Additive Mixed Model
gamm_model <- gamm(E2_E3 ~ s(as.numeric(WaterLevel), by = Ecosystem) + Year,
                   data = dom, method = "REML", random = list(Ecosystem = ~1), 
                   correlation = corAR1(form = ~ Date()))

summary(gamm_model$lme)
acf(residuals(gamm_model$lme, type = "normalized"))
pacf(residuals(gamm_model$lme, type = "normalized"))
summary(gamm_model$gam)
gam.check(gamm_model$gam, rep = 100)

# Generate conditional predictions and draw in one step
new_data <- with(dom, expand.grid(
  WaterLevel = seq(min(WaterLevel), max(WaterLevel), length.out = 100),
  Ecosystem = levels(Ecosystem),
  Year = levels(Year)
))

# Calculate predictions (on the scale of the response)
# Include the standard error (se.fit = TRUE)
preds <- predict(gamm_model$gam, newdata = new_data, type = "response", se.fit = TRUE)
new_data$fit <- preds$fit
new_data$se.fit <- preds$se.fit

# Plot the overlaid smooths with ggplot2
f<-ggplot(new_data, aes(x = WaterLevel, y = fit, color = Ecosystem, fill = Ecosystem)) +
  # Add confidence intervals
  geom_ribbon(aes(ymin = fit - 2*se.fit, ymax = fit + 2*se.fit), 
              alpha = 0.2, color = NA) +
  scale_color_manual(values =c("lightgreen", "green2","brown","brown2","turquoise2"))+
  # Add the smooth lines
  geom_line(aes(linetype = Ecosystem), linewidth = 1.5) +
  scale_linetype_manual(values = c("solid", "solid", "solid", "solid", "solid"))+
  labs(
    x = "Water Level (cm)",
    y = "E2:E3",
    color = "Group",
    fill = "Group"
  ) +
  theme_minimal()+
  theme(legend.position = "none")

##SR
qqnorm(dom$SR)
gam_formula <- SR ~ s(as.numeric(WaterLevel)) +s(as.numeric(Year)) + Ecosystem 
gam_model <- gam(
  gam_formula,
  data = dom,
  family = quasi(),
  method = "REML"
)
summary(gam_model)
gam.check(gam_model, pch = 19, cex = 0.3)
DurbinWatsonTest(gam_model)
p1<-plot(gam_model, scheme = 2, pages = 1, shade = TRUE)

##Lag 1 Model
dom$SR_lag1 <- c(NA, head(dom$SR, -1))
lag_gam_formula <- SR ~ s(as.numeric(WaterLevel)) +s(as.numeric(Year)) + Ecosystem + SR_lag1
lag_gam_model <- gam(
  lag_gam_formula,
  data = dom,
  family = gaussian(),
  method = "REML"
)
summary(lag_gam_model)
gam.check(lag_gam_model, pch = 19, cex = 0.3)
DurbinWatsonTest(lag_gam_model)
p1<-plot(lag_gam_model, scheme = 2, pages = 1, shade = TRUE)

##GAMM - Generalized Additive Mixed Model
gamm_model <- gamm(SR ~ s(as.numeric(WaterLevel), by = Ecosystem) + Year,
                   data = dom, method = "REML", random = list(Ecosystem = ~1), 
                   correlation = corAR1(form = ~ Date()))

summary(gamm_model$lme)
acf(residuals(gamm_model$lme, type = "normalized"))
pacf(residuals(gamm_model$lme, type = "normalized"))
summary(gamm_model$gam)
gam.check(gamm_model$gam, rep = 100)

# Generate conditional predictions and draw in one step
new_data <- with(dom, expand.grid(
  WaterLevel = seq(min(WaterLevel), max(WaterLevel), length.out = 100),
  Ecosystem = levels(Ecosystem),
  Year = levels(Year)
))

# Calculate predictions (on the scale of the response)
# Include the standard error (se.fit = TRUE)
preds <- predict(gamm_model$gam, newdata = new_data, type = "response", se.fit = TRUE)
new_data$fit <- preds$fit
new_data$se.fit <- preds$se.fit

# Plot the overlaid smooths with ggplot2
g<-ggplot(new_data, aes(x = WaterLevel, y = fit, color = Ecosystem, fill = Ecosystem)) +
  # Add confidence intervals
  geom_ribbon(aes(ymin = fit - 2*se.fit, ymax = fit + 2*se.fit), 
              alpha = 0.2, color = NA) +
  scale_color_manual(values =c("lightgreen", "green2","brown","brown2","turquoise2"))+
  # Add the smooth lines
  geom_line(aes(linetype = Ecosystem), linewidth = 1.5) +
  scale_linetype_manual(values = c("solid", "solid", "solid", "solid", "solid"))+
  labs(
    x = "Water Level (cm)",
    y = "SR",
    color = "Group",
    fill = "Group"
  ) +
  theme_minimal()+
  theme(legend.position = "none")


##C1
qqnorm(dom$C1)
gam_formula <- C1 ~ s(as.numeric(WaterLevel)) +s(as.numeric(Year)) + Ecosystem
gam_model <- gam(
  gam_formula,
  data = dom,
  family = gaussian(),
  method = "REML"
)
summary(gam_model)
gam.check(gam_model, pch = 19, cex = 0.3)
DurbinWatsonTest(gam_model)
p1<-plot(gam_model, scheme = 2, pages = 1, shade = TRUE)

##Lag 1 Model
dom$C1_lag1 <- c(NA, head(dom$C1, -1))
lag_gam_formula <- C1 ~s(as.numeric(WaterLevel)) +s(as.numeric(Year)) + Ecosystem + C1_lag1
lag_gam_model <- gam(
  lag_gam_formula,
  data = dom,
  family = gaussian(),
  method = "REML"
)
summary(lag_gam_model)
gam.check(lag_gam_model, pch = 19, cex = 0.3)
DurbinWatsonTest(lag_gam_model)
p1<-plot(lag_gam_model, scheme = 2, pages = 1, shade = TRUE)

##GAMM - Generalized Additive Mixed Model
gamm_model <- gamm(C1 ~ s(as.numeric(WaterLevel), by = Ecosystem) + Year,
                   data = dom, method = "REML", random = list(Ecosystem = ~1), 
                   correlation = corAR1(form = ~ Date()))

summary(gamm_model$lme)
acf(residuals(gamm_model$lme, type = "normalized"))
pacf(residuals(gamm_model$lme, type = "normalized"))
summary(gamm_model$gam)
gam.check(gamm_model$gam, rep = 100)

# Generate conditional predictions and draw in one step
new_data <- with(dom, expand.grid(
  WaterLevel = seq(min(WaterLevel), max(WaterLevel), length.out = 100),
  Ecosystem = levels(Ecosystem),
  Year = levels(Year)
))

# Calculate predictions (on the scale of the response)
# Include the standard error (se.fit = TRUE)
preds <- predict(gamm_model$gam, newdata = new_data, type = "response", se.fit = TRUE)
new_data$fit <- preds$fit
new_data$se.fit <- preds$se.fit

# Plot the overlaid smooths with ggplot2
h<-ggplot(new_data, aes(x = WaterLevel, y = fit, color = Ecosystem, fill = Ecosystem)) +
  # Add confidence intervals
  geom_ribbon(aes(ymin = fit - 2*se.fit, ymax = fit + 2*se.fit), 
              alpha = 0.2, color = NA) +
  scale_color_manual(values =c("lightgreen", "green2","brown","brown2","turquoise2"))+
  # Add the smooth lines
  geom_line(aes(linetype = Ecosystem), linewidth = 1.5) +
  scale_linetype_manual(values = c("solid", "solid", "solid", "solid", "solid"))+
  labs(
    x = "Water Level (cm)",
    y = "% C1",
    color = "Group",
    fill = "Group"
  ) +
  theme_minimal()+
  theme(legend.position = "none")

##C2
qqnorm(dom$C2)
gam_formula <- C2 ~ s(as.numeric(WaterLevel)) +s(as.numeric(Year)) + Ecosystem
gam_model <- gam(
  gam_formula,
  data = dom,
  family = gaussian(),
  method = "REML"
)
summary(gam_model)
gam.check(gam_model, pch = 19, cex = 0.3)
DurbinWatsonTest(gam_model)
p1<-plot(gam_model, scheme = 2, pages = 1, shade = TRUE)

##Lag 1 Model
dom$C2_lag1 <- c(NA, head(dom$C2, -1))
lag_gam_formula <- C2 ~ s(as.numeric(WaterLevel)) +s(as.numeric(Year)) + Ecosystem + C2_lag1
lag_gam_model <- gam(
  lag_gam_formula,
  data = dom,
  family = gaussian(),
  method = "REML"
)
summary(lag_gam_model)
gam.check(lag_gam_model, pch = 19, cex = 0.3)
DurbinWatsonTest(lag_gam_model)
p1<-plot(lag_gam_model, scheme = 2, pages = 1, shade = TRUE)

##GAMM - Generalized Additive Mixed Model
gamm_model <- gamm(C2 ~ s(as.numeric(WaterLevel), by = Ecosystem) + Year,
                   data = dom, method = "REML", random = list(Ecosystem = ~1), 
                   correlation = corAR1(form = ~ Date()))

summary(gamm_model$lme)
acf(residuals(gamm_model$lme, type = "normalized"))
pacf(residuals(gamm_model$lme, type = "normalized"))
summary(gamm_model$gam)
gam.check(gamm_model$gam, rep = 100)

# Generate conditional predictions and draw in one step
new_data <- with(dom, expand.grid(
  WaterLevel = seq(min(WaterLevel), max(WaterLevel), length.out = 100),
  Ecosystem = levels(Ecosystem),
  Year = levels(Year)
))

# Calculate predictions (on the scale of the response)
# Include the standard error (se.fit = TRUE)
preds <- predict(gamm_model$gam, newdata = new_data, type = "response", se.fit = TRUE)
new_data$fit <- preds$fit
new_data$se.fit <- preds$se.fit

# Plot the overlaid smooths with ggplot2
i<-ggplot(new_data, aes(x = WaterLevel, y = fit, color = Ecosystem, fill = Ecosystem)) +
  # Add confidence intervals
  geom_ribbon(aes(ymin = fit - 2*se.fit, ymax = fit + 2*se.fit), 
              alpha = 0.2, color = NA) +
  scale_color_manual(values =c("lightgreen", "green2","brown","brown2","turquoise2"))+
  # Add the smooth lines
  geom_line(aes(linetype = Ecosystem), linewidth = 1.5) +
  scale_linetype_manual(values = c("solid", "solid", "solid", "solid", "solid"))+
  labs(
    x = "Water Level (cm)",
    y = "% C2",
    color = "Group",
    fill = "Group"
  ) +
  theme_minimal()+
  theme(legend.position = "none")

##C3
qqnorm(dom$C3)
gam_formula <- C3 ~ s(as.numeric(WaterLevel)) +s(as.numeric(Year)) + Ecosystem
gam_model <- gam(
  gam_formula,
  data = dom,
  family = gaussian(),
  method = "REML"
)
summary(gam_model)
gam.check(gam_model, pch = 19, cex = 0.3)
DurbinWatsonTest(gam_model)
p1<-plot(gam_model, scheme = 2, pages = 1, shade = TRUE)

##Lag 1 Model
dom$C3_lag1 <- c(NA, head(dom$C3, -1))
lag_gam_formula <- C3 ~ s(as.numeric(WaterLevel)) +s(as.numeric(Year)) + Ecosystem + C3_lag1
lag_gam_model <- gam(
  lag_gam_formula,
  data = dom,
  family = gaussian(),
  method = "REML"
)
summary(lag_gam_model)
gam.check(lag_gam_model, pch = 19, cex = 0.3)
DurbinWatsonTest(lag_gam_model)
p1<-plot(lag_gam_model, scheme = 2, pages = 1, shade = TRUE)

##GAMM - Generalized Additive Mixed Model
gamm_model <- gamm(C3 ~ s(as.numeric(WaterLevel), by = Ecosystem) + Year,
                   data = dom, method = "REML", random = list(Ecosystem = ~1), 
                   correlation = corAR1(form = ~ Date()))

summary(gamm_model$lme)
acf(residuals(gamm_model$lme, type = "normalized"))
pacf(residuals(gamm_model$lme, type = "normalized"))
summary(gamm_model$gam)
gam.check(gamm_model$gam, rep = 100)

# Generate conditional predictions and draw in one step
new_data <- with(dom, expand.grid(
  WaterLevel = seq(min(WaterLevel), max(WaterLevel), length.out = 100),
  Ecosystem = levels(Ecosystem),
  Year = levels(Year)
))

# Calculate predictions (on the scale of the response)
# Include the standard error (se.fit = TRUE)
preds <- predict(gamm_model$gam, newdata = new_data, type = "response", se.fit = TRUE)
new_data$fit <- preds$fit
new_data$se.fit <- preds$se.fit

# Plot the overlaid smooths with ggplot2
j<-ggplot(new_data, aes(x = WaterLevel, y = fit, color = Ecosystem, fill = Ecosystem)) +
  # Add confidence intervals
  geom_ribbon(aes(ymin = fit - 2*se.fit, ymax = fit + 2*se.fit), 
              alpha = 0.2, color = NA) +
  scale_color_manual(values =c("lightgreen", "green2","brown","brown2","turquoise2"))+
  # Add the smooth lines
  geom_line(aes(linetype = Ecosystem), linewidth = 1.5) +
  scale_linetype_manual(values = c("solid", "solid", "solid", "solid", "solid"))+
  labs(
    x = "Water Level (cm)",
    y = "% C3",
    color = "Group",
    fill = "Group"
  ) +
  theme_minimal()+
  theme(legend.position = "none")

##C4
qqnorm(dom$C4)
gam_formula <- C4 ~ s(as.numeric(WaterLevel)) +s(as.numeric(Year)) + Ecosystem
gam_model <- gam(
  gam_formula,
  data = dom,
  family = gaussian(),
  method = "REML"
)
summary(gam_model)
gam.check(gam_model, pch = 19, cex = 0.3)
DurbinWatsonTest(gam_model)
p1<-plot(gam_model, scheme = 2, pages = 1, shade = TRUE)

##Lag 1 Model
dom$C4_lag1 <- c(NA, head(dom$C4, -1))
lag_gam_formula <- C4 ~ s(as.numeric(WaterLevel)) +s(as.numeric(Year)) + Ecosystem + C4_lag1
lag_gam_model <- gam(
  lag_gam_formula,
  data = dom,
  family = gaussian(),
  method = "REML"
)
summary(lag_gam_model)
gam.check(lag_gam_model, pch = 19, cex = 0.3)
DurbinWatsonTest(lag_gam_model)
p1<-plot(lag_gam_model, scheme = 2, pages = 1, shade = TRUE)

##GAMM - Generalized Additive Mixed Model
gamm_model <- gamm(C4 ~ s(as.numeric(WaterLevel), by = Ecosystem) + Year,
                   data = dom, method = "REML", random = list(Ecosystem = ~1), 
                   correlation = corAR1(form = ~ Date()))

summary(gamm_model$lme)
acf(residuals(gamm_model$lme, type = "normalized"))
pacf(residuals(gamm_model$lme, type = "normalized"))
summary(gamm_model$gam)
gam.check(gamm_model$gam, rep = 100)

# Generate conditional predictions and draw in one step
new_data <- with(dom, expand.grid(
  WaterLevel = seq(min(WaterLevel), max(WaterLevel), length.out = 100),
  Ecosystem = levels(Ecosystem),
  Year = levels(Year)
))

# Calculate predictions (on the scale of the response)
# Include the standard error (se.fit = TRUE)
preds <- predict(gamm_model$gam, newdata = new_data, type = "response", se.fit = TRUE)
new_data$fit <- preds$fit
new_data$se.fit <- preds$se.fit

# Plot the overlaid smooths with ggplot2
k<-ggplot(new_data, aes(x = WaterLevel, y = fit, color = Ecosystem, fill = Ecosystem)) +
  # Add confidence intervals
  geom_ribbon(aes(ymin = fit - 2*se.fit, ymax = fit + 2*se.fit), 
              alpha = 0.2, color = NA) +
  scale_color_manual(values =c("lightgreen", "green2","brown","brown2","turquoise2"))+
  # Add the smooth lines
  geom_line(aes(linetype = Ecosystem), linewidth = 1.5) +
  scale_linetype_manual(values = c("solid", "solid", "solid", "solid", "solid"))+
  labs(
    x = "Water Level (cm)",
    y = "% C4",
    color = "Group",
    fill = "Group"
  ) +
  theme_minimal()+
  theme(legend.position = "none")

##C5
qqnorm(dom$C5)
gam_formula <- C5 ~ s(as.numeric(WaterLevel)) +s(as.numeric(Year)) + Ecosystem
gam_model <- gam(
  gam_formula,
  data = dom,
  family = quasi(),
  method = "REML"
)
summary(gam_model)
gam.check(gam_model, pch = 19, cex = 0.3)
DurbinWatsonTest(gam_model)
p1<-plot(gam_model, scheme = 2, pages = 1, shade = TRUE)

##Lag 1 Model
dom$C5_lag1 <- c(NA, head(dom$C5, -1))
lag_gam_formula <- C5 ~ s(as.numeric(WaterLevel)) +s(as.numeric(Year)) + Ecosystem + C5_lag1
lag_gam_model <- gam(
  lag_gam_formula,
  data = dom,
  family = gaussian(),
  method = "REML"
)
summary(lag_gam_model)
gam.check(lag_gam_model, pch = 19, cex = 0.3)
DurbinWatsonTest(lag_gam_model)
p1<-plot(lag_gam_model, scheme = 2, pages = 1, shade = TRUE)

##GAMM - Generalized Additive Mixed Model
gamm_model <- gamm(C5 ~ s(as.numeric(WaterLevel), by = Ecosystem) + Year,
                   data = dom, method = "REML", random = list(Ecosystem = ~1), 
                   correlation = corAR1(form = ~ Date()))

summary(gamm_model$lme)
acf(residuals(gamm_model$lme, type = "normalized"))
pacf(residuals(gamm_model$lme, type = "normalized"))
summary(gamm_model$gam)
gam.check(gamm_model$gam, rep = 100)

# Generate conditional predictions and draw in one step
new_data <- with(dom, expand.grid(
  WaterLevel = seq(min(WaterLevel), max(WaterLevel), length.out = 100),
  Ecosystem = levels(Ecosystem),
  Year = levels(Year)
))

# Calculate predictions (on the scale of the response)
# Include the standard error (se.fit = TRUE)
preds <- predict(gamm_model$gam, newdata = new_data, type = "response", se.fit = TRUE)
new_data$fit <- preds$fit
new_data$se.fit <- preds$se.fit

# Plot the overlaid smooths with ggplot2
l<-ggplot(new_data, aes(x = WaterLevel, y = fit, color = Ecosystem, fill = Ecosystem)) +
  # Add confidence intervals
  geom_ribbon(aes(ymin = fit - 2*se.fit, ymax = fit + 2*se.fit), 
              alpha = 0.2, color = NA) +
  scale_color_manual(values =c("lightgreen", "green2","brown","brown2","turquoise2"))+
  # Add the smooth lines
  geom_line(aes(linetype = Ecosystem), linewidth = 1.5) +
  scale_linetype_manual(values = c("solid", "solid", "solid", "solid", "solid"))+
  labs(
    x = "Water Level (cm)",
    y = "% C5",
    color = "Group",
    fill = "Group"
  ) +
  theme_minimal()+
  theme(legend.position = "none")

##C6
qqnorm(dom$C6)
gam_formula <- C6 ~ s(as.numeric(WaterLevel)) +s(as.numeric(Year)) + Ecosystem
gam_model <- gam(
  gam_formula,
  data = dom,
  family = gaussian(),
  method = "REML"
)
summary(gam_model)
gam.check(gam_model, pch = 19, cex = 0.3)
DurbinWatsonTest(gam_model)
p1<-plot(gam_model, scheme = 2, pages = 1, shade = TRUE)

##Lag 1 Model
dom$C6_lag1 <- c(NA, head(dom$C6, -1))
lag_gam_formula <- C6 ~ s(as.numeric(WaterLevel)) +s(as.numeric(Year)) + Ecosystem + C6_lag1
lag_gam_model <- gam(
  lag_gam_formula,
  data = dom,
  family = gaussian(),
  method = "REML"
)
summary(lag_gam_model)
gam.check(lag_gam_model, pch = 19, cex = 0.3)
DurbinWatsonTest(lag_gam_model)
p1<-plot(lag_gam_model, scheme = 2, pages = 1, shade = TRUE)
#p1<-plot_predictions(lag_gam_model, condition = "Year", 
#                    points = 0.5)
#p1<-plot_predictions(lag_gam_model, condition = "WaterLevel", 
#                     points = 0.5)

##GAMM - Generalized Additive Mixed Model
gamm_model <- gamm(C6 ~ s(as.numeric(WaterLevel), by = Ecosystem) + Year,
                   data = dom, method = "REML", random = list(Ecosystem = ~1), 
                   correlation = corAR1(form = ~ Date()))

summary(gamm_model$lme)
acf(residuals(gamm_model$lme, type = "normalized"))
pacf(residuals(gamm_model$lme, type = "normalized"))
summary(gamm_model$gam)
gam.check(gamm_model$gam, rep = 100)

# Generate conditional predictions and draw in one step
new_data <- with(dom, expand.grid(
  WaterLevel = seq(min(WaterLevel), max(WaterLevel), length.out = 100),
  Ecosystem = levels(Ecosystem),
  Year = levels(Year)
))

# Calculate predictions (on the scale of the response)
# Include the standard error (se.fit = TRUE)
preds <- predict(gamm_model$gam, newdata = new_data, type = "response", se.fit = TRUE)
new_data$fit <- preds$fit
new_data$se.fit <- preds$se.fit

# Plot the overlaid smooths with ggplot2
m<-ggplot(new_data, aes(x = WaterLevel, y = fit, color = Ecosystem, fill = Ecosystem)) +
  # Add confidence intervals
  geom_ribbon(aes(ymin = fit - 2*se.fit, ymax = fit + 2*se.fit), 
              alpha = 0.2, color = NA) +
  scale_color_manual(values =c("lightgreen", "green2","brown","brown2","turquoise2"))+
  # Add the smooth lines
  geom_line(aes(linetype = Ecosystem), linewidth = 1.5) +
  scale_linetype_manual(values = c("solid", "solid", "solid", "solid", "solid"))+
  labs(
    x = "Water Level (cm)",
    y = "% C6",
    color = "Group",
    fill = "Group"
  ) +
  theme_minimal()+
  theme(legend.position = "none")

grid.arrange(a,b,c,d,e,f,g,h,i,j,k,l,m, nrow=4,ncol=4)
#------------------------------------------------------------------------






