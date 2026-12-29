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

# install.packages(c("dplyr", "ggplot2", "emmeans")) # run once if needed
library(dplyr)
library(ggplot2)
library(emmeans)

# 1. Compute annual maximum water level per Ecosystem (2012–2022)
df_wl_max <- df_dom.long %>%
  mutate(
    Year  = as.numeric(as.character(Year)),
    value = as.numeric(value)
  ) %>%
  filter(!is.na(Year), !is.na(value), !is.na(Ecosystem), Year >= 2012, Year <= 2022) %>%
  group_by(Ecosystem, Year) %>%
  summarise(max_wl = max(value, na.rm = TRUE), .groups = "drop")

# 2. Per-ecosystem trend analysis (OLS linear regression + Spearman rank check)
trend_by_eco <- df_wl_max %>%
  group_by(Ecosystem) %>%
  group_modify(~ {
    n_yrs <- nrow(.x)
    if (n_yrs >= 3) {
      fit   <- lm(max_wl ~ Year, data = .x)
      sm    <- summary(fit)
      sp    <- cor.test(.x$Year, .x$max_wl, method = "spearman", exact = FALSE)
      tibble(
        n_years       = n_yrs,
        min_max_wl    = min(.x$max_wl),
        max_max_wl    = max(.x$max_wl),
        mean_max_wl   = mean(.x$max_wl),
        slope_cm_yr   = coef(fit)[["Year"]],
        r2            = sm$r.squared,
        lm_p_value    = sm$coefficients["Year", "Pr(>|t|)"],
        spearman_rho  = unname(sp$estimate),
        spearman_p    = sp$p.value
      )
    } else {
      tibble(
        n_years = n_yrs, min_max_wl = NA_real_, max_max_wl = NA_real_,
        mean_max_wl = NA_real_, slope_cm_yr = NA_real_, r2 = NA_real_,
        lm_p_value = NA_real_, spearman_rho = NA_real_, spearman_p = NA_real_
      )
    }
  }) %>%
  ungroup() %>%
  mutate(
    sig = case_when(
      is.na(lm_p_value)  ~ "",
      lm_p_value < 0.001 ~ "***",
      lm_p_value < 0.01  ~ "**",
      lm_p_value < 0.05  ~ "*",
      TRUE               ~ ""
    ),
    across(c(min_max_wl, max_max_wl, mean_max_wl, slope_cm_yr, r2, spearman_rho), ~ round(.x, 3)),
    across(c(lm_p_value, spearman_p), ~ signif(.x, 3))
  )

print(trend_by_eco)
write.csv(trend_by_eco, "max_water_level_trends_by_ecosystem.csv", row.names = FALSE)

# 3. Compare max water level trends AMONG ecosystems (Year × Ecosystem interaction)
# Center Year at 2012 so intercepts represent estimated 2012 max water level
df_wl_max <- df_wl_max %>% mutate(Year_c = Year - 2012)

fit_ancova <- lm(max_wl ~ Year_c * Ecosystem, data = df_wl_max)
print(anova(fit_ancova))  # Tests: overall Year trend, Ecosystem differences, and Year:Ecosystem slope differences

# Pairwise comparison of slopes (cm/yr) among ecosystems (Tukey-adjusted)
slope_comps <- emtrends(fit_ancova, pairwise ~ Ecosystem, var = "Year_c", adjust = "tukey")
print(slope_comps$emtrends)   # Slope ± 95% CI per ecosystem
print(slope_comps$contrasts)  # Pairwise tests of whether slopes differ

# 4. Plot annual max water levels with OLS trend lines per ecosystem
p_max_wl <- ggplot(df_dom.long %>% filter(Year >= 2012, Year <= 2022),
                   aes(x = as.numeric(as.character(Year)), y = value)) +
  geom_point(color = "blue", alpha = 0.25) +
  geom_line(data = df_wl_max, aes(x = Year, y = max_wl), color = "blue", linewidth = 0.8) +
  geom_point(data = df_wl_max, aes(x = Year, y = max_wl, shape = Ecosystem), color = "blue", size = 3) +
  geom_smooth(data = df_wl_max, aes(x = Year, y = max_wl),
              method = "lm", se = TRUE, color = "black", linetype = "dashed", linewidth = 0.8) +
  scale_shape_manual(values = c(21, 19, 15, 22, 17)) +
  scale_x_continuous(breaks = 2012:2022) +
  facet_wrap(~ Ecosystem) +
  labs(
    title    = "Annual Maximum Water Level by Ecosystem (2012–2022)",
    subtitle = "Faint points: all observations | Blue line/points: annual max | Dashed line: OLS trend (±95% CI)",
    x        = "Year",
    y        = "Water Level (cm)"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    plot.title      = element_text(face = "bold"),
    legend.position = "none",
    axis.text.x     = element_text(angle = 90, vjust = 0.5, hjust = 1)
  )

print(p_max_wl)
ggsave("max_water_level_trends_by_ecosystem.png", plot = p_max_wl, width = 12, height = 7, dpi = 300)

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

# install.packages(c("dplyr", "tidyr", "ggplot2", "emmeans")) # run once if needed
library(dplyr)
library(tidyr)
library(ggplot2)
library(emmeans)

# 1. Pivot DOC & compute annual maximum DOC per Ecosystem (2012–2022)
df_dom.long <- dom %>%
  select(Year, Ecosystem, DOC) %>%
  pivot_longer(c(-Ecosystem, -Year), names_to = "variable", values_to = "value") %>%
  mutate(
    Year  = as.numeric(as.character(Year)),
    value = as.numeric(value)
  ) %>%
  filter(!is.na(Year), !is.na(value), !is.na(Ecosystem), Year >= 2012, Year <= 2022)

df_doc_max <- df_dom.long %>%
  group_by(Ecosystem, Year) %>%
  summarise(max_doc = max(value, na.rm = TRUE), .groups = "drop")

# 2. Per-ecosystem trend analysis (OLS linear regression + Spearman rank check)
doc_trend_by_eco <- df_doc_max %>%
  group_by(Ecosystem) %>%
  group_modify(~ {
    n_yrs <- nrow(.x)
    if (n_yrs >= 3) {
      fit <- lm(max_doc ~ Year, data = .x)
      sm  <- summary(fit)
      sp  <- cor.test(.x$Year, .x$max_doc, method = "spearman", exact = FALSE)
      tibble(
        n_years       = n_yrs,
        min_max_doc   = min(.x$max_doc),
        max_max_doc   = max(.x$max_doc),
        mean_max_doc  = mean(.x$max_doc),
        slope_mg_L_yr = coef(fit)[["Year"]],
        r2            = sm$r.squared,
        lm_p_value    = sm$coefficients["Year", "Pr(>|t|)"],
        spearman_rho  = unname(sp$estimate),
        spearman_p    = sp$p.value
      )
    } else {
      tibble(
        n_years = n_yrs, min_max_doc = NA_real_, max_max_doc = NA_real_,
        mean_max_doc = NA_real_, slope_mg_L_yr = NA_real_, r2 = NA_real_,
        lm_p_value = NA_real_, spearman_rho = NA_real_, spearman_p = NA_real_
      )
    }
  }) %>%
  ungroup() %>%
  mutate(
    sig = case_when(
      is.na(lm_p_value)  ~ "",
      lm_p_value < 0.001 ~ "***",
      lm_p_value < 0.01  ~ "**",
      lm_p_value < 0.05  ~ "*",
      TRUE               ~ ""
    ),
    across(c(min_max_doc, max_max_doc, mean_max_doc, slope_mg_L_yr, r2, spearman_rho), ~ round(.x, 3)),
    across(c(lm_p_value, spearman_p), ~ signif(.x, 3))
  )

print(doc_trend_by_eco)
write.csv(doc_trend_by_eco, "max_doc_trends_by_ecosystem.csv", row.names = FALSE)

# 3. Compare max DOC trends AMONG ecosystems (Year × Ecosystem interaction)
df_doc_max <- df_doc_max %>% mutate(Year_c = Year - 2012)

fit_doc_ancova <- lm(max_doc ~ Year_c * Ecosystem, data = df_doc_max)
print(anova(fit_doc_ancova))  # Tests: Year trend, Ecosystem differences, & Year:Ecosystem slope differences

# Pairwise comparison of slopes (mg L^-1 yr^-1) among ecosystems (Tukey-adjusted)
doc_slope_comps <- emtrends(fit_doc_ancova, pairwise ~ Ecosystem, var = "Year_c", adjust = "tukey")
print(doc_slope_comps$emtrends)   # Slope ± 95% CI per ecosystem
print(doc_slope_comps$contrasts)  # Pairwise tests of whether slopes differ

# 4. Plot annual max DOC with OLS trend lines per ecosystem
p_max_doc <- ggplot(df_dom.long, aes(x = Year, y = value)) +
  geom_point(color = "black", alpha = 0.25) +
  geom_line(data = df_doc_max, aes(x = Year, y = max_doc), color = "black", linewidth = 0.8) +
  geom_point(data = df_doc_max, aes(x = Year, y = max_doc, shape = Ecosystem), color = "black", size = 3) +
  geom_smooth(data = df_doc_max, aes(x = Year, y = max_doc),
              method = "lm", se = TRUE, color = "red3", linetype = "dashed", linewidth = 0.8) +
  scale_shape_manual(values = c(21, 19, 15, 22, 17)) +
  scale_x_continuous(breaks = 2012:2022) +
  facet_wrap(~ Ecosystem) +
  labs(
    title    = expression("Annual Maximum DOC by Ecosystem (2012–2022)"),
    subtitle = "Faint points: all observations | Black line/points: annual max | Red dashed line: OLS trend (±95% CI)",
    x        = "Year",
    y        = expression("DOC" ~ (mg ~ L^-1))
  ) +
  theme_minimal(base_size = 11) +
  theme(
    plot.title      = element_text(face = "bold"),
    legend.position = "none",
    axis.text.x     = element_text(angle = 90, vjust = 0.5, hjust = 1)
  )

print(p_max_doc)
ggsave("max_doc_trends_by_ecosystem.png", plot = p_max_doc, width = 12, height = 7, dpi = 300)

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

# Build plot (linear trends + 95% CI bands fit to all points)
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

# Extract linear trend statistics per Ecosystem & variable (matching geom_smooth)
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

# Combine plot with summary table below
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
  
  # Extract trend statistics per Ecosystem & variable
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
  
  
  # Combine plot `a` on top and table below (adjust heights as needed)
  combined_plot <- a / wrap_elements(tbl_grob) + plot_layout(heights = c(2.5, 1))
  ggsave("dom_waterlevel_trends_with_table.png", combined_plot, width = 12, height = 10, dpi = 300)  
  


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

# Extract trend statistics per Ecosystem & variable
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

#### Select & Pivot All DOM Variables vs Water Level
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

#### Faceted Scatter + Linear Trend Plot (free y-axis per variable)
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

#### Export Full Linear Trend Table (matching geom_smooth)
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

#### Compact Comparison Heatmap: Signed R² & Significance (* p<0.05, ** p<0.01, *** p<0.001)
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
