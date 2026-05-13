library("dplyr")
library("tidyr")
library("ggplot2")
#theme_set(theme_bw())
theme_set(theme_classic())
library(tidyverse)
library(ggrepel)


# 1 col - 240 points, 3.33 duim
# 2 col - from 300 to 504 points (4.167 and 7 duim)
# height (deith) 660 points, 9.167 duim include undergraph letter - 12 point for 1 str 
# size letters - 4.5 points
# Helvetica or Arial fonts work well for lettering. Lines should be no thinner than 0.5 point.


path <- "C:/Users/javel/OneDrive/_Work_Velmiskina/Projects/Comrades/_Work_Tyukina/Binomial uncertainty of reactions/Common/Tab_for_Figure1.csv"
#path <- "V:/julia/OneDrive/_Work_Velmiskina/Projects/Comrades/_Work_Tyukina/Binomial uncertainty of reactions/Common/Tab_for_Figure1.csv"

tab <- read_delim(path, ";") %>% 
  mutate(CI = as.character(CI),
         CI = factor(CI, levels = c("3", "4", "5", "10", "15"),
                     labels = c("CI = 3%", "CI = 4%", "CI = 5%", "CI = 10%", "CI = 15%")))

Small <- tab %>% group_by(CI) %>% 
  filter(p == 0.5)

graph <- ggplot(tab, aes(p,n, color = CI)) +
  geom_line() +
  geom_label_repel(aes(label = CI),
                   data = Small,
                   size = 3, nudge_x = 0.5, xlim = 0.5) +
  scale_x_continuous(name = "Observed probability of success (OPS)") +
  scale_y_continuous(name = "Number of necessary MD launches") +
  #scale_color_brewer(name="Confidence Interval",
  #                   palette="Set1") +
  scale_color_manual(name="Confidence Interval",
                     #values=c("firebrick2", "blue2","forestgreen", "darkviolet", "darkorange2")) +
                     values=c( "darkviolet", "darkorange2","forestgreen", "firebrick2", "blue2")) +
  theme(strip.text = element_text(face = "bold", size = 9),
        legend.position = "bottom", legend.box = "vertical",  legend.margin = margin(-10,0,0,0), legend.title.align=0.5,
        text = element_text(size = 9), axis.text.x = element_text(hjust = 0.5, vjust = 0.5),
        plot.title = element_text(hjust = 0.9), legend.text = element_text()) +
  theme_bw()+
  theme(legend.position =" none ") 

graph

#ggsave("V:/julia/OneDrive/_Work_Velmiskina/Projects/Comrades/_Work_Tyukina/Binomial uncertainty of reactions/Common/Figure1.png", graph, width=8.4, height=10, dpi=2000, units="cm")
ggsave("C:/Users/javel/OneDrive/_Work_Velmiskina/Projects/Comrades/_Work_Tyukina/Binomial uncertainty of reactions/Common/Figure1.png", graph, width=8.4, height=10, dpi=2000, units="cm")


path2 <- "C:/Users/javel/OneDrive/_Work_Velmiskina/Projects/Comrades/_Work_Tyukina/Binomial uncertainty of reactions/Common/Tab_for_Figure2.csv"
#path2 <- "V:/julia/OneDrive/_Work_Velmiskina/Projects/Comrades/_Work_Tyukina/Binomial uncertainty of reactions/Common/Tab_for_Figure2.csv"


tab2 <- read_delim(path2, ";") %>% 
  mutate(calc1ts = as.character(calc1ts)) %>% 
  mutate(calc1ts = factor(calc1ts, levels = c(4, 20, 100)))

Small2 <- tab2 %>% group_by(calc1ts) %>% 
  filter(numTS == 10) 

graph2 <- ggplot(tab2, aes(numTS, CI, color = calc1ts)) +
  geom_point(size = 0.5)+
  geom_line()+
  #geom_smooth(se = FALSE, formula = y ~ log(x), size = 0.7) +
  scale_x_continuous(name = "Number of TS", breaks = c(0,5,10,15,20,25,30)) +
  scale_y_continuous(name = "Length of 95% Confidence Interval",breaks = c(0,10,20,30,40,50,60,70)) +

  scale_color_manual(name="Number of launches from 1 TS:",
                     values=c("firebrick1", "blue3","forestgreen")) +
  theme_bw() +
  theme(legend.position = "bottom", legend.margin = margin(0,0,0,0),
        strip.text = element_text(face = "bold", size = 9),
        text = element_text(size = 9), axis.text.x = element_text(hjust = 0.5, vjust = 0.5), 
        plot.title = element_text(hjust = 0.9), legend.text = element_text(size = 9)) 

graph2

#
  
#ggsave("V:/julia/OneDrive/_Work_Velmiskina/Projects/Comrades/_Work_Tyukina/Binomial uncertainty of reactions/Common/Figure2.png", graph2, width=8.4, height=10, dpi=2000, units="cm")
ggsave("C:/Users/javel/OneDrive/_Work_Velmiskina/Projects/Comrades/_Work_Tyukina/Binomial uncertainty of reactions/Common/Figure2_2.png", graph2, width=8.4, height=10, dpi=2000, units="cm")

### --- ###

#path3 = "V:/julia/OneDrive/LargeStock/??????? ????/Distributions.csv"
path3 = "C:/Users/javel/OneDrive/LargeStock/??????? ????/Distributions.csv"
#path_add = "V:/julia/OneDrive/LargeStock/??????? ????/Add_Distribution.txt"
path_add = "C:/Users/javel/OneDrive/LargeStock/??????? ????/Add_Distribution.txt"

tab3_add <- read_delim(path_add) %>% 
  mutate(Type = "Three") 

tab3 <- read_delim(path3) %>% select(-...1) %>% 
  mutate(Type = "Two") %>% 
  separate(Upper, c('col1a', 'col1b')) %>% separate(Lower, c('col2a', 'col2b')) %>% 
  mutate(Upper = as.numeric(paste(col1a, sep = ".", col1b)),
         Lower = as.numeric(paste(col2a, sep = ".", col2b)),
         CI_length = CI_length/100) %>% 
  select(Type, Num_MD_runs, CI_length, Upper, Lower)# %>% 
#  bind_rows(tab3_add)

tab3a <- tab3 %>% select(Type, Num_MD_runs, CI_length)

tab3b <- tab3 %>% select(Type, Upper, Lower) %>% filter(Upper != "Nan")
  

plot3a_MD <- ggplot(tab3a) +
  geom_histogram(aes(Num_MD_runs, fill = Type, color = Type), binwidth = 20, alpha = .3, position="identity") +
  scale_color_manual(values=c("blue", "blue")) +
  scale_fill_manual(values=c("dodgerblue","dodgerblue")) +
  scale_x_continuous(name = "Number of MD runs", breaks = c(0, 200, 400, 600, 800, 1000, 1200, 1400), limits = c(0, 1400)) +
  scale_y_continuous(name = "Count") +
  theme(strip.text = element_text(face = "bold", size = 9),
        legend.position = "bottom", legend.box = "vertical",  legend.margin = margin(0,0,0,0), legend.title.align=0.5,
        text = element_text(size = 9), axis.text.x = element_text(hjust = 0.5, vjust = 0.5), 
        plot.title = element_text(hjust = 0.9), legend.text = element_text(size = 9)) +
  theme(legend.position =" none ")
plot3a_MD

ggsave("V:/julia/OneDrive/_Work_Velmiskina/Projects/Comrades/_Work_Tyukina/Binomial uncertainty of reactions/Common/Figure3a_MD.png", plot3a_MD, width=8.4, height=5, dpi=2000, units="cm")


plot3a_CI <- ggplot(tab3a) +
  #geom_histogram(aes(CI_length), color="aquamarine4", fill="aquamarine1", binwidth = 3) +
  geom_histogram(aes(CI_length, fill = Type, color = Type), binwidth = 3, alpha = .3, position="identity") +
#  scale_color_manual(values=c("darkslateblue", "mediumpurple1")) +
#  scale_fill_manual(values=c("sienna4", "sienna1")) +
  scale_x_continuous(name = "Length of 95% CI") +
  scale_y_continuous(name = "Count") +
  theme(strip.text = element_text(face = "bold", size = 9),
        legend.position = "bottom", legend.box = "vertical",  legend.margin = margin(0,0,0,0), legend.title.align=0.5,
        text = element_text(size = 9), axis.text.x = element_text(hjust = 0.5, vjust = 0.5), 
        plot.title = element_text(hjust = 0.9), legend.text = element_text(size = 9)) +
  theme(legend.position =" none ")
plot3a_CI

ggsave("V:/julia/OneDrive/_Work_Velmiskina/Projects/Comrades/_Work_Tyukina/Binomial uncertainty of reactions/Common/Figure3a_CI.png", plot3a_CI, width=8.4, height=5, dpi=2000, units="cm")


plot3b_Up <- ggplot(tab3b) +
  #geom_histogram(aes(Upper), color="darkslateblue", fill="mediumpurple1", binwidth = 9) +
  geom_histogram(aes(Upper, fill = Type, color = Type), binwidth = 9, alpha = .3, position="identity") +
  scale_color_manual(values=c("green4", "green4")) +
  scale_fill_manual(values=c("greenyellow", "greenyellow")) +
  
  scale_x_continuous(name = "Relative distance from observed product ratio (OPR) \nto the upper bound", breaks = c(0,50, 100,150,200,250,300,350,400,450,500), limits = c(0, 500)) +
  scale_y_continuous(name = "Count") +
  theme(strip.text = element_text(face = "bold", size = 9),
        legend.position = "bottom", legend.box = "vertical",  legend.margin = margin(0,0,0,0), legend.title.align=0.5,
        text = element_text(size = 9), axis.text.x = element_text(hjust = 0.5, vjust = 0.5), 
        plot.title = element_text(hjust = 0.9), legend.text = element_text(size = 9)) +
  theme(legend.position =" none ")
plot3b_Up
ggsave("V:/julia/OneDrive/_Work_Velmiskina/Projects/Comrades/_Work_Tyukina/Binomial uncertainty of reactions/Common/Figure3b_Up.png", plot3b_Up, width=8.4, height=5, dpi=2000, units="cm")


plot3b_Low <- ggplot(tab3b) +
  #geom_histogram(aes(Lower), color="sienna4", fill="sienna1", binwidth = 3) +
  geom_histogram(aes(Lower, fill = Type, color = Type), binwidth = 3, alpha = .3, position="identity") +
  scale_color_manual(values=c("mediumpurple4", "mediumpurple4")) +
  scale_fill_manual(values=c("mediumpurple1", "mediumpurple1")) +
  
  scale_x_continuous(name = "Relative distance from observed product ratio (OPR) \nto the lower bound", breaks = c(10, 20, 30, 40, 50, 60, 70, 80, 90), limits = c(10, 90)) + 
  scale_y_continuous(name = "Count") +
  theme(strip.text = element_text(face = "bold", size = 9),
        legend.position = "bottom", legend.box = "vertical",  legend.margin = margin(0,0,0,0), legend.title.align=0.5,
        text = element_text(size = 9), axis.text.x = element_text(hjust = 0.5, vjust = 0.5), 
        plot.title = element_text(hjust = 0.9), legend.text = element_text(size = 9)) +
  theme(legend.position =" none ")
plot3b_Low
  

ggsave("V:/julia/OneDrive/_Work_Velmiskina/Projects/Comrades/_Work_Tyukina/Binomial uncertainty of reactions/Common/Figure3b_Low.png", plot3b_Low, width=8.4, height=5, dpi=2000, units="cm")

### --- ###




z = 1.96
p = seq(0, 1, by = 0.0002)
n = seq(0, 5000, by = 1)

tab <- data.frame(p) %>% 
  mutate(CI = 2*z*sqrt( ((p*(1-p))/(n)) + (z^2)/(4*n^2) )/ (1 + (z^2/n)), 
         n = n)

yac("Solve(2*1.96*sqrt( ((0.4*(1-0.4))/(n)) + (1.96^2)/(4*n^2) )/ (1 +(1.96^2/n))==15, n)")

r = 15
fnToFindRoot = function(n) {
  n <- 100
  return(#200*1.96*sqrt((4*n*0.4*(1-0.4)+3.8416)/(4*n^2))/((n+3.8416)/n) - r)
    
    ((2*1.96*sqrt( ((0.4*(1-0.4))/(n)) + (1.96^2)/(4*n^2) )) / (1 +(1.96^2)/n) ) - r)
}
# arbitrary starting values
n0 = 100
# minimise the function to get the parameter estimates
rootSearch = optim(n0, fnToFindRoot,method = 'BFGS', hessian=TRUE)
str(rootSearch)
fnToFindRoot(rootSearch$par)

