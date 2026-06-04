library(tidyverse)
d <- read.csv("Prevelance_of_Eye_Diseases_in_US.csv", header=T )
d <- d[d$age != 'ALL',]
x<-d$age
x<- sapply(strsplit(x,"-"), `[`, 1)
x<-as.numeric(gsub("\\+","",x))
y <- as.numeric(d$prevalence_rate)
cor.test(x, y, method="pearson")
