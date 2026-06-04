library(tidyverse)
pdf("visualization.pdf")
d <- read_csv("Prevelance_of_Eye_Diseases_in_US.csv", show_col_types = FALSE)
d <- d[d$age != 'ALL',]
x<-d$age
x<- sapply(strsplit(x,"-"), `[`, 1)
x<-as.numeric(gsub("\\+","",x))
y<-d$prevalence_rate
plot(x, y, main = "Prevalence rate of vision problems vs Age", xlab = "Age", ylab = "Prevalence rate", col ="grey" , frame = T)
model <- lm(y ~ x, data= d)
abline(model, col="blue",lwd=2)
h <- hist(y, ylim = c(0,35000), 8, main = "Prevalence rate Frequency", xlab = "Prevalence rate", ylab = "Frequency", col = "azure")
mn <- mean(y)
stdy <- sd(y)
ymin<- min(y, na.rm = TRUE)
ymax<- max(y, na.rm = TRUE)
x <- seq(ymin,ymax,0.1)
y1 <- dnorm(x, mean = mn, sd = stdy)
y1 <- y1* diff(h$mids[1:2])*length(y);
lines(x,y1,col="blue",lwd=2)