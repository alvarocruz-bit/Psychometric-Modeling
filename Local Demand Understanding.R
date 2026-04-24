#########################################################
########## Local Travel - Personality Modeling ##########
#########################################################

library(stats)
library(ltm)
library(psych)
library(viridis)
library(RColorBrewer)
library(catIrt)
library(dplyr)
library(mirt)
library(mstR)
library(dplyr)
library(MASS)
library(ggplot2)
set.seed(1234)

#nominal response model simulation functions
p.nrm=function(a,b,theta){
  I=length(theta)
  J=nrow(b)
  K=ncol(b)
  p=array(0,dim=c(I,J,K))
  for(i in 1:I){
    for(j in 1:J){
      ex = exp(a[j,]*(theta[i]-b[j,]))
      p[i,j,]=ex/sum(ex)
    }
  }
  return(p)
}

response.nrm=function(a,b,theta){
  I=length(theta)
  J=nrow(b)
  K=ncol(b)
  u=matrix(runif(I*J),I,J)
  p=p.nrm(a,b,theta)
  cum.p=apply(p,1:2,cumsum)
  temp=array(0,dim=c(I,J,K))
  for(k in 1:K){
    temp[,,k]=1*(u>cum.p[k,,])
  }
  resp=apply(temp,1:2,sum)
  return(resp)
}

#New York City only
#local_1 = read.csv("~/Downloads/Local+Demand+Understanding_March+4,+2022_12.45.csv")

#removing first two rows
#local_1 = local_1[-c(1,2),]

#All cities: New York, Los Angeles, London
local = read.csv("~/Downloads/Local+Demand+Understanding_March+4,+2022_12.44.csv")
local = read.csv("~/Downloads/Local Demand Understanding_March 22, 2022_16.csv")
local = read_excel("Desktop/Project - Local Personality /Local Demand Understanding_March 22, 2022_16.02.xlsx")

#removing first two rows
local = local[-c(1,2),]

#reverting to data.frame
local = as.data.frame(local)
local = subset(local, local$Finished=="True")

#creating city variable
local$city=with(local,ifelse(local$Q2=="Yes","NYC",
                             ifelse(local$Q3=="Yes","LA",
                                    ifelse(local$Q4=="Yes","London",NA))))

city = case_when(
  local$Q2=="Yes" ~ "NYC",
  local$Q4=="Yes" ~ "London",
  local$Q3=="Yes" ~ "LA",
  TRUE ~ "NA"
)

local$city=city

table(local$city)
#########################################################
############## Some Exploratory Analyses ################
#########################################################


#identifying HEXACO questions
psych_questions = c("city","Q340","Q341","Q347","Q348","Q349","Q350","Q351","Q353","Q355",
                    "Q358","Q359","Q360","Q361","Q365","Q366","Q367","Q373","Q376",
                    "Q377","Q378","Q379","Q381","Q382","Q383","Q384","Q385","Q386",
                    "Q387","Q388","Q389","Q390","Q391","Q392","Q393","Q394","Q395",
                    "Q396","Q397","Q398","ResponseId")

demos = c("Q6","Q464","Q336_1","Q336_2","Q336_3","Q336_4","Q336_5","Q336_6","Q336_7")

psych = local[,psych_questions]

psych[,2:40] = sapply(psych[,2:40],as.factor)

#recoding answers
psych[psych == "Strongly disagree"] = 1
psych[psych == "Somewhat disagree"] = 2  
psych[psych == "Neither agree nor disagree"] = 3
psych[psych == "Somewhat agree"] = 4
psych[psych == "Strongly agree"] = 5

psych[,2:40] = sapply(psych[,2:40],as.numeric)

x=aggregate(psych[,2:40], list(psych$city),FUN=mean)
x=t(x)
write.csv(x, "~/Desktop/x.csv")

#confirmatory factor analysis


###############################################################
#### HEXACO/Big 5 + Honesty/Humility Grouping of Questions ####
###############################################################

#reverse coded questions need to be "reversed"
#questions: Q340, Q349, Q350, Q353, Q355, Q359, Q360, Q361, Q367, Q373
#continued: Q376, Q379, Q385, Q386, Q389, Q391, Q392, Q395, Q397

psych=as.data.frame(psych)

psych$Q340_new=with(psych, ifelse(Q340==1,5,
                                  ifelse(Q340==2,4,
                                         ifelse(Q340==3,3,
                                                ifelse(Q340==4,2,
                                                       ifelse(Q340==5,1,NA))))))

psych$Q349_new=with(psych, ifelse(Q349==1,5,
                                  ifelse(Q349==2,4,
                                         ifelse(Q349==3,3,
                                                ifelse(Q349==4,2,
                                                       ifelse(Q349==5,1,NA))))))

psych$Q350_new=with(psych, ifelse(Q350==1,5,
                                  ifelse(Q350==2,4,
                                         ifelse(Q350==3,3,
                                                ifelse(Q350==4,2,
                                                       ifelse(Q350==5,1,NA))))))

psych$Q353_new=with(psych, ifelse(Q353==1,5,
                                  ifelse(Q353==2,4,
                                         ifelse(Q353==3,3,
                                                ifelse(Q353==4,2,
                                                       ifelse(Q353==5,1,NA))))))

psych$Q355_new=with(psych, ifelse(Q355==1,5,
                                  ifelse(Q355==2,4,
                                         ifelse(Q355==3,3,
                                                ifelse(Q355==4,2,
                                                       ifelse(Q355==5,1,NA))))))

psych$Q359_new=with(psych, ifelse(Q359==1,5,
                                  ifelse(Q359==2,4,
                                         ifelse(Q359==3,3,
                                                ifelse(Q359==4,2,
                                                       ifelse(Q359==5,1,NA))))))

psych$Q360_new=with(psych, ifelse(Q360==1,5,
                                  ifelse(Q360==2,4,
                                         ifelse(Q360==3,3,
                                                ifelse(Q360==4,2,
                                                       ifelse(Q360==5,1,NA))))))

psych$Q361_new=with(psych, ifelse(Q361==1,5,
                                  ifelse(Q361==2,4,
                                         ifelse(Q361==3,3,
                                                ifelse(Q361==4,2,
                                                       ifelse(Q361==5,1,NA))))))

psych$Q367_new=with(psych, ifelse(Q367==1,5,
                                  ifelse(Q367==2,4,
                                         ifelse(Q367==3,3,
                                                ifelse(Q367==4,2,
                                                       ifelse(Q367==5,1,NA))))))

psych$Q373_new=with(psych, ifelse(Q373==1,5,
                                  ifelse(Q373==2,4,
                                         ifelse(Q373==3,3,
                                                ifelse(Q373==4,2,
                                                       ifelse(Q373==5,1,NA))))))

psych$Q376_new=with(psych, ifelse(Q376==1,5,
                                  ifelse(Q376==2,4,
                                         ifelse(Q376==3,3,
                                                ifelse(Q376==4,2,
                                                       ifelse(Q376==5,1,NA))))))

psych$Q379_new=with(psych, ifelse(Q379==1,5,
                                  ifelse(Q379==2,4,
                                         ifelse(Q379==3,3,
                                                ifelse(Q379==4,2,
                                                       ifelse(Q379==5,1,NA))))))

psych$Q385_new=with(psych, ifelse(Q385==1,5,
                                  ifelse(Q385==2,4,
                                         ifelse(Q385==3,3,
                                                ifelse(Q385==4,2,
                                                       ifelse(Q385==5,1,NA))))))

psych$Q386_new=with(psych, ifelse(Q386==1,5,
                                  ifelse(Q386==2,4,
                                         ifelse(Q386==3,3,
                                                ifelse(Q386==4,2,
                                                       ifelse(Q386==5,1,NA))))))

psych$Q389_new=with(psych, ifelse(Q389==1,5,
                                  ifelse(Q389==2,4,
                                         ifelse(Q389==3,3,
                                                ifelse(Q389==4,2,
                                                       ifelse(Q389==5,1,NA))))))

psych$Q391_new=with(psych, ifelse(Q391==1,5,
                                  ifelse(Q391==2,4,
                                         ifelse(Q391==3,3,
                                                ifelse(Q391==4,2,
                                                       ifelse(Q391==5,1,NA))))))

psych$Q392_new=with(psych, ifelse(Q392==1,5,
                                  ifelse(Q392==2,4,
                                         ifelse(Q392==3,3,
                                                ifelse(Q392==4,2,
                                                       ifelse(Q392==5,1,NA))))))

psych$Q395_new=with(psych, ifelse(Q395==1,5,
                                  ifelse(Q395==2,4,
                                         ifelse(Q395==3,3,
                                                ifelse(Q395==4,2,
                                                       ifelse(Q395==5,1,NA))))))

psych$Q397_new=with(psych, ifelse(Q397==1,5,
                                  ifelse(Q397==2,4,
                                         ifelse(Q397==3,3,
                                                ifelse(Q397==4,2,
                                                       ifelse(Q397==5,1,NA))))))

#grouping questions by what they intend to measure

#(O)penness (to Experience)
openness=c("Q340_new","Q347","Q359_new","Q382","Q387","Q392_new")
#nyc: Q347 & Q382 & Q387 may not be fitting properly
#london: 

#(C)onscientiousness
conscientiousness=c("Q341","Q348","Q353_new","Q360_new","Q376_new","Q393","Q397_new")
#nyc: Q341 & Q348 may not be fitting properly

#E(X)traversion
extraversion=c("Q350_new","Q365","Q378","Q384","Q389_new","Q398")
#nyc: Q350 may not be fitting data properly

#(A)greeableness
agreeableness=c("Q349_new","Q355_new","Q361_new","Q377","Q383","Q388","Q394")
#nyc: Q383 & Q388 & Q394 may not be fitting properly

#(N)euroticism/(E)motionality
neuroticism=c("Q351","Q366","Q379_new","Q385_new","Q390","Q395_new")
#nyc: Q351 may not be fitting properly

#(H)onesty/Humility
honesty=c("Q358","Q367_new","Q373_new","Q381","Q386_new","Q391_new","Q396")

####################################################
############ City-specific Modeling ################
####################################################

nyc=subset(psych, psych$city=="NYC")
london=subset(psych, psych$city=="London")
la=subset(psych, psych$city=="LA")

d=nyc
d=london
d=la

###################################################################
############## Modeling of HEXACO Latent Traits ###################
###################################################################

##########################################
######## Openness to Experience ##########
##########################################

openness=c("Q340_new","Q347","Q359_new","Q382","Q387","Q392_new")
openness=c("Q340_new","Q347","Q359_new","Q382","Q392_new")
openness=c("Q340_new","Q359_new","Q382","Q392_new")

openness.grm<-grm(d[,openness],constrained=F, IRT.param=T)
summary(openness.grm)
coef(openness.grm)

plot(openness.grm, lwd = 2, cex = 0.8,
     legend = TRUE, cx = "topright",
     xlab = "Openness", cex.main = 1,
     cex.lab = 1, cex.axis = 1)

#nyc&london: Q347 & Q382 & Q387 may not be fitting properly

plot(openness.grm,type=c("IIC"), main="Openess to Experience", xlab="Openess Score",ylab="Information",
            legend=TRUE, cx="topleft",ncol=1,cex=0.65,lwd=4, col = brewer.pal(n = 5, name = "PuRd"))

#information plot suggests questions Q382 and Q387 don't provide as much information in measuring trait

O_score.grm=ltm::factor.scores(openness.grm, d[,openness])
summary(O_score.grm$score.dat$z1)

hist(O_score.grm$score.dat$z1, xlab="Openess to Experience")

#simulation study
o.par=as.data.frame(coef(openness.grm))
o.par=o.par %>% dplyr::select(Dscrmn, everything())
theta=rnorm(10000,mean=0,sd=1)
sim.o=simIrt(theta,as.matrix(o.par),mod="grm")
sim.o.score=ltm::factor.scores(openness.grm, sim.o$resp)

plot(theta, sim.o.score$score.dat$z1)
#RMSE
sqrt(mean((theta-sim.o.score$score.dat$z1)^2))
#MEA
sum(abs(theta-sim.o.score$score.dat$z1))/length(theta)

##################################################################################
### Alternative fitting with Nominal Response Model - no ordinality assumption ###
##################################################################################

openness=c("Q340_new","Q347","Q359_new","Q382","Q387","Q392_new")
openness=c("Q340_new","Q347","Q359_new","Q382","Q392_new")
openness=c("Q340_new","Q359_new","Q382","Q387","Q392_new")

#fitting data with Nominal Response Model -- no ordinality assumption
o.model.nrm <- 'openness=Q340_new,Q347,Q359_new,Q382,Q387,Q392_new'
o.model.nrm <- 'openness=Q340_new,Q347,Q359_new,Q382,Q392_new'
o.model.nrm <- 'openness=Q340_new,Q359_new,Q382,Q387,Q392_new'

o.results.nrm <- mirt(data=d[,openness], model=o.model.nrm, itemtype="nominal", SE=TRUE, verbose=FALSE)
o.coef.nrm <- coef(o.results.nrm, IRTpars=TRUE, simplify=TRUE)
o.items.nrm <- as.data.frame(o.coef.nrm$items)
print(o.items.nrm)

O_score.nrm=mirt::fscores(o.results.nrm, method='MAP', response.pattern=d[,openness])
hist(O_score.nrm[,1])
#plot(N_score.nrm[,1], N_score.grm$score.dat$z1)

#simulation study
theta=rnorm(10000,mean=0,sd=1)
hist(theta)
sim.o.nrm.resp=response.nrm(o.coef.nrm$items[,1:5],o.coef.nrm$items[,6:10],theta)
#estimating #estimating neuroticism scores of simulated data
sim.o.score.nrm=mirt::fscores(o.results.nrm, method='MAP', response.pattern=sim.o.nrm.resp)
hist(sim.o.score.nrm[,1])
#RMSE
sqrt(mean((theta-sim.o.score.nrm[,1])^2))
#MAE
sum(abs(theta-sim.o.score.nrm[,1]))/length(theta)

###################################################
############### Conscientiousness #################
###################################################

conscientiousness=c("Q341","Q348","Q353_new","Q360_new","Q376_new","Q393","Q397_new")
conscientiousness=c("Q348","Q353_new","Q360_new","Q376_new","Q393","Q397_new")
conscientiousness=c("Q353_new","Q360_new","Q376_new","Q393","Q397_new")

conscientious.grm<-grm(d[,conscientiousness],constrained=F, IRT.param=T)
summary(conscientious.grm)
coef(conscientious.grm)

plot(conscientious.grm, lwd = 2, cex = 0.8,
     legend = TRUE, cx = "topright",
     xlab = "Conscientiousness", cex.main = 1,
     cex.lab = 1, cex.axis = 1)

#london&nyc: Q341 & Q348 may not be fitting properly

plot(conscientious.grm,type=c("IIC"), main="Conscientiousness", xlab="Conscientiousness Score",ylab="Information",
     legend=TRUE, cx="topleft",ncol=1,cex=0.65,lwd=4, col = brewer.pal(n = 5, name = "PuRd"))


C_score.grm=ltm::factor.scores(conscientious.grm, d[,conscientiousness])
summary(C_score.grm$score.dat$z1)

hist(C_score.grm$score.dat$z1, xlab="Conscientiousness")

#simulation study
theta=rnorm(10000,mean=0,sd=1)
c.par=as.data.frame(coef(conscientious.grm))
c.par=c.par %>% dplyr::select(Dscrmn, everything())
sim.c=simIrt(theta,as.matrix(c.par),mod="grm")
sim.c.score=ltm::factor.scores(conscientious.grm, sim.c$resp)

plot(theta, sim.c.score$score.dat$z1)
#RMSE
sqrt(mean((theta-sim.c.score$score.dat$z1)^2))
#MEA
sum(abs(theta-sim.c.score$score.dat$z1))/length(theta)

##################################################################################
### Alternative fitting with Nominal Response Model - no ordinality assumption ###
##################################################################################

conscientiousness=c("Q341","Q348","Q353_new","Q360_new","Q376_new","Q393","Q397_new")
conscientiousness=c("Q348","Q353_new","Q360_new","Q376_new","Q393","Q397_new")
conscientiousness=c("Q353_new","Q360_new","Q376_new","Q393","Q397_new")

#fitting data with Nominal Response Model -- no ordinality assumption
c.model.nrm <- 'conscientiousness=Q341,Q348,Q353_new,Q360_new,Q376_new,Q393,Q397_new'
c.model.nrm <- 'conscientiousness=Q348,Q353_new,Q360_new,Q376_new,Q393,Q397_new'
c.model.nrm <- 'conscientiousness=Q341,Q353_new,Q360_new,Q376_new,Q393,Q397_new'
c.model.nrm <- 'conscientiousness=Q353_new,Q360_new,Q376_new,Q393,Q397_new'

c.results.nrm <- mirt(data=d[,conscientiousness], model=c.model.nrm, itemtype="nominal", SE=TRUE, verbose=FALSE)
c.coef.nrm <- coef(c.results.nrm, IRTpars=TRUE, simplify=TRUE)
c.items.nrm <- as.data.frame(c.coef.nrm$items)
print(c.items.nrm)

#estimating neuroticism scores
C_score.nrm=mirt::fscores(c.results.nrm, method='MAP', response.pattern=d[,conscientiousness])
hist(C_score.nrm[,1])
#plot(N_score.nrm[,1], N_score.grm$score.dat$z1)

#simulation study
theta=rnorm(10000,mean=0,sd=1)
sim.c.nrm.resp=response.nrm(c.coef.nrm$items[,1:5],c.coef.nrm$items[,6:10],theta)
#estimating #estimating neuroticism scores of simulated data
sim.c.score.nrm=mirt::fscores(c.results.nrm, method='MAP', response.pattern=sim.c.nrm.resp)
hist(sim.c.score.nrm[,1])
#RMSE
sqrt(mean((theta-sim.c.score.nrm[,1])^2))
#MAE
sum(abs(theta-sim.c.score.nrm[,1]))/length(theta)

###################################################
################# Extraversion ####################
###################################################

extraversion=c("Q350_new","Q365","Q378","Q384","Q389_new","Q398")
extraversion=c("Q365","Q378","Q384","Q389_new","Q398") # best fitting
extraversion=c("Q365","Q378","Q384","Q398") 

extraversion.grm<-grm(d[,extraversion],constrained=F, IRT.param=T)
summary(extraversion.grm)
coef(extraversion.grm)

plot(extraversion.grm, lwd = 2, cex = 0.8,
     legend = TRUE, cx = "topright",
     xlab = "Extraversion", cex.main = 1,
     cex.lab = 1, cex.axis = 1)
#london&nyc: Q350 may not be fitting data properly

plot(extraversion.grm,type=c("IIC"), main="Extraversion", xlab="Extraversion Score",ylab="Information",
     legend=TRUE, cx="topleft",ncol=1,cex=0.65,lwd=4, col = brewer.pal(n = 5, name = "PuRd"))


E_score.grm=ltm::factor.scores(extraversion.grm, d[,extraversion])
summary(E_score.grm$score.dat$z1)

hist(E_score.grm$score.dat$z1, xlab="Extraversion")

#simulation study
theta=rnorm(10000,mean=0,sd=1)
e.par=as.data.frame(coef(extraversion.grm))
e.par=e.par %>% dplyr::select(Dscrmn, everything())

sim.e=simIrt(theta,as.matrix(e.par),mod="grm")
sim.e.score=ltm::factor.scores(extraversion.grm, sim.e$resp)

plot(theta, sim.e.score$score.dat$z1)
#RMSE
sqrt(mean((theta-sim.e.score$score.dat$z1)^2))
#MAE
sum(abs(theta-sim.e.score$score.dat$z1))/length(theta)

##################################################################################
### Alternative fitting with Nominal Response Model - no ordinality assumption ###
##################################################################################

extraversion=c("Q350_new","Q365","Q378","Q384","Q389_new","Q398")
extraversion=c("Q365","Q378","Q384","Q389_new","Q398") # best fitting
extraversion=c("Q365","Q378","Q384","Q398") 

#fitting data with Nominal Response Model -- no ordinality assumption
e.model.nrm <- 'extraversion=Q350_new,Q365,Q378,Q384,Q389_new,Q398'
e.model.nrm <- 'extraversion=Q365,Q378,Q384,Q389_new,Q398'
e.model.nrm <- 'extraversion=Q365,Q378,Q384,Q398'

e.results.nrm <- mirt(data=d[,extraversion], model=e.model.nrm, itemtype="nominal", SE=TRUE, verbose=FALSE)
e.coef.nrm <- coef(e.results.nrm, IRTpars=TRUE, simplify=TRUE)
e.items.nrm <- as.data.frame(e.coef.nrm$items)
print(e.items.nrm)

#estimating neuroticism scores
E_score.nrm=mirt::fscores(e.results.nrm, method='MAP', response.pattern=d[,extraversion])
hist(E_score.nrm[,1])
#plot(N_score.nrm[,1], N_score.grm$score.dat$z1)

#simulation study
theta=rnorm(10000,mean=0,sd=1)
sim.e.nrm.resp=response.nrm(e.coef.nrm$items[,1:5],e.coef.nrm$items[,6:10],theta)
#estimating #estimating neuroticism scores of simulated data
sim.e.score.nrm=mirt::fscores(e.results.nrm, method='MAP', response.pattern=sim.e.nrm.resp)
hist(sim.e.score.nrm[,1])
#RMSE
sqrt(mean((theta-sim.e.score.nrm[,1])^2))
#MAE
sum(abs(theta-sim.e.score.nrm[,1]))/length(theta)


#######################################################
################## Agreeableness ######################
#######################################################

agreeableness=c("Q349_new","Q355_new","Q361_new","Q377","Q383","Q388","Q394")
agreeableness=c("Q349_new","Q355_new","Q361_new","Q383","Q388","Q394")
agreeableness=c("Q349_new","Q355_new","Q361_new","Q377","Q388","Q394")
agreeableness=c("Q349_new","Q355_new","Q361_new","Q377","Q394")
agreeableness=c("Q349_new","Q355_new","Q361_new","Q377")

agreeableness.grm<-grm(d[,agreeableness],constrained=F, IRT.param=T)
summary(agreeableness.grm)
coef(agreeableness.grm)

plot(agreeableness.grm, lwd = 2, cex = 0.8,
     legend = TRUE, cx = "topright",
     xlab = "Agreeableness", cex.main = 1,
     cex.lab = 1, cex.axis = 1)
#london: Q383 & Q388 & Q394 may not be fitting properly

plot(agreeableness.grm,type=c("IIC"), main="Agreeableness", xlab="Agreeableness Score",ylab="Information",
     legend=TRUE, cx="topleft",ncol=1,cex=0.65,lwd=4, col = brewer.pal(n = 5, name = "PuRd"))

A_score.grm=ltm::factor.scores(agreeableness.grm, d[,agreeableness])
summary(A_score.grm$score.dat$z1)

hist(A_score.grm$score.dat$z1, xlab="Agreeableness")

#simulation study
theta=rnorm(10000,mean=0,sd=1)
a.par=as.data.frame(coef(agreeableness.grm))
a.par=a.par %>% dplyr::select(Dscrmn, everything())

sim.a=simIrt(theta,as.matrix(a.par),mod="grm")
sim.a.score=ltm::factor.scores(agreeableness.grm, sim.a$resp)

plot(theta, sim.n.score$score.dat$z1)
#RMSE
sqrt(mean((theta-sim.a.score$score.dat$z1)^2))
#MEA
sum(abs(theta-sim.a.score$score.dat$z1))/length(theta)

##################################################################################
### Alternative fitting with Nominal Response Model - no ordinality assumption ###
##################################################################################

#context: issue with replicating scores for NYC data
agreeableness=c("Q349_new","Q355_new","Q361_new","Q377","Q383","Q388","Q394")
agreeableness=c("Q349_new","Q355_new","Q361_new","Q377","Q388","Q394")
agreeableness=c("Q349_new","Q355_new","Q361_new","Q377","Q394")
agreeableness=c("Q349_new","Q355_new","Q361_new","Q377")

#fitting data with Nominal Response Model -- no ordinality assumption
a.model.nrm <- 'agreeableness=Q349_new,Q355_new,Q361_new,Q377,Q383,Q388,Q394'
a.model.nrm <- 'agreeableness=Q349_new,Q355_new,Q361_new,Q377,Q388,Q394'
a.model.nrm <- 'agreeableness=Q349_new,Q355_new,Q361_new,Q377,Q394'

a.results.nrm <- mirt(data=d[,agreeableness], model=a.model.nrm, itemtype="nominal", SE=TRUE, verbose=FALSE)
a.coef.nrm <- coef(a.results.nrm, IRTpars=TRUE, simplify=TRUE)
a.items.nrm <- as.data.frame(a.coef.nrm$items)
print(a.items.nrm)

#estimating neuroticism scores
A_score.nrm=mirt::fscores(a.results.nrm, method='MAP', response.pattern=d[,agreeableness])
hist(A_score.nrm[,1])
#plot(N_score.nrm[,1], N_score.grm$score.dat$z1)

#simulation study
theta=rnorm(10000,mean=0,sd=1)
sim.a.nrm.resp=response.nrm(a.coef.nrm$items[,1:5],a.coef.nrm$items[,6:10],theta)
#estimating #estimating neuroticism scores of simulated data
sim.a.score.nrm=mirt::fscores(a.results.nrm, method='MAP', response.pattern=sim.a.nrm.resp)
hist(sim.a.score.nrm[,1])
#RMSE
sqrt(mean((theta-sim.a.score.nrm[,1])^2))
#MAE
sum(abs(theta-sim.a.score.nrm[,1]))/length(theta)

###########################################################
############## Neuroticism/Emotionality ###################
###########################################################

neuroticism=c("Q351","Q366","Q379_new","Q385_new","Q390","Q395_new")
neuroticism=c("Q351","Q379_new","Q385_new","Q390","Q395_new")
neuroticism=c("Q366","Q379_new","Q385_new","Q390","Q395_new") #second fit
neuroticism=c("Q351","Q366","Q379_new","Q385_new","Q395_new")

neuroticism.grm<-grm(d[,neuroticism],constrained=F, IRT.param=T)
summary(neuroticism.grm)
coef(neuroticism.grm)

plot(neuroticism.grm,type=c("ICC"), xlab="Neuroticism")
#nyc: Q351 may not be fitting properly
#london: Q351 & Q366 & Q390 may not be fitting properly

plot(neuroticism.grm,type=c("IIC"), main="Neuroticism", xlab="Neuroticism Score",ylab="Information",
     legend=TRUE, cx="topleft",ncol=1,cex=0.65,lwd=4, col = brewer.pal(n = 5, name = "PuRd"))

N_score.grm=ltm::factor.scores(neuroticism.grm, d[,neuroticism])
summary(N_score.grm$score.dat$z1)

hist(N_score.grm$score.dat$z1, xlab="Neuroticism")

#simulation study
theta=rnorm(10000,mean=0,sd=1)
n.par=as.data.frame(coef(neuroticism.grm))
n.par=n.par %>% dplyr::select(Dscrmn, everything())
sim.n=simIrt(theta,as.matrix(n.par),mod="grm")
sim.n.score=ltm::factor.scores(neuroticism.grm, sim.n$resp)

plot(theta, sim.n.score$score.dat$z1)
#RMSE
sqrt(mean((theta-sim.n.score$score.dat$z1)^2))
#MEA
sum(abs(theta-sim.n.score$score.dat$z1))/length(theta)

##################################################################
### Addressing Graded Response Model scoring accuracy concerns ###
##################################################################

#context: issue with replicating scores for NYC data
neuroticism=c("Q351","Q366","Q379_new","Q385_new","Q390","Q395_new")
neuroticism=c("Q366","Q379_new","Q385_new","Q390","Q395_new") #best fitting
neuroticism=c("Q366","Q379_new","Q385_new","Q395_new")

#fitting data with Nominal Response Model -- no ordinality assumption
n.model.nrm <- 'neuroticism=Q351,Q366,Q379_new,Q390,Q385_new,Q395_new'
n.model.nrm <- 'neuroticism=Q366,Q379_new,Q390,Q385_new,Q395_new'
n.model.nrm <- 'neuroticism=Q366,Q379_new,Q385_new,Q395_new'

n.results.nrm <- mirt(data=d[,neuroticism], model=n.model.nrm, itemtype="nominal", SE=TRUE, verbose=FALSE)
n.coef.nrm <- coef(n.results.nrm, IRTpars=TRUE, simplify=TRUE)
n.items.nrm <- as.data.frame(n.coef.nrm$items)
print(n.items.nrm)

#estimating neuroticism scores
N_score.nrm=mirt::fscores(n.results.nrm, method='MAP', response.pattern=d[,neuroticism])
hist(N_score.nrm[,1])
#plot(N_score.nrm[,1], N_score.grm$score.dat$z1)

#simulation study
theta=rnorm(10000,mean=0,sd=1)
sim.n.nrm.resp=response.nrm(n.coef.nrm$items[,1:5],n.coef.nrm$items[,6:10],theta)
#estimating #estimating neuroticism scores of simulated data
sim.n.score.nrm=mirt::fscores(n.results.nrm, method='MAP', response.pattern=sim.n.nrm.resp)
hist(sim.n.score.nrm[,1])
#RMSE
sqrt(mean((theta-sim.n.score.nrm[,1])^2))
#MAE
sum(abs(theta-sim.n.score.nrm[,1]))/length(theta)


#takeaway1: some variation in the magnitude of errors: RMSE (outlier skewing) > MAE (all observations equally weighted)
#takeaway2: average difference between predicted and observed neuroticism is 0.4424

#######################################################
################# Honesty/Humility ####################
#######################################################

honesty=c("Q358","Q367_new","Q373_new","Q381","Q386_new","Q391_new","Q396")
honesty=c("Q358","Q367_new","Q373_new","Q386_new","Q391_new","Q396")
honesty=c("Q358","Q367_new","Q373_new","Q386_new","Q391_new")

honesty.grm<-grm(d[,honesty],constrained=F, IRT.param=T)
summary(honesty.grm)
coef(honesty.grm)

plot(honesty.grm,type=c("ICC"), xlab="Honesty")
#london: Q381 may not be fitting properly

plot(honesty.grm,type=c("IIC"), main="Honesty", xlab="Honesty Score",ylab="Information",
     legend=TRUE, cx="topleft",ncol=1,cex=0.65,lwd=4, col = brewer.pal(n = 5, name = "PuRd"))

H_score.grm=ltm::factor.scores(honesty.grm, d[,honesty])
summary(H_score.grm$score.dat$z1)

hist(H_score.grm$score.dat$z1, xlab="Honesty")

#simulation study
theta=rnorm(10000,mean=0,sd=1)
h.par=as.data.frame(coef(honesty.grm))
h.par=h.par %>% dplyr::select(Dscrmn, everything())
sim.h=simIrt(theta,as.matrix(h.par),mod="grm")
sim.h.score=ltm::factor.scores(honesty.grm, sim.h$resp)

plot(theta, sim.h.score$score.dat$z1)
#RMSE
sqrt(mean((theta-sim.h.score$score.dat$z1)^2))
#MEA
sum(abs(theta-sim.h.score$score.dat$z1))/length(theta)

##################################################################
### Addressing Graded Response Model scoring accuracy concerns ###
##################################################################

#context: issue with replicating scores for NYC data
honesty=c("Q358","Q367_new","Q373_new","Q381","Q386_new","Q391_new","Q396")
honesty=c("Q358","Q367_new","Q373_new","Q386_new","Q391_new","Q396")
honesty=c("Q358","Q367_new","Q373_new","Q386_new","Q391_new")

#fitting data with Nominal Response Model -- no ordinality assumption
h.model.nrm <-'honesty=Q358,Q367_new,Q373_new,Q381,Q386_new,Q391_new,Q396'
h.model.nrm <- 'honesty=Q358,Q367_new,Q373_new,Q386_new,Q391_new,Q396'
h.model.nrm <- 'honesty=Q358,Q367_new,Q373_new,Q386_new,Q391_new'

h.results.nrm <- mirt(data=d[,honesty], model=h.model.nrm, itemtype="nominal", SE=TRUE, verbose=FALSE)
h.coef.nrm <- coef(h.results.nrm, IRTpars=TRUE, simplify=TRUE)
h.items.nrm <- as.data.frame(h.coef.nrm$items)
print(h.items.nrm)

#estimating neuroticism scores
H_score.nrm=mirt::fscores(h.results.nrm, method='MAP', response.pattern=d[,honesty])
hist(H_score.nrm[,1])
#plot(N_score.nrm[,1], N_score.grm$score.dat$z1)

#simulation study
theta=rnorm(10000,mean=0,sd=1)
sim.h.nrm.resp=response.nrm(h.coef.nrm$items[,1:5],h.coef.nrm$items[,6:10],theta)
#estimating #estimating neuroticism scores of simulated data
sim.h.score.nrm=mirt::fscores(h.results.nrm, method='MAP', response.pattern=sim.h.nrm.resp)
hist(sim.h.score.nrm[,1])
#RMSE
sqrt(mean((theta-sim.h.score.nrm[,1])^2))
#MEA
sum(abs(theta-sim.h.score.nrm[,1]))/length(theta)

##########################################################
############ Combining all Personality Scores ############
##########################################################

#london
final=cbind(O_score.nrm[,1],C_score.grm$score.dat$z1,E_score.grm$score.dat$z1,
            A_score.grm$score.dat$z1,N_score.grm$score.dat$z1,H_score.grm$score.dat$z1)

#nyc
final=cbind(O_score.nrm[,1],C_score.nrm[,1],E_score.grm$score.dat$z1,
            A_score.nrm[,1],N_score.nrm[,1],H_score.nrm[,1])

#la
final=cbind(O_score.nrm[,1],C_score.grm$score.dat$z1,E_score.grm$score.dat$z1,
            A_score.grm$score.dat$z1,N_score.grm$score.dat$z1,H_score.grm$score.dat$z1)

colnames(final)=c("Openness","Conscientiousness","Extraversion","Agreeableness","Neuroticism","Honesty")

x=cor(final)
write.csv(x, "~/Desktop/x.csv")

nyc_final=final
cor(nyc_final)

london_final=final
cor(london_final)

la_final=final

#################################################################
############### Final Personality Scores Saved ##################
#################################################################

nyc_final=cbind(nyc$ResponseId, nyc_final)
nyc_final=as.data.frame(nyc_final)
names(nyc_final)[1]="ResponseId"

london_final=cbind(london$ResponseId, london_final)
london_final=as.data.frame(london_final)
names(london_final)[1]="ResponseId"

la_final=cbind(la$ResponseId,la_final)
la_final=as.data.frame(la_final)
names(la_final)[1]="ResponseId"

write.csv(nyc_final, "~/Desktop/nyc.final.csv")
write.csv(london_final, "~/Desktop/london.final.csv")
write.csv(la_final, "~/Desktop/la.final.csv")

######################################################################
################## Demographics x Personality ########################
######################################################################

london.final = read.csv("~/Desktop/Project - Local Personality /Final Scores/london.final.csv")
london.final = london.final[,-1]
cor(london.final[,2:7])

nyc.final = read.csv("~/Desktop/Project - Local Personality /Final Scores/nyc.final.csv")
nyc.final = nyc.final[,-1]
cor(nyc.final[,2:7])

#london
london = subset(local, local$city=="London")
london = merge(london, london.final, by="ResponseId")

#nyc
nyc = subset(local, local$city=="NYC")
nyc = merge(nyc, nyc.final, by="ResponseId")

#la
la = subset(local, local$city=="LA")
la = merge(la, la_final, by="ResponseId")

#concert attendance
table(london$Q340_1)
table(nyc$Q7_1)

x=aggregate(london[,3039:3044],list(london$Q340_1), FUN=mean)
x=aggregate(nyc[,3039:3044],list(nyc$Q7_1), FUN=mean)

la[,1507:1512]=sapply(la[,1507:1512],as.numeric)
x=aggregate(la[,1507:1512],list(la$Q7_1), FUN=mean)

#some grouping
london$concerts=with(london, ifelse(london$Q340_1=="Never","Once a year or never",
                                    ifelse(london$Q340_1=="Once a year","Once a year or never",
                                           "2+ per year")))
table(london$concerts, london$Q340_1)

nyc$concerts=with(nyc, ifelse(nyc$Q7_1=="Never","Once a year or never",
                                    ifelse(nyc$Q7_1=="Once a year","Once a year or never",
                                           "2+ per year")))
table(nyc$concerts, nyc$Q7_1)

x=aggregate(london[,3039:3044],list(london$concerts), FUN=mean)
x
x=aggregate(nyc[,3039:3044],list(nyc$concerts), FUN=mean)
x
write.csv(x, "~/Desktop/x.csv")

##########################################################################
############# Initial Data Analysis and Hypothesis Testing ###############
##########################################################################

#########################################################
############# MANOVA for select questions ###############
#########################################################

#Q17: When thinking of live music shows/concerts, which is the most appealing description to you personally?
#Select one option for most appealing and one option for least appealing from the list
#Chance to party with my friends | Opportunity to meet new people who love same music |Concert/show by one of my favorite artists
#Opportunity to experience a unique concept | Opportunity to relax and chill | Experienc ewith many musical artists
#Luxury music experience

Value_Props_Music_Concert = local[,c("city","Q17_1","Q17_2","Q17_3","Q17_4","Q17_5","Q17_6","Q17_7")]
#removing missing numbers
Value_Props_Music_Concert = Value_Props_Music_Concert[rowSums(is.na(Value_Props_Music_Concert[,2:8])) != ncol(Value_Props_Music_Concert[,2:8]), ] # Apply is.na function

#recoding answers: Least Appealing = -1, Most Appealing = 1, NA=0
Value_Props_Music_Concert[Value_Props_Music_Concert=="Least Appealing"]=-1
Value_Props_Music_Concert[Value_Props_Music_Concert=="Most Appealing"]=1
Value_Props_Music_Concert[is.na(Value_Props_Music_Concert)]=0

Value_Props_Music_Concert[,2:8] = sapply(Value_Props_Music_Concert[,2:8], as.numeric)

x=aggregate(Value_Props_Music_Concert[,2:8],list(Value_Props_Music_Concert$city),FUN=mean)
write.csv(x, "~/Desktop/x.csv")

dependent_vars = Value_Props_Music_Concert[,c("Q17_1","Q17_2","Q17_3","Q17_4","Q17_5","Q17_6","Q17_7")]
dependent_vars = sapply(dependent_vars, as.numeric)
independent_var = Value_Props_Music_Concert$city

manova_Q17 = manova(dependent_vars ~ independent_var, data=Value_Props_Music_Concert)
summary(manova_Q17, tol=0) #global difference, sparsity of data presenting a bit of a problem (tol=0)
summary.aov(manova_Q17) #2, 3 & 7 only questions showing differences across cities

########################
#### Post Hoc Tests ####
########################

#Bonferroni Correction: p-value / # of tests

#For 3 individual ANOVAs below, p-value threshold is not 0.05 but 0.017

#individual ANOVAs
anova1=aov(Value_Props_Music_Concert$Q17_2 ~ as.factor(independent_var), data=Value_Props_Music_Concert)
summary(anova1)
TukeyHSD(anova1) #only significant difference is LA - NYC

#individual ANOVAs
anova2=aov(Value_Props_Music_Concert$Q17_3 ~ as.factor(independent_var), data=Value_Props_Music_Concert)
summary(anova2)
TukeyHSD(anova2) #significant differences between NYC with both LA and London

######################################################
########## Chi-Square Test for Independence ##########
######################################################

#Given sparsity of MANOVA data, assumptions possibly not being met
#one being rank deficiency,
#Chi-Square Test for Independence used to "double-check" MANOVA results

#Q17_2
x=chisq.test(table(Value_Props_Music_Concert$city, 
                   Value_Props_Music_Concert$Q17_5))
diff=x$observed-x$expected             
write.csv(diff, "~/Desktop/x.csv") 
#Q17_3
x=chisq.test(table(Value_Props_Music_Concert$city, 
                 Value_Props_Music_Concert$Q17_3))
diff=x$observed-x$expected   
write.csv(diff, "~/Desktop/x.csv") 
#Q17_7
#Q19: Of the following feelings which do you typically experience at local live music shows/concerts?
#Please select all that apply

Feelz_Concert = local[,c("city","Q19")]
Feelz_Concert = na.omit(Feelz_Concert)
#finding all unique entries for Q19
y=strsplit(Feelz_Concert$Q19, ",")
unique(unlist(y, use.names = FALSE))

Feelz_Concert$Learning=ifelse(grepl("Learning", Feelz_Concert$Q19),1,0)
Feelz_Concert$Relaxating=ifelse(grepl("Relaxating", Feelz_Concert$Q19),1,0)
Feelz_Concert$Healing_SelfCare=ifelse(grepl("Healing + Self-Care", Feelz_Concert$Q19),1,0)
Feelz_Concert$Celebrating=ifelse(grepl("Celebrating", Feelz_Concert$Q19),1,0)
Feelz_Concert$Achievement=ifelse(grepl("Achievement", Feelz_Concert$Q19),1,0)
Feelz_Concert$Discovery=ifelse(grepl("Discovery", Feelz_Concert$Q19),1,0)
Feelz_Concert$Adventure=ifelse(grepl("Adventure", Feelz_Concert$Q19),1,0)
Feelz_Concert$Connecting_Reconnecting=ifelse(grepl("Connecting/Reconnecting", Feelz_Concert$Q19),1,0)
Feelz_Concert$Bonding=ifelse(grepl("Bonding", Feelz_Concert$Q19),1,0)
Feelz_Concert$Release=ifelse(grepl("Release", Feelz_Concert$Q19),1,0)
Feelz_Concert$Rejuvenating=ifelse(grepl("Rejuvenating", Feelz_Concert$Q19),1,0)
Feelz_Concert$Exploration=ifelse(grepl("Exploration", Feelz_Concert$Q19),1,0)
Feelz_Concert$None_of_the_above=ifelse(grepl("None of the above", Feelz_Concert$Q19),1,0)

x=aggregate(Feelz_Concert[,3:15],list(Feelz_Concert$city),FUN=mean)
x=t(x)
write.csv(x, "~/Desktop/x.csv")

#average total feelz by city
Feelz_Concert$total_feelz=rowSums(Feelz_Concert[,3:14])
t=Feelz_Concert
t=na.omit(t)
aggregate(Feelz_Concert$total_feelz, list(Feelz_Concert$city), FUN=mean)
table(Feelz_Concert$None_of_the_above, Feelz_Concert$city)

#correlation matrices
la_feelz=subset(Feelz_Concert, Feelz_Concert$city=="LA")
x=cor(la_feelz[,3:16])
write.csv(x, "~/Desktop/x.csv")

ny_feelz=subset(Feelz_Concert, Feelz_Concert$city=="NYC")
x=cor(ny_feelz[,3:16])
write.csv(x, "~/Desktop/x.csv")

london_feelz=subset(Feelz_Concert, Feelz_Concert$city=="London")
x=cor(london_feelz[,3:16])
write.csv(x, "~/Desktop/x.csv")

#MANOVA
dependent_vars = Feelz_Concert[,c("Learning","Relaxating","Healing_SelfCare","Celebrating","Achievement","Discovery",              
                                  "Adventure","Connecting_Reconnecting","Bonding","Release","Rejuvenating","Exploration",
                                  "None_of_the_above")]
dependent_vars = sapply(dependent_vars, as.numeric)
independent_var = Feelz_Concert$city

manova_Q19 = manova(dependent_vars ~ independent_var, data=Feelz_Concert)
summary(manova_Q19,tol=0) #global difference, sparsity of data presenting a bit of a problem (tol=0)
summary.aov(manova_Q19) #2, 3 & 7 only questions showing differences across cities

########################
#### Post Hoc Tests ####
########################

#Bonferroni Correction: p-value / # of tests

#For 3 individual ANOVAs below, p-value threshold is not 0.05 but 0.017

#individual ANOVAs
anova1=aov(Feelz_Concert$Rejuvenating ~ as.factor(independent_var), data=Feelz_Concert)
summary(anova1)
TukeyHSD(anova1)


######################################################
########## Chi-Square Test for Independence ##########
######################################################

#Given sparsity of MANOVA data, assumptions possibly not being met
#one being rank deficiency,
#Chi-Square Test for Independence used to "double-check" MANOVA results

#Q19
x=chisq.test(table(Feelz_Concert$city, 
                   Feelz_Concert$Rejuvenating))
x
diff=x$observed-x$expected             
write.csv(diff, "~/Desktop/x.csv") 


#Q20: Which of the following elements are the most and least important
#factors for local live music shows/concerts experiences?

Top3_Bottom3_Concerts = local[,c("city","Q20_0_GROUP","Q20_1_GROUP")]
Top3_Bottom3_Concerts = na.omit(Top3_Bottom3_Concerts)
#finding all unique entries for Q19
y=strsplit(Top3_Bottom3_Concerts$Q20_1_GROUP, ",")
unique(unlist(y, use.names = FALSE))

#####################################
############## Top 3 ################
#####################################

Top3_Bottom3_Concerts$top_venue=ifelse(grepl("venue", Top3_Bottom3_Concerts$Q20_0_GROUP),1,0)
Top3_Bottom3_Concerts$top_dates=ifelse(grepl("dates", Top3_Bottom3_Concerts$Q20_0_GROUP),1,0)
Top3_Bottom3_Concerts$top_community=ifelse(grepl("community", Top3_Bottom3_Concerts$Q20_0_GROUP),1,0)
Top3_Bottom3_Concerts$top_price=ifelse(grepl("price", Top3_Bottom3_Concerts$Q20_0_GROUP),1,0)
Top3_Bottom3_Concerts$top_lineup=ifelse(grepl("lineup", Top3_Bottom3_Concerts$Q20_0_GROUP),1,0)
Top3_Bottom3_Concerts$top_artist_up_coming=ifelse(grepl("coming", Top3_Bottom3_Concerts$Q20_0_GROUP),1,0)
Top3_Bottom3_Concerts$top_intimate=ifelse(grepl("intimate", Top3_Bottom3_Concerts$Q20_0_GROUP),1,0)
Top3_Bottom3_Concerts$top_headliner=ifelse(grepl("headliner", Top3_Bottom3_Concerts$Q20_0_GROUP),1,0)
Top3_Bottom3_Concerts$top_crowd=ifelse(grepl("crowd", Top3_Bottom3_Concerts$Q20_0_GROUP),1,0)
Top3_Bottom3_Concerts$top_seen_before=ifelse(grepl("before", Top3_Bottom3_Concerts$Q20_0_GROUP),1,0)
Top3_Bottom3_Concerts$top_never_seen=ifelse(grepl("never", Top3_Bottom3_Concerts$Q20_0_GROUP),1,0)
Top3_Bottom3_Concerts$top_popular=ifelse(grepl("popular", Top3_Bottom3_Concerts$Q20_0_GROUP),1,0)
Top3_Bottom3_Concerts$top_easy_get_to=ifelse(grepl("easy", Top3_Bottom3_Concerts$Q20_0_GROUP),1,0)
Top3_Bottom3_Concerts$top_nonmusic=ifelse(grepl("non-music", Top3_Bottom3_Concerts$Q20_0_GROUP),1,0)
Top3_Bottom3_Concerts$top_artist_local=ifelse(grepl("local", Top3_Bottom3_Concerts$Q20_0_GROUP),1,0)
Top3_Bottom3_Concerts$top_variety_lineup=ifelse(grepl("variety", Top3_Bottom3_Concerts$Q20_0_GROUP),1,0)
Top3_Bottom3_Concerts$top_friends=ifelse(grepl("friends", Top3_Bottom3_Concerts$Q20_0_GROUP),1,0)
Top3_Bottom3_Concerts$top_unique=ifelse(grepl("unique", Top3_Bottom3_Concerts$Q20_0_GROUP),1,0)


x=aggregate(Top3_Bottom3_Concerts[,4:21],list(Top3_Bottom3_Concerts$city),FUN=mean)
x=t(x)
write.csv(x, "~/Desktop/x.csv")

dependent_vars = Top3_Bottom3_Concerts[,c("top_venue","top_dates","top_community","top_price","top_lineup","top_artist_up_coming",
                                  "top_intimate","top_headliner","top_crowd","top_seen_before","top_never_seen","top_popular",         
                                  "top_easy_get_to","top_nonmusic","top_artist_local","top_variety_lineup","top_friends","top_unique")]
dependent_vars = sapply(dependent_vars, as.numeric)
independent_var = Top3_Bottom3_Concerts$city

manova_Q20 = manova(dependent_vars ~ independent_var, data=Top3_Bottom3_Concerts)
summary(manova_Q20) #if sparsity of data presenting a bit of a problem (tol=0)
summary.aov(manova_Q20)

########################
#### Post Hoc Tests ####
########################

#Bonferroni Correction: p-value / # of tests

#For 3 individual ANOVAs below, p-value threshold is not 0.05 but 0.017

#individual ANOVAs
anova1=aov(Top3_Bottom3_Concerts$top_unique ~ as.factor(independent_var), data=Top3_Bottom3_Concerts)
summary(anova1)
TukeyHSD(anova1)


######################################################
########## Chi-Square Test for Independence ##########
######################################################

#Given sparsity of MANOVA data, assumptions possibly not being met
#one being rank deficiency,
#Chi-Square Test for Independence used to "double-check" MANOVA results

#Q20
x=chisq.test(table(Top3_Bottom3_Concerts$city, 
                   Top3_Bottom3_Concerts$top_unique))
x
diff=x$observed-x$expected             
write.csv(diff, "~/Desktop/x.csv") 

##################################
########### Bottom 3 #############
##################################

Top3_Bottom3_Concerts = local[,c("city","Q20_0_GROUP","Q20_1_GROUP")]
Top3_Bottom3_Concerts = na.omit(Top3_Bottom3_Concerts)
#finding all unique entries for Q19
y=strsplit(Top3_Bottom3_Concerts$Q20_1_GROUP, ",")
unique(unlist(y, use.names = FALSE))

Top3_Bottom3_Concerts$bottom_venue=ifelse(grepl("venue", Top3_Bottom3_Concerts$Q20_1_GROUP),1,0)
Top3_Bottom3_Concerts$bottom_dates=ifelse(grepl("dates", Top3_Bottom3_Concerts$Q20_1_GROUP),1,0)
Top3_Bottom3_Concerts$bottom_community=ifelse(grepl("community", Top3_Bottom3_Concerts$Q20_1_GROUP),1,0)
Top3_Bottom3_Concerts$bottom_price=ifelse(grepl("price", Top3_Bottom3_Concerts$Q20_1_GROUP),1,0)
Top3_Bottom3_Concerts$bottom_lineup=ifelse(grepl("lineup", Top3_Bottom3_Concerts$Q20_1_GROUP),1,0)
Top3_Bottom3_Concerts$bottom_artist_up_coming=ifelse(grepl("coming", Top3_Bottom3_Concerts$Q20_1_GROUP),1,0)
Top3_Bottom3_Concerts$bottom_intimate=ifelse(grepl("intimate", Top3_Bottom3_Concerts$Q20_1_GROUP),1,0)
Top3_Bottom3_Concerts$bottom_headliner=ifelse(grepl("headliner", Top3_Bottom3_Concerts$Q20_1_GROUP),1,0)
Top3_Bottom3_Concerts$bottom_crowd=ifelse(grepl("crowd", Top3_Bottom3_Concerts$Q20_1_GROUP),1,0)
Top3_Bottom3_Concerts$bottom_seen_before=ifelse(grepl("before", Top3_Bottom3_Concerts$Q20_1_GROUP),1,0)
Top3_Bottom3_Concerts$bottom_never_seen=ifelse(grepl("never", Top3_Bottom3_Concerts$Q20_1_GROUP),1,0)
Top3_Bottom3_Concerts$bottom_popular=ifelse(grepl("popular", Top3_Bottom3_Concerts$Q20_1_GROUP),1,0)
Top3_Bottom3_Concerts$bottom_easy_get_to=ifelse(grepl("easy", Top3_Bottom3_Concerts$Q20_1_GROUP),1,0)
Top3_Bottom3_Concerts$bottom_nonmusic=ifelse(grepl("non-music", Top3_Bottom3_Concerts$Q20_1_GROUP),1,0)
Top3_Bottom3_Concerts$bottom_artist_local=ifelse(grepl("local", Top3_Bottom3_Concerts$Q20_1_GROUP),1,0)
Top3_Bottom3_Concerts$bottom_variety_lineup=ifelse(grepl("variety", Top3_Bottom3_Concerts$Q20_1_GROUP),1,0)
Top3_Bottom3_Concerts$bottom_friends=ifelse(grepl("friends", Top3_Bottom3_Concerts$Q20_1_GROUP),1,0)
Top3_Bottom3_Concerts$bottom_unique=ifelse(grepl("unique", Top3_Bottom3_Concerts$Q20_1_GROUP),1,0)


x=aggregate(Top3_Bottom3_Concerts[,22:39],list(Top3_Bottom3_Concerts$city),FUN=mean)
x=t(x)
write.csv(x, "~/Desktop/x.csv")

dependent_vars = Top3_Bottom3_Concerts[,c("bottom_venue","bottom_dates","bottom_community","bottom_price","bottom_lineup","bottom_artist_up_coming",
                                          "bottom_intimate","bottom_headliner","bottom_crowd","bottom_seen_before","bottom_never_seen","bottom_popular",         
                                          "bottom_easy_get_to","bottom_nonmusic","bottom_artist_local","bottom_variety_lineup","bottom_friends","bottom_unique")]
dependent_vars = sapply(dependent_vars, as.numeric)
independent_var = Top3_Bottom3_Concerts$city

manova_Q20 = manova(dependent_vars ~ independent_var, data=Top3_Bottom3_Concerts)
summary(manova_Q20) #if sparsity of data presenting a bit of a problem (tol=0)
summary.aov(manova_Q20)

########################
#### Post Hoc Tests ####
########################

#Bonferroni Correction: p-value / # of tests

#For 3 individual ANOVAs below, p-value threshold is not 0.05 but 0.017

#individual ANOVAs
anova1=aov(Top3_Bottom3_Concerts$bottom_artist_local ~ as.factor(independent_var), data=Top3_Bottom3_Concerts)
summary(anova1)
TukeyHSD(anova1)

######################################################
########## Chi-Square Test for Independence ##########
######################################################

#Given sparsity of MANOVA data, assumptions possibly not being met
#one being rank deficiency,
#Chi-Square Test for Independence used to "double-check" MANOVA results

#Q20
x=chisq.test(table(Top3_Bottom3_Concerts$city, 
                   Top3_Bottom3_Concerts$bottom_price))
x
diff=x$observed-x$expected             
write.csv(diff, "~/Desktop/x.csv") 

#Q54: Once hearing about the experience, how long do you need to purchase a ticket

Time_Purchase_Concerts = local[,c("city","Q54")]
Time_Purchase_Concerts = na.omit(Time_Purchase_Concerts)
#finding all unique entries for Q19
y=strsplit(Time_Purchase_Concerts$Q54, ",")
unique(unlist(y, use.names = FALSE))

Time_Purchase_Concerts$few_weeks=ifelse(Time_Purchase_Concerts$Q54=="A few weeks",1,0)
Time_Purchase_Concerts$right_experience_nonfactor=ifelse(Time_Purchase_Concerts$Q54=="For the right experience, time isn't a factor",1,0)
Time_Purchase_Concerts$two_three_days=ifelse(Time_Purchase_Concerts$Q54=="2-3 days",1,0)
Time_Purchase_Concerts$week=ifelse(Time_Purchase_Concerts$Q54=="A week",1,0)
Time_Purchase_Concerts$less_than_day=ifelse(Time_Purchase_Concerts$Q54=="Less than a day",1,0)
Time_Purchase_Concerts$month=ifelse(Time_Purchase_Concerts$Q54=="A month",1,0)
Time_Purchase_Concerts$more_than_month=ifelse(Time_Purchase_Concerts$Q54=="More than a month",1,0)

x=aggregate(Time_Purchase_Concerts[,3:9],list(Time_Purchase_Concerts$city),FUN=mean)
x=t(x)
write.csv(x, "~/Desktop/x.csv")

#MANOVA
dependent_vars = Time_Purchase_Concerts[,c("few_weeks","right_experience_nonfactor","two_three_days","week",
                                  "less_than_day","month","more_than_month")]
dependent_vars = sapply(dependent_vars, as.numeric)
independent_var = Time_Purchase_Concerts$city

manova_Q54 = manova(dependent_vars ~ independent_var, data=Time_Purchase_Concerts)
summary(manova_Q54) #global difference, sparsity of data presenting a bit of a problem (tol=0)
summary.aov(manova_Q54) #2, 3 & 7 only questions showing differences across cities

########################
#### Post Hoc Tests ####
########################

#Bonferroni Correction: p-value / # of tests

#individual ANOVAs
anova1=aov(Time_Purchase_Concerts$more_than_month ~ as.factor(independent_var), data=Time_Purchase_Concerts)
summary(anova1)
TukeyHSD(anova1)


######################################################
########## Chi-Square Test for Independence ##########
######################################################

#Given sparsity of MANOVA data, assumptions possibly not being met
#one being rank deficiency,
#Chi-Square Test for Independence used to "double-check" MANOVA results

#Q54
x=chisq.test(table(Time_Purchase_Concerts$city, 
                   Time_Purchase_Concerts$more_than_month))
x
diff=x$observed-x$expected             
write.csv(diff, "~/Desktop/x.csv") 


#Q55: Where do you hear about local concerts/live music shows? Select top 3

Media_Concerts = local[,c("city","Q55")]
Media_Concerts = na.omit(Media_Concerts)
#finding all unique entries for Q19
y=strsplit(Media_Concerts$Q55, ",")
unique(unlist(y, use.names = FALSE))

Media_Concerts$instagram=ifelse(grepl("Instagram", Media_Concerts$Q55),1,0)
Media_Concerts$facebook=ifelse(grepl("Facebook", Media_Concerts$Q55),1,0)
Media_Concerts$email=ifelse(grepl("Email", Media_Concerts$Q55),1,0)
Media_Concerts$blogs=ifelse(grepl("Blogs", Media_Concerts$Q55),1,0)
Media_Concerts$friends=ifelse(grepl("Friends", Media_Concerts$Q55),1,0)
Media_Concerts$direct_artist_brand=ifelse(grepl("Direct", Media_Concerts$Q55),1,0)
Media_Concerts$google=ifelse(grepl("Google", Media_Concerts$Q55),1,0)
Media_Concerts$twitter=ifelse(grepl("Twitter", Media_Concerts$Q55),1,0)
Media_Concerts$ads=ifelse(grepl("ads", Media_Concerts$Q55),1,0)
Media_Concerts$tiktok=ifelse(grepl("TikTok", Media_Concerts$Q55),1,0)
Media_Concerts$lifestyle_websites=ifelse(grepl("Lifestyle", Media_Concerts$Q55),1,0)
Media_Concerts$experience_platforms=ifelse(grepl("Experience", Media_Concerts$Q55),1,0)
Media_Concerts$industry_websites=ifelse(grepl("Industry", Media_Concerts$Q55),1,0)
Media_Concerts$other=ifelse(grepl("Other", Media_Concerts$Q55),1,0)

x=aggregate(Media_Concerts[,3:16],list(Media_Concerts$city),FUN=mean)
x=t(x)
write.csv(x, "~/Desktop/x.csv")

#MANOVA
dependent_vars = Media_Concerts[,c("instagram","facebook","email","blogs","friends","direct_artist_brand",
                                   "google","twitter","ads","tiktok","lifestyle_websites","experience_platforms",
                                   "industry_websites","other")]
dependent_vars = sapply(dependent_vars, as.numeric)
independent_var = Media_Concerts$city

manova_Q55 = manova(dependent_vars ~ independent_var, data=Media_Concerts)
summary(manova_Q55,tol=0) #global difference, sparsity of data presenting a bit of a problem (tol=0)
summary.aov(manova_Q55) #2, 3 & 7 only questions showing differences across cities

########################
#### Post Hoc Tests ####
########################

#Bonferroni Correction: p-value / # of tests

#individual ANOVAs
anova1=aov(Media_Concerts$experience_platforms ~ as.factor(independent_var), data=Media_Concerts)
summary(anova1)
TukeyHSD(anova1)


######################################################
########## Chi-Square Test for Independence ##########
######################################################

#Given sparsity of MANOVA data, assumptions possibly not being met
#one being rank deficiency,
#Chi-Square Test for Independence used to "double-check" MANOVA results

#Q54
x=chisq.test(table(Media_Concerts$city, 
                   Media_Concerts$experience_platforms))
x
diff=x$observed-x$expected             
write.csv(diff, "~/Desktop/x.csv") 



#####################################
########### Radar Plots #############
#####################################

library(tidyverse)
library(viridis)
library(patchwork)
library(hrbrthemes)
library(fmsb)
library(colormap)

# Create data
set.seed(1)
data <- as.data.frame(matrix( sample( 2:20 , 10 , replace=T) , ncol=10))
colnames(data) <- c("math" , "english" , "biology" , "music" , "R-coding", "data-viz" , "french" , "physic", "statistic", "sport" )

# To use the fmsb package, I have to add 2 lines to the dataframe: the max and min of each topic to show on the plot!
data <- rbind(rep(20,10) , rep(0,10) , data)

# Custom the radarChart !
par(mar=c(0,0,0,0))
radarchart( data, axistype=1, 
            
            #custom polygon
            pcol=rgb(0.2,0.5,0.5,0.9) , pfcol=rgb(0.2,0.5,0.5,0.5) , plwd=4 , 
            
            #custom the grid
            cglcol="grey", cglty=1, axislabcol="grey", caxislabels=seq(0,20,5), cglwd=0.8,
            
            #custom labels
            vlcex=0.8 
)

# Create data: note in High school for Jonathan:
set.seed(1)
data <-as.data.frame(matrix( c( sample( 2:20 , 10 , replace=T), sample( 2:9 , 10 , replace=T)) , ncol=10, byrow=TRUE))
colnames(data) <- c("math" , "english" , "biology" , "music" , "R-coding", "data-viz" , "french" , "physic", "statistic", "sport" )
data[2,2]=19

# To use the fmsb package, I have to add 2 lines to the dataframe: the max and min of each topic to show on the plot!
data <-rbind(rep(20,10) , rep(0,10) , data)

# Prepare color
colors_border=c( rgb(0.2,0.5,0.5,0.9), rgb(0.8,0.2,0.5,0.9)  )
colors_in=c( rgb(0.2,0.5,0.5,0.4), rgb(0.8,0.2,0.5,0.4)  )

# Custom the radarChart !
radarchart( data, axistype=1, 
            
            #custom polygon
            pcol=colors_border , pfcol=colors_in , plwd=4, plty=1 , 
            
            #custom the grid
            cglcol="grey", cglty=1, axislabcol="grey", caxislabels=seq(0,20,5), cglwd=1.1,
            
            #custom labels
            vlcex=0.8 
)

# Legend
legend(x=0.85, y=1, legend = c("Shirley", "Sonia"), bty = "n", pch=20 , col=colors_border , text.col = "black", cex=0.9, pt.cex=1.6)

head(local[,c(267,268)])
