library(ggplot2)
library(gridExtra)
library(cowplot)
library(ggpubr)
library(etable)
library(dplyr)
library(psych)
library(readxl)
library(gtable)
library(grid)
library(labeling)
label_at <- function(n) function(x) ifelse(x %% n == 0, x, "")
pd <- position_dodge(0.05)                                                              # move them .05 to the left and right

#################### Function ##############################################################################################################################################################################################
## Gives count, mean, standard deviation, standard error of the mean, and confidence interval (default 95%).
##   data: a data frame.
##   measurevar: the name of a column that contains the variable to be summariezed
##   groupvars: a vector containing names of columns that contain grouping variables
##   na.rm: a boolean that indicates whether to ignore NA's
##   conf.interval: the percent range of the confidence interval (default is 95%)

summarySE <- function(data=NULL, measurevar, groupvars=NULL, na.rm=FALSE,
                      conf.interval=.95, .drop=TRUE) {
  library(plyr)
  
  # New version of length which can handle NA's: if na.rm==T, don't count them
  length2 <- function (x, na.rm=FALSE) {
    if (na.rm) sum(!is.na(x))
    else       length(x)
  }
  
  # This does the summary. For each group's data frame, return a vector with
  # N, mean, and sd
  datac <- ddply(data, groupvars, .drop=.drop,
                 .fun = function(xx, col) {
                   c(N    = length2(xx[[col]], na.rm=na.rm),
                     mean = mean   (xx[[col]], na.rm=na.rm),
                     sd   = sd     (xx[[col]], na.rm=na.rm)
                   )
                 },
                 measurevar
  )
  
  # Rename the "mean" column    
  # datac <- rename(datac, c("mean" = measurevar))
  names(datac)[names(datac) == 'mean'] <- measurevar
  
  datac$se <- datac$sd / sqrt(datac$N)  # Calculate standard error of the mean
  
  # Confidence interval multiplier for standard error
  # Calculate t-statistic for confidence interval: 
  # e.g., if conf.interval is .95, use .975 (above/below), and use df=N-1
  # ciMult <- qt(conf.interval/2 + .5, datac$N-1)
  # datac$ci <- datac$se * ciMult
  
  return(datac)
}
#################### End Function ##############################################################################################################################################################################################

############## Exp 1 Recall FADA ##############
data.file1recall = file.choose() # need CodeEx_CRecall.xlsx

CRdata2 = readxl::read_xlsx(data.file1recall, sheet="CRecallgood")                                          # assign
CRdata2$Attention <- factor(CRdata2$Attention, labels=c("Full","DA"),levels = c(1,2))                       # separate full and divided attention
CRdata2$List <- factor(CRdata2$List, labels=c("Pure","Mixed"),levels = c(3,4))                              # separate pure and mixed lists
CRdata2$Strength <- factor(CRdata2$Strength, labels=c("Weak","Strong"),levels = c(7,8))                     # separate weak and strong lists
FullRecallexp1 <- subset(CRdata2, CRdata2$Attention =="Full", select=c(List:Recall))                        # select only columns from list through recall
DivRecallexp1 <- subset(CRdata2, CRdata2$Attention =="DA", select=c(List:Recall))                           # select only columns from list through recall


############## Exp 1 FA Recall ##############

FullRecallexp1$Recall <- as.numeric(FullRecallexp1$Recall)                                                   # ensure that all data is numeric
FA_RCL <- summarySE(FullRecallexp1, measurevar = "Recall", groupvars = c("Strength","List"))                # run summary data for graph with SEM


FA_exp1Graph <- ggplot(FA_RCL, aes(x=Strength, y=Recall, group=List)) +                                  # assign data and designate x y and groups
  geom_errorbar(aes(ymin=Recall-se, ymax=Recall+se), width=.1, size=1) +                                     # add error bars and designate error
  geom_line(linewidth = 2, aes(linetype=List)) +                                                             # assign variable to linetype and size
  scale_linetype_manual(values=c("dotted","solid")) +                                                        # manually assign linetype
  geom_point(size=2) +                                                                                       # adjust point size
  scale_y_continuous(breaks = seq(0, .65, .05), label=label_at(.1), limits = c(0,.60)) +                     # adjust limits of y axis and visible intervals
  labs(x="Strength", y="P(Recall)") +                                                                        # apply labels to axes
  theme(panel.background = element_rect(fill= "gray100")) +                                                  # apply light gray background
  theme(text = element_text(family = "Times New Roman", size=20, face="bold")) +                             # text adjustment globally
  theme(axis.title.x = element_text(family = "Times New Roman", size=20, face="bold"),                       # text adjustment x title
        axis.title.y = element_text(family = "Times New Roman", size=20, face="bold"),                       # text adjustment y title
        axis.text = element_text(family = "Times New Roman", size = 20, face = "bold", color = "black"),     # text adjustment for axes
        legend.text= element_text(family = "Times New Roman", size=20, face="bold"),                         # text adjustment legend
        axis.line = element_line(size = 1, linetype = "solid", color = "black"),                             # adjustment of axes lines
        axis.ticks.length=unit(.25, "cm"),                                                                   # adjustment of axes tick length
        axis.ticks.y = element_line(linewidth = 1)) +                                                        # adjustment of axes tick width
  theme(                                                         # legend key
    legend.position = c(.95, .25),                                                                           # legend position on graph
    legend.justification = c("right", "top"),                                                                # legend text justification
    legend.box.just = "right",                                                                               # legend box justification
    legend.margin = margin(2, 2, 2, 2),                                                                      # legend box margins
    legend.title = element_blank(),                                                                          # removes legend title
    legend.key.size = unit(2, 'cm'),                                                                         # legend size for key
    legend.key.height = unit(1, 'cm'))                                                                       # legend height for key
# legend.position = "none")                                                                                  # removes legend entirely
FA_exp1Graph              # calls graph # set pixels for printing 550 x 550

############# Graph 2

###### CRP exp 1#######

data.file = file.choose() # CodeEx_CRP.xlsx file needed

CRP = readxl::read_xlsx(data.file, sheet="CRP")
save(CRP,file="CRP.csv")
lag2 <- c((-4),(-3),(-2),(-1),0,1,2,3,4)
CRPerror = readxl::read_xlsx(data.file, sheet="CRPError")
pd <- position_dodge(0.4) # move them .05 to the left and right

####### ####### PureWeak exp1 ####### ####### 
Full <- CRP[4,2:10]
Full <- as.numeric(Full)
DA <- CRP[1,2:10]
DA <- as.numeric(DA)
CRP_data1 <- data.frame(lag2,Full,DA)
CRP_data11 <- data.frame(lag2,DA)
CRP_data1 <- reshape2::melt(CRP_data1,id.var="lag2")
colnames(CRP_data1)[2]  <- "Attention"
levels(CRP_data1$Attention)[levels(CRP_data1$Attention)=="DA"] <- "DA"
Fullerror <- CRPerror[4,2:10]
Fullerror <- as.numeric(Fullerror)
DAerror <- CRPerror[1,2:10]
DAerror <- as.numeric(DAerror)
CRPerrors1 <- data.frame(lag2, Fullerror, DAerror)
CRPerrors11 <- data.frame(lag2, DAerror)
CRPerrors1 <- reshape2::melt(CRPerrors1,id.var="lag2")
colnames(CRPerrors1)[3]  <- "se"
colnames(CRPerrors1)[2]  <- "Attention"
levels(CRPerrors1$Attention)[levels(CRPerrors1$Attention)=="Fullerror"] <- "Full"
levels(CRPerrors1$Attention)[levels(CRPerrors1$Attention)=="DAerror"] <- "DA"
CRP_error1 <- merge(CRP_data1, CRPerrors1, by=c("lag2","Attention"), all=TRUE)

PURE.WEAK_ep1 <- ggplot(CRP_error1, aes(x=lag2, y=value, linetype = Attention)) +
  geom_point(size=3, position=pd) + geom_line(linewidth=2, position=pd, aes(linetype=Attention)) +
  geom_errorbar(aes(ymin=value-se, ymax=value+se, group=interaction(Attention)), position=pd,width=0.2, size=1,linetype = "solid") +
  scale_linetype_manual(values=c("solid", "dotted")) +
  scale_x_continuous(name = "Lag", breaks=c(-4:4), limits=c(-4.5,4.5)) +
  ylim(0,0.3) + 
  labs(y="CRP") + 
  theme(panel.background = element_rect(fill= "#f4fff5")) + 
  theme(text = element_text(family = "Times New Roman", size=20, face="bold")) +
  theme(axis.title.x = element_text(family = "Times New Roman", size=20, face="bold"), 
        axis.title.y = element_text(family = "Times New Roman", size=20, face="bold"),
        axis.text = element_text(family = "Times New Roman", size = 20, face = "bold", color = "black"),
        legend.text= element_text(family = "Times New Roman", size=20, face="bold")) +
  theme(axis.line = element_line(size = 0.5, linetype = "solid", color = "black")) +
  theme(
    legend.position = "inside",
    legend.position.inside = c(0.85, 0.85),
    legend.box.margin = margin(1, 1, 1, 1),
    legend.key.size = unit(2,"lines"),
    legend.title = element_blank())
PURE.WEAK_ep1

title <- textGrob("Pure Weak",
                  gp=gpar(fontsize=24, fontfamily="Times New Roman", fontface="bold"))
margin <- unit(0.5, "line")
grid.arrange(title, PURE.WEAK_ep1,
             heights = unit.c(grobHeight(title) + 1.5*margin, 
                              unit(1,"null"))) # 500 x 500


#################### Statistical Analysis

dataB = file.choose() ## need RiskR.sav


##################################################
#################### Packages ####################
library(foreign)                                                    # reading .sav files
library(dplyr)                                                      # variable modification
### packages for frequentist analyses for comparison
library(lme4)                                                       # (For running frequentist analysis)
library(lmerTest)                                                   # (For running frequentist analysis)
### Packages for running Bayesian analysis
library(brms)                                                       # The main package of the Bayesian analysis
library(rstan)                                                      # For extended functionality of BRMS
library(parallel)                                                   # Allows for  running the analysis in parallel across different cores of the computer


######### Option: running parallel cores #########

# for within-chain parallelization on PC:
# install.packages("cmdstanr", repos = c("https://mc-stan.org/r-packages/", getOption("repos")))
# check_cmdstan_toolchain(fix = TRUE, quiet = TRUE)
# install_cmdstan(cores = 2)
library("cmdstanr")
ncores = detectCores()                                              # The number of processing cores available on the computer
rstan_options(auto_write = TRUE)                                    # Automatically update fit progress
options(mc.cores = parallel::detectCores())                         # Set-up within core parallelization

#################### Load Data #################### 
mydata <- read.spss(dataB,to.data.frame = TRUE)                     # Read data
mydata <- mydata %>%
  mutate(timec = timemos-mean(timemos)) %>%                         # Grand mean centering timemos
  mutate(timecsq = timec^2)                                         # Square timec 

mydata$childid <-factor(mydata$childid)                             # Set child id as a factored variable 
mydata$s_id <-factor(mydata$s_id)                                   # Set school id as a factored variable
head(mydata)

###################################################################
#################### Freq. Mixed-Effects Model #################### 

RIRS <- lmer(reading~1+timec+(1+timec|childid), mydata, REML = FALSE)
summary(RIRS)

################################################################################
#################### Bayesian Model without Informed Priors ####################
bRIRS <- brm(bf(reading~1+timec+(1+timec|childid)), 
             mydata,                                                # The data set
             chains = 4,                                            # The number of chains (simulations of the model) that will be run
             cores=ncores,                                          # The number of cores available on the computer machine 
             inits = "0",                                           # Starting value for parameter estimates, can either be "random" or "0"
             iter = 2000,                                           # Number of iterations to run per chain
             refresh = 0,                                           # Suppresses the iterating output 
             backend = "cmdstanr",                                  # Moves backend fitting of the model to cmdstanr, speeding fitting up
             threads = threading(4))                                # Number of threads for use in within-chain parallelization 

summary(bRIRS)                                                      # model summary
plot(bRIRS)                                                         # model visual with variables
plot(conditional_effects(bRIRS), points = TRUE)                 

#################################################################
#################### Setting Informed Priors ####################
prior_summary(bRIRS)


bprior <- c(prior(normal(1.6,0.1), class = b, coef = "timec"),      # Sets very certain priors on our variables
            prior(normal(35,0.1), class = Intercept))

bpRIRS <- brm(bf(reading~1+timec+(1+timec|childid)),
              mydata,                                               # The data set
              prior = bprior,                                       # Incorporate our priors
              chains = 4,                                           # The number of chains (simulations of the model) that will be run
              cores=ncores,                                         # The number of cores available on the computer machine 
              inits = "0",                                          # Starting value for parameter estimates, can either be "random" or "0"
              iter = 2000,                                          # Number of iterations to run per chain
              refresh = 0,                                          # Suppresses the iterating output 
              backend = "cmdstanr",                                 # Moves backend fitting of the model to cmdstanr, speeding fitting up
              threads = threading(4))                               # Number of threads for use in within-chain parallelization 
summary(bpRIRS)
plot(bpRIRS)
plot(conditional_effects(bpRIRS), points = TRUE)

##########################################################
#################### Comparing Models ####################

bRIRS <- add_criterion(bRIRS, "loo")
bpRIRS <- add_criterion(bpRIRS, "loo")
loo_compare(bRIRS,bpRIRS,criterion = "loo")

