library(quantmod)
library(moments)
library(tseries)

stocks <- new.env(hash=TRUE)
companies<-c("SBUX", "T", "AAPL", "NFLX", "INTC", "SPGI", "LIN", "A", "WMT", "SO")
getSymbols(companies, env=stocks,from = "2022-01-01", to = "2025-01-01")
data.all<-do.call(cbind,eapply(stocks, Ad)); names(data.all)<-companies
Dates<-index(data.all)
Prices<-coredata(data.all)

###Functions
#VaR
varA <- function(A, a=0.01) {
  A=sort(A)
  return(-A[floor(length(A)*a)])
}

#ES
ESA <- function(A, a=0.025) {
  A=sort(A)
  return(-mean(A[1:floor(length(A)*a)]))
}

#Entropic utility
Ent<-function(x,gamma=-0.5){1/gamma *log(mean(exp(gamma*x)))}

#Mean-Variance
MV<-function(x,gamma=-0.5){mean(x)+gamma/2 *var(x)}

#Sharp ratio
SR <- function(x){
  if(mean(x)>0){return(mean(x)/sd(x))}
  else{return(0)}
}

#Gain Loss ratio
GLR <- function(x){
  if(mean(x)>0){return(-mean(x)/mean(x[x<0]))}
  else{return(0)}
}

###Data Presentation

returns <- matrix(0, nrow = 10, ncol = nrow(Prices)-1)
for(i in 1:10){
  returns_i = (Prices[-1,i] - Prices[-nrow(Prices),i]) / Prices[-nrow(Prices),i]
  returns[i, ] <- returns_i
}

#Code for data plots
plot(Dates[1:(length(Dates)-1)], returns[1,], type='l', main = "SBUX daily returns", ylab = "Return", xlab = "Time", cex.main=2, cex.lab=1.5)
hist(returns[10,], breaks=50, probability=T, main = "Histogram of SO", ylab = "", xlab = "SO returns", cex.main=2, cex.lab=1.5)
lines(density(returns[10,]), col="salmon2", lwd=2)
x_vals <- seq(min(returns[10,]), max(returns[10,]), length.out = 500)
lines(x_vals, dnorm(x_vals, mean = mean(returns[10,]), sd = sd(returns[10,])), col="navyblue")

#Code for fitting date characteristics in one table
means <- c()
sds <- c()
medians <- c()
skewness_values <- c()
kurtosis_values <- c()
for(i in 1:10){
  means = c(means, mean(returns[i,]))
  sds = c(sds, sd(returns[i,]))
  medians = c(medians, median(returns[i,]))
  skewness_values = c(skewness_values, skewness(returns[i,]))
  kurtosis_values = c(kurtosis_values, kurtosis(returns[i,]))
}
data.tabular <- cbind(companies, means, sds, medians, skewness_values, kurtosis_values)
data.tabular

#Study of correlation
matrix <- data.frame(
  stock1 = returns[1,],
  stock2 = returns[2,],
  stock3 = returns[3,],
  stock4 = returns[4,],
  stock5 = returns[5,],
  stock6 = returns[6,],
  stock7 = returns[7,],
  stock8 = returns[8,],
  stock9 = returns[9,],
  stock10 = returns[10,]
) #that's because function cor() works on colums not rows

correlation_matrix <- cor(matrix)

###Base Risk Analysis

D0 <- which(Dates>="2023-01-01")[1] #for 2022 data extraction
D0
S0 <- 2000 #our capital
returns2022 <- returns[1:10,1:D0] #extraction of 2022 data

##Each stock investment
#scenarios simulation
scenarios <- S0 * (1 + returns2022)
PnL <- scenarios - S0

#calculation of investments statistics
PnL_mean <- c()
PnL_sd <- c()
for(i in 1:10){
  PnL_mean = c(PnL_mean, mean(PnL[i,]))
  PnL_sd = c(PnL_sd, sd(PnL[i,]))
}
PnL_mean
PnL_sd

VaR <- c()
for(i in 1:10){
  VaR = c(VaR, varA(PnL[i,]))
}
VaR

ES <- c()
for(i in 1:10){
  ES = c(ES, ESA(PnL[i,]))
}
ES

SR_values <- c()
GLR_values <- c()
for(i in 1:10){
  SR_values = c(SR_values, SR(returns2022[i,]))
  GLR_values = c(GLR_values, GLR(returns2022[i,]))
}
SR_values
GLR_values

risk.analysis.tabular <- cbind(companies, PnL_mean, PnL_sd, VaR, ES)
risk.analysis.tabular

#code for histogram of investment
j=10
hist(PnL[j,], breaks=50, probability=T, main="Histogram of SO investment", ylab="", xlab="Historically simulated PnL of SO", cex.main=2, cex.lab=1.5)
lines(density(PnL[j,]), col="salmon2", lwd=2)
x_vals <- seq(min(PnL[j,]), max(PnL[j,]), length.out = 500)
lines(x_vals, dnorm(x_vals, mean = PnL_mean[j], sd = PnL_sd[j]), col="navyblue")

#calculation of Mean-Variance and Entropic utility of investments
MVC <- c()
for(i in 1:10){
  MVC = c(MVC, MV(PnL[i,]))
}
MVC

EntC <- c()
for(i in 1:10){
  EntC = c(EntC, Ent(PnL[i,]))
}
EntC

###Mixed stocks investment

#top 3

#statistic values
top3.scenarios <- (S0/3)*(3+returns2022[3,]+returns2022[4,]+returns2022[9,])
top3.PnL <- top3.scenarios - S0
top3.mean <- mean(top3.PnL)
top3.sd <- sd(top3.PnL)
top3.VaR <- varA(top3.PnL)
top3.ES <- ESA(top3.PnL)
top3.MVC <- MV(top3.PnL)
top3.EntC <- Ent(top3.PnL)
top3 <- c(top3.mean, top3.sd, top3.VaR, top3.ES, top3.MVC, top3.EntC)
top3

top3.returns <- (1/3)*(returns[3,]+returns2022[4,]+returns2022[9,])
top3.SR <- SR(top3.returns)
top3.GLR <- GLR(top3.returns)

#histogram
hist(top3.PnL, breaks=50, probability=T, main="Histogram of investment in top 3 picked stocks", ylab="", xlab="Historically simulated PnL of investment", cex.main=2, cex.lab=1.5)
lines(density(top3.PnL), col="salmon2", lwd=2)
x_vals <- seq(min(top3.PnL), max(top3.PnL), length.out = 500)
lines(x_vals, dnorm(x_vals, mean = top3.mean, sd = top3.sd), col="navyblue")


#remaining 7

#statistic values
least7.scenarios <- (S0/7)*(7+returns2022[1,]+returns2022[2,]+
                              returns2022[5,]+returns2022[6,]+
                              returns2022[7,]+returns2022[8,]+returns2022[10,])
least7.PnL <- least7.scenarios - S0
least7.mean <- mean(least7.PnL)
least7.sd <- sd(least7.PnL)
least7.VaR <- varA(least7.PnL)
least7.ES <- ESA(least7.PnL)
least7.MVC <- MV(least7.PnL)
least7.EntC <- Ent(least7.PnL)
least7 <- c(least7.mean, least7.sd, least7.VaR, least7.ES, least7.MVC, least7.EntC)
least7

least7.returns <- (1/7)*(returns2022[1,]+returns2022[2,]+
                           returns2022[5,]+returns2022[6,]+
                           returns2022[7,]+returns2022[8,]+returns2022[10,])
least7.SR <- SR(least7.returns)
least7.GLR <- GLR(least7.returns)

#histogram
hist(least7.PnL, breaks=50, probability=T, main="Histogram of investment in remaining 7 stocks", ylab="", xlab="Historically simulated PnL of investment", cex.main=2, cex.lab=1.5)
lines(density(least7.PnL), col="salmon2", lwd=2)
x_vals <- seq(min(least7.PnL), max(least7.PnL), length.out = 500)
lines(x_vals, dnorm(x_vals, mean = least7.mean, sd = least7.sd), col="navyblue")


#optimization of top 5
SBUX_prop <- (PnL_mean[1]/(PnL_sd[1]*PnL_sd[1])) * ((PnL_sd[4]*PnL_sd[4])/PnL_mean[4])
AAPL_prop <- (PnL_mean[3]/(PnL_sd[3]*PnL_sd[3])) * ((PnL_sd[4]*PnL_sd[4])/PnL_mean[4])
WMT_prop <- (PnL_mean[9]/(PnL_sd[9]*PnL_sd[9])) * ((PnL_sd[4]*PnL_sd[4])/PnL_mean[4])
NFLX_prop <- 1/(1+SBUX_prop+AAPL_prop+WMT_prop)

p <- c(NFLX_prop, WMT_prop*NFLX_prop, AAPL_prop*NFLX_prop, SBUX_prop*NFLX_prop, 0) #diversification 

#optimal 5 statistic values
optimal5.scenarios <- S0*(p[1]*(1+returns2022[4,])+p[2]*(1+returns2022[9,])+p[3]*(1+returns2022[3,])+p[4]*(1+returns2022[1,])+p[5]*(1+returns2022[8,]))
optimal5.PnL <- optimal5.scenarios - S0
optimal5.mean <- mean(optimal5.PnL)
optimal5.sd <- sd(optimal5.PnL)
optimal5.VaR <- varA(optimal5.PnL)
optimal5.ES <- ESA(optimal5.PnL)
optimal5.MVC <- MV(optimal5.PnL)
optimal5.EntC <- Ent(optimal5.PnL)
optimal5 <- c(optimal5.mean, optimal5.sd, optimal5.VaR, optimal5.ES, optimal5.MVC, optimal5.EntC)
optimal5

optimal5.returns <- p[1]*returns2022[4,]+p[2]*returns2022[9,]+p[3]*returns2022[3,]+p[4]*returns2022[1,]+p[5]*returns2022[8,]
optimal5.SR <- SR(optimal5.returns)
optimal5.GLR <- GLR(optimal5.returns)

#histogram
hist(optimal5.PnL, breaks=50, probability=T, main="Histogram of optimized investment in 5 stocks", ylab="", xlab="Historically simulated PnL of investment", cex.main=2, cex.lab=1.5)
lines(density(optimal5.PnL), col="salmon2", lwd=2)
x_vals <- seq(min(optimal5.PnL), max(optimal5.PnL), length.out = 500)
lines(x_vals, dnorm(x_vals, mean = optimal5.mean, sd = optimal5.sd), col="navyblue")


###Backtesting

#Mixed investment of 5
optimal5.scenarios <- S0*(p[1]*(1+returns[4,])+p[2]*(1+returns[9,])+p[3]*(1+returns[3,])+p[4]*(1+returns[1,])+p[5]*(1+returns[8,]))
optimal5.PnL <- optimal5.scenarios - S0
VaR1 <- rollapply(optimal5.PnL[(D0-250):(length(optimal5.PnL)-1)], width=250, FUN=varA)
plot(Dates[D0:(length(Dates)-1)], optimal5.PnL[D0:length(optimal5.PnL)], type='l', main="Investment P&Ls", ylab="P&L", xlab="Time", cex.main=2, cex.lab=1.5)
lines(Dates[D0:(length(Dates)-1)], -VaR1, type='l', col='red')
#Analyzing investment
optimal5.PnL <- optimal5.PnL[D0:length(optimal5.PnL)]
vect1 <- optimal5.PnL[optimal5.PnL < -VaR1]
length(vect1) #number of oveshoots
mean(optimal5.PnL < -VaR1) #exceptions over sample size
results1 <- c(mean(optimal5.PnL), var(optimal5.PnL), MV(optimal5.PnL), Ent(optimal5.PnL))

optimal5.returns <- p[1]*returns[4,]+p[2]*returns[9,]+p[3]*returns[3,]+p[4]*returns[1,]+p[5]*returns[8,]
optimal5.returns <- optimal5.returns[D0:length(optimal5.returns)]
SR(optimal5.returns)


#Equally weighted investment
equal.weights.scenarios <- (S0/5)*(5+returns[3,]+returns[4,]+returns[9,]+returns[8,]+returns[1,])
equal.weights.PnL <- equal.weights.scenarios - S0
VaR2 <- rollapply(equal.weights.PnL[(D0-250):(length(equal.weights.PnL)-1)], width=250, FUN=varA)
plot(Dates[D0:(length(Dates)-1)], equal.weights.PnL[D0:length(equal.weights.PnL)], type='l', ylim=c(-60,60), main="Investment P&Ls", ylab="P&L", xlab="Time", cex.main=2, cex.lab=1.5)
lines(Dates[D0:(length(Dates)-1)], -VaR2, type='l', col='red')
#Analyzing investment
equal.weights.PnL <- equal.weights.PnL[D0:length(equal.weights.PnL)]
vect2 <- equal.weights.PnL[equal.weights.PnL < -VaR2]
length(vect2) #number of oveshoots
mean(equal.weights.PnL < -VaR2) #exceptions over sample size
results2 <- c(mean(equal.weights.PnL), var(equal.weights.PnL), MV(equal.weights.PnL), Ent(equal.weights.PnL))

equal.weights.returns <- (1/3)*(returns[3,]+returns[4,]+returns[9,]+returns[8,]+returns[1,])
equal.weights.returns <- equal.weights.returns[D0:length(equal.weights.returns)]
SR(equal.weights.returns)

##PIT backtesting
#prepare annual lookbacks for ecdf estimation
opt.scenarios <- matrix(0,ncol=251,nrow=length(optimal5.PnL))
eqw.scenarios <- matrix(0,ncol=251,nrow=length(equal.weights.PnL))
for(i in 1:length(optimal5.PnL)){
  opt2 <- optimal5.scenarios[D0 - 250 - 1 + 0:250 + i - 1]
  eqw2 <- equal.weights.scenarios[D0 - 250 - 1 + 0:250 + i - 1]
  opt.scenarios[i,] <- opt2 - S0
  eqw.scenarios[i,] <- eqw2 - S0
}

#PIT transform
PIT.opt <- rep(0, length(optimal5.PnL))
PIT.eqw <- rep(0,length(equal.weights.PnL))
for(i in 1:length(optimal5.PnL)){
  PIT.opt[i] <- ecdf(opt.scenarios[i,])(optimal5.PnL[i])
  PIT.eqw[i] <- ecdf(eqw.scenarios[i,])(equal.weights.PnL[i])
}

#Plots
plot(PIT.opt, main="Optimized investment PIT transform", ylab="", xlab="", cex.main=2)
plot(PIT.eqw, main="Equally weighted investment PIT transform", ylab="", xlab="", cex.main=2)

#Test for uniformity
ks.test(PIT.opt, punif, min=0, max=1)
ks.test(PIT.eqw, punif, min=0, max=1)

#prepare for the qnorm() transform of the data, handling the 0 and 1 values
PIT.opt_new <- PIT.opt
PIT.eqw_new <- PIT.eqw
for(i in 1:length(PIT.opt)){
  if(PIT.opt[i]<1){PIT.opt_new[i] <- PIT.opt[i]}
  else{PIT.opt_new[i]=0.999}
  if(PIT.eqw[i]>0){PIT.eqw_new[i] <- PIT.eqw[i]}
  else{PIT.eqw_new[i]=0.001}
}

#qnorm() transform for normality check
PIT.opt_norm <- qnorm(PIT.opt_new)
PIT.eqw_norm <- qnorm(PIT.eqw_new)

#normality of data test
jarque.bera.test(PIT.opt_norm)
jarque.bera.test(PIT.eqw_norm)

#corelation of investments for dependancy comments
cor(optimal5.PnL, equal.weights.PnL)
