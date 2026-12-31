

library(dplyr)
library(rstan)


dat20 <- read.csv("Data_For_Models.csv")

# .rds files are created by Model_Runs.R



M5 <- readRDS("M5_Final.rds")
M5.2 <- readRDS("M5_Final_T2.rds")
M5.3 <- readRDS("M5_Final_T3.rds")




# The following code is to generate figure 3

m5 <- read.csv("Model_Output_Summaries/M5_Final.csv", check.names = FALSE)
m5pred <- m5[m5[[1]] %in% paste0("m[", 1:156, "]"), ]
stopifnot(nrow(m5pred) == nrow(dat20))

m5pts <- as.data.frame(dat20$Total.Midge)
colnames(m5pts) <- "Observation"
m5pts$Preds <- m5pred[["mean"]]
m5pts$Lower <- m5pred[["2.50%"]]
m5pts$Upper <- m5pred[["97.50%"]]
m5pts <- m5pts[order(m5pts$Observation),]
m5pts$x <- seq(1.4,218.4, by = 1.4)



library(plotrix)

# For manuscript,
# exported as pdf landscape 8 x 4.5
par(mfrow = c(1,1), mar = c(3.2,4,1,1))

plotCI(y = m5pts$Preds,               # plotrix plot with confidence intervals
       x = m5pts$x,
       li = m5pts$Lower,
       ui = m5pts$Upper, pch = 20, err = "y", 
       scol = "grey45", col = "grey45", 
       ylab = "",
       xlab = "", sfrac = 0.0005,
       xlim = c(5,211), axes = F, ylim = c(1, 214), 
       lwd = 0.6, mgp = c(2.2,0,0))

axis(2, cex.axis = 1.2)
mtext("Trapped Midge Abundance", side=2, line=2.4, cex=1.5)
mtext("Trap night (sorted by observed midge abundance)", 
      side=1, line=1.8, cex=1.5)


box(bty = "l")
points(y = m5pts$Observation, x = m5pts$x, col = "slateblue3", 
       pch = 4, cex = 1.1, lwd = 1.5)
legend(x = -2, y = 210,          # Position
       legend = c("Predicted","Observed"), 
       pch = c(20,4),           # Line types
       col = c("grey35", "slateblue3"), cex = 1.4, bty = "n", pt.cex = 1,
       y.intersp=1, text.font = 1) 






posterior5 <- extract(M5)

# The next section is to generate figure 4

# I extract median and intervals of posterior extimates of relevant parameters
# for use to generate summary figures

b1e <- c(median(posterior5$b_1_e),
         quantile(posterior5$b_1_e, probs = c(0.10, 0.90)))
b2e <- c(median(posterior5$b_2_e),
         quantile(posterior5$b_2_e, probs = c(0.10, 0.90)))
b3e <- c(median(posterior5$b_3_e),
         quantile(posterior5$b_3_e, probs = c(0.10, 0.90)))


# Starting a dataframe for the figures
# Begininning with a column of values 
# representing the range of head counts in the dataset
mod5 <- as.data.frame(seq(200,68200,2000))
colnames(mod5) <- "head"
#same thing for distance
mod5$distance <- seq(1,409,12)

# now scaling them between 0 and 1, like is done in the model
minmax<-function(x)
{
  max<-max(x)
  min<-min(x)
  for (i in 1: length(x))
  {
    x[i]<-  (x[i] - min) / (max - min)
  }
  return(x)
}

mod5$hscale <- minmax(mod5$head)
mod5$dscale <- minmax(mod5$distance)

# this equation generates a curve for the effect 
# of head count on trap efficiency, i.e b2e
# at low distance (i.e. b1e, the effect of distance, is multiplied by 0)
# the equation is the one used in model 5

#This one generates the lower bound 
# (because b2e[2] references the lower bound value for b2e)

mod5$e20lowd <- b1e[1]*0 - b2e[2]*mod5$hscale + 
  b3e[1]*0*mod5$hscale
library(boot)
mod5$e20lowd <- inv.logit(mod5$e20lowd)

# and this one is median line...
# (because b2e[1] references the median value for b2e)
mod5$elowd <- b1e[1]*0 - b2e[1]*mod5$hscale + 
  b3e[1]*0*mod5$hscale
mod5$elowd <- inv.logit(mod5$elowd)

# and this one is upper bound...
# (because b2e[3] references the upper bound for b2e)
mod5$e80lowd <- b1e[1]*0 - b2e[3]*mod5$hscale + 
  b3e[1]*0*mod5$hscale
mod5$e80lowd <- inv.logit(mod5$e80lowd)


# This the same as the above equations
# but showing the effect of head count at max distance
#  (i.e. b1e, the effect of distance, is multiplied by 1)
mod5$e20highd <- b1e[1]*1 - b2e[2]*mod5$hscale + 
  b3e[1]*1*mod5$hscale
mod5$e20highd <- inv.logit(mod5$e20highd)
mod5$ehighd <- b1e[1]*1 - b2e[1]*mod5$hscale + 
  b3e[1]*1*mod5$hscale
mod5$ehighd <- inv.logit(mod5$ehighd)
mod5$e80highd <- b1e[1]*1 - b2e[3]*mod5$hscale + 
  b3e[1]*1*mod5$hscale
mod5$e80highd <- inv.logit(mod5$e80highd)

# Below is the effect of distance
# on trap efficiency
# at low head count (i.e. b2e, the effect of head count, is multiplied by 0)
mod5$e20lowh <- b1e[2]*mod5$dscale - b2e[1]*0
mod5$e20lowh <- inv.logit(mod5$e20lowh)
mod5$elowh <- b1e[1]*mod5$dscale - b2e[1]*0  
mod5$elowh<- inv.logit(mod5$elowh)
mod5$e80lowh <- b1e[3]*mod5$dscale - b2e[1]*0  
mod5$e80lowh <- inv.logit(mod5$e80lowh)


# This is the effect of distance on trap efficiency
# at high distance (i.e. b1e, the effect of head count, is multiplied by 1)
mod5$e20highh <- b1e[2]*mod5$dscale - b2e[1]*1 +
  b3e[1]*mod5$dscale*1
mod5$e20highh <- inv.logit(mod5$e20highh)
mod5$ehighh <- b1e[1]*mod5$dscale - b2e[1]*1 + 
  b3e[1]*mod5$dscale*1
mod5$ehighh<- inv.logit(mod5$ehighh)
mod5$e80highh <- b1e[3]*mod5$dscale - b2e[1]*1 + 
  b3e[1]*mod5$dscale*1
mod5$e80highh <- inv.logit(mod5$e80highh)


#To make this fig 4 manuscript ready
# Save as pdf in portrait
# dim 10 x 8

par(mfrow = c(2,2))
par(mai = c(0.8,0.8,0.4,0.2))

plot(x = mod5$head, y = mod5$elowd, type = "l",
     col = "seagreen4", lwd = 2, ylim = c(0,1.06),
     xlab= "", ylab = "")
title(ylab="Trap efficiency", 
      line=2.3, cex.lab=1.3)
polygon(x = c(rev(mod5$head), mod5$head),
        y = c(rev(mod5$e80lowd), mod5$e20lowd),
        col =rgb(0.4, 0.8, 0.6, 0.5), border = NA)
mtext(side=3, line=-1.50, at=0.003, adj=0, cex=1.1,
      "A.", col = "grey20")
mtext(side=3, line=-1.50,
      at=0.001, adj=-0.1, cex=1.1, 
      "Minimum distance from hosts", col = "grey20")

par(mai = c(0.8,0.35,0.4,0.65))
plot(x = mod5$head, y = mod5$ehighd, type = "l",
     col = "seagreen4", lwd = 2, ylim = c(0,1.06),
     xlab= "", ylab = "")
title(ylab="Trap efficiency", 
      line=2.3, cex.lab=1.4)

polygon(x = c(rev(mod5$head), mod5$head),
        y = c(rev(mod5$e80highd), mod5$e20highd),
        col =rgb(0.4, 0.8, 0.6, 0.5), border = NA)
mtext(side=3, line=-1.50, at=0.001, adj=0, cex=1.1, "B.", col = "grey20")
mtext(side=3, line=-1.50,
      at=0.001, adj=-0.1, cex=1.1, 
      "Maximum distance from hosts", col = "grey20")
mtext("Host head count", side = 1, line = -32.2, outer = TRUE,
      cex = 1.1)

#par(mfrow = c(1,2))
par(mai = c(0.8,0.8,0.2,0.2))
plot(x = mod5$dscale, y = mod5$elowh, type = "l",
     col = "seagreen4", lwd = 2, ylim = c(0,1.08),
     xlab= "", ylab = "")
title(ylab="Trap efficiency", 
      line=2.3, cex.lab=1.3)
polygon(x = c(rev(mod5$dscale), mod5$dscale),
        y = c(rev(mod5$e80lowh), mod5$e20lowh),
        col =rgb(0.4, 0.8, 0.6, 0.5), border = NA)
mtext(side=3, line=-1.50, at=0.001, adj=0, cex=1.1, "C.", col = "grey20")
mtext(side=3, line=-1.50,
      at=0.1, adj=0, cex=1.1, 
      "Minimum head count", col = "grey20")
par(mai = c(0.8,0.35,0.2,0.65))
plot(x = mod5$dscale, y = mod5$ehighh, type = "l",
     col = "seagreen", lwd = 2, ylim = c(0,1.08),
     xlab= "", ylab = "")
title(ylab="Trap efficiency", 
      line=2.3, cex.lab=1.25)

polygon(x = c(rev(mod5$dscale), mod5$dscale),
        y = c(rev(mod5$e80highh), mod5$e20highh),
        col =rgb(0.4, 0.8, 0.6, 0.5), border = NA)
mtext(side=3, line=-1.50, at=0.001, adj=0, cex=1.1, "D.", col = "grey20")
mtext("Distance from hosts (scaled)", side = 1, line = -1.7, outer = TRUE,
      cex = 1.1)
mtext(side=3, line=-1.50,
      at=0.1, adj=0, cex=1.1, 
      "Maximum head count", col = "grey20")







# Next is a similar process to generate figure 5
# Extracting median values of most posterior parameter estimates 

b1m <- median(posterior5$b_1_m)
b5m <- median(posterior5$b_5_m)
b0l <- median(posterior5$b_0_l)
b0m <- median(posterior5$b_0_m)
tm1 <- median(posterior5$t_m1)
tm2 <- median(posterior5$t_m2)
mm <- median(posterior5$m_m)
# I pull median and quantile values for effect of distance
# and the effect of head count
# because I will vary those depending on the figure

b2m <- c(median(posterior5$b_2_m),
         quantile(posterior5$b_2_m, probs = c(0.10, 0.90)))
b3m <- c(median(posterior5$b_3_m),
          quantile(posterior5$b_3_m, probs = c(0.10, 0.90)))



# creating generic/middle values of input varuables to generate the curve
# halfway point for time
# time is point in season
# hb1 is microhabitat status
# s is dairy or feedlot 
# RE is random effect
time <- 0.5
hb1 <- 0.25
s <- 0.5
RE <- 0
dist <- 0.5
head <- 0.5

# this equation generates a curve for the effect 
# of head count on lambda, i.e b3m
# the equation is the one used in model 5
# all parameters are set to median values
# and values of inputs set to generic or middle

#This one generates the lower bound 
# (because b3m[2] references the lower bound value for b3m)
mod5$lam20 <- exp(b0m*(1-tm1*(time-(tm2))^2) +
                        b1m*s +
                        b2m[1]*(1-dist+mm) +
                        b3m[2]*mod5$hscale +
                        b5m*hb1+
                        b0l*RE)
# creates median line
mod5$lam <- exp(b0m*(1-tm1*(time-(tm2))^2) +
                        b1m*s +
                        b2m[1]*(1-dist+mm) +
                        b3m[1]*mod5$hscale +
                        b5m*hb1+
                        b0l*RE)
# creates upper bound
mod5$lam80 <- exp(b0m*(1-tm1*(time-(tm2))^2) +
                      b1m*s +
                      b2m[1]*(1-dist+mm) +
                      b3m[3]*mod5$hscale +
                      b5m*hb1+
                      b0l*RE)



# these next parts do the same, but for the effect
# of distance on lambda, i.e. b2m
mod5$lamd20 <- exp(b0m*(1-tm1*(time-(tm2))^2) +
                    b1m*s +
                    b2m[2]*(1-mod5$dscale+mm) +
                    b3m[1]*head +
                    b5m*hb1+
                    b0l*RE)




mod5$lamd <- exp(b0m*(1-tm1*(time-(tm2))^2) +
                  b1m*s +
                  b2m[1]*(1-mod5$dscale+mm) +
                  b3m[1]*head +
                  b5m*hb1+
                  b0l*RE)
mod5$lamd80 <- exp(b0m*(1-tm1*(time-(tm2))^2) +
                    b1m*s +
                    b2m[3]*(1-mod5$dscale+mm) +
                    b3m[1]*head +
                    b5m*hb1+
                    b0l*RE)

# This code generates Figure 5 for manuscript
# saved as pdf by exporting in landscape
# with dimensions 7 x 10

par(mfrow = c(1,2))
par(mai = c(0.8,0.8,0.4,0.2))

plot(x = mod5$dscale, y = mod5$lamd, type = "l",
     col = "slateblue4", lwd = 2, ylim = c(0,70),
     xlab= "", ylab = "")
title(ylab="Vectors/host", 
      line=2.3, cex.lab=1.25)
title(xlab="Distance from hosts (scaled)", 
      line=2.3, cex.lab=1.25)
polygon(x = c(rev(mod5$dscale), mod5$dscale),
        y = c(rev(mod5$lamd80), mod5$lamd20),
        col =rgb(0.6, 0.8, 1,0.5), border = NA)
lines(x = mod5$dscale, y = mod5$lamd, col = "slateblue4")

mtext(side=3, line=-1.70, at=0.001, adj=0, cex=1.4,
      "A", col = "grey20")

par(mai = c(0.8,0.35,0.4,0.65))
plot(x = mod5$head, y = mod5$lam, type = "l",
     col = "slateblue4", lwd = 2, ylim = c(0,70),
     xlab= "", ylab = "")

title(xlab="Host abundance", 
      line=2.3, cex.lab=1.25)
polygon(x = c(rev(mod5$head), mod5$head),
        y = c(rev(mod5$lam80), mod5$lam20),
        col =rgb(0.6, 0.8, 1,0.5), border = NA)
lines(x = mod5$head, 
      y = mod5$lam, col = "slateblue4")
mtext(side=3, line=-1.70, at=0.001, adj=0, cex=1.4,
      "B", col = "grey20")





# Below, 
# I generate the same curves
# But for model 5, type II and type III functional forms
# To be presented in figure 6
M5_T2 <- readRDS("M5_Final_T2.rds")
posterior5.2 <- extract(M5_T2)


b1m.2 <- median(posterior5.2$b_1_m)
b2m.2 <- c(median(posterior5.2$b_2_m),
         quantile(posterior5.2$b_2_m, probs = c(0.10, 0.90)))
b3m.2 <- c(median(posterior5.2$b_3_m),
         quantile(posterior5.2$b_3_m, probs = c(0.10, 0.90)))
b5m.2 <- median(posterior5.2$b_5_m)
b0l.2 <- median(posterior5.2$b_0_l)
b0m.2 <- median(posterior5.2$b_0_m)
tm1.2 <- median(posterior5.2$t_m1)
tm2.2 <- median(posterior5.2$t_m2)
mm.2 <- median(posterior5.2$m_m)

mod5.2 <- as.data.frame(seq(200,68200,2000))
colnames(mod5.2) <- "head"
mod5.2$hscale <- minmax(mod5.2$head)
mod5.2$dscale <- minmax(seq(1,409,12))


a5.2 <- posterior5.2$b_3_m
h5.2 <- posterior5.2$b_3_m2
median(a5.2)
median(h5.2)
post5.2 <- as.data.frame(matrix(NA, nrow = length(a5.2),
                                ncol = length(mod5.2$head)))



for (i in 1:nrow(post5.2)){
  for (j in 1:ncol(post5.2)){
    post5.2[i,j] <- exp(b0m.2*(1-tm1.2*(time-(tm2.2))^2) +
                    b1m.2*s +
                    b2m.2[1]*(1-0.5+mm.2) +
                    (a5.2[i]*mod5.2$hscale[j])/
      (1+a5.2[i]*h5.2[i]*mod5.2$hscale[j]) +
        b5m.2*hb1+ b0l.2*RE)
  }
}



for (i in 1:35){
  mod5.2$lam[i] <- median(post5.2[,i])
  mod5.2$low[i] <- quantile(post5.2[,i], probs = c(0.10))
  mod5.2$up[i] <- quantile(post5.2[,i], probs = c(0.90))
}






M5_T3 <- readRDS("M5_Final_T3.rds")
posterior5.3 <- extract(M5_T3)

b1m.3 <- median(posterior5.3$b_1_m)
b2m.3 <- c(median(posterior5.3$b_2_m),
           quantile(posterior5.3$b_2_m, probs = c(0.10, 0.90)))
b3m.3 <- c(median(posterior5.3$b_3_m),
           quantile(posterior5.3$b_3_m, probs = c(0.10, 0.90)))
b5m.3 <- median(posterior5.3$b_5_m)
b0l.3 <- median(posterior5.3$b_0_l)
b0m.3 <- median(posterior5.3$b_0_m)
tm1.3 <- median(posterior5.3$t_m1)
tm2.3 <- median(posterior5.3$t_m2)
mm.3 <- median(posterior5.3$m_m)

mod5.3 <- as.data.frame(seq(200,68200,2000))
colnames(mod5.3) <- "head"
mod5.3$hscale <- minmax(mod5.3$head)
mod5.3$dscale <- minmax(seq(1,409,12))


a5.3 <- posterior5.3$b_3_m
h5.3 <- posterior5.3$b_3_m2
k5.3 <- posterior5.3$k

post5.3 <- as.data.frame(matrix(NA, nrow = length(a5.3),
                                ncol = length(mod5.3$head)))



for (i in 1:nrow(post5.3)){
  for (j in 1:ncol(post5.3)){
    post5.3[i,j] <- exp(b0m.3*(1-tm1.3*(time-(tm2.3))^2) +
                          b1m.3*s +
                          b2m.3[1]*(1-0.5+mm.3) +
                          (a5.3[i]*mod5.3$hscale[j] ^ k5.3[i])/
                          (1+a5.3[i]*h5.3[i]*mod5.3$hscale[j]^k5.3[i]) +
                          b5m.3*hb1+ b0l.3*RE)
  }
}



for (i in 1:35){
  mod5.3$lam[i] <- median(post5.3[,i])
  mod5.3$low[i] <- quantile(post5.3[,i], probs = c(0.10))
  mod5.3$up[i] <- quantile(post5.3[,i], probs = c(0.90))
}



# For this next one
# Save as PDF
# Landscape
# 6 x 10

par(mfrow = c(1,3))

par(mai = c(0.8,0.8,0.4,0.0))

plot(x = mod5$head, y = mod5$lam, type = "l",
     col = "slateblue4", lwd = 2,
     xlab= "", ylab = "", ylim = c(0,70), cex.axis = 1.25)
title(ylab="Vectors/host", 
      line=2.3, cex.lab=2.3)
polygon(x = c(rev(mod5$head), mod5$head),
        y = c(rev(mod5$lam80), mod5$lam20),
        col = rgb(0.6, 0.8, 1,0.5), border = NA)
rgb(0.6, 0.8, 1,0.5)
mtext(side=3, 
      line=-2.3, at=0.001, adj=0, cex=1.4, "A. Type I - Linear", col = "grey20")
#lines(x = mod5.2$head, y = mod5.2$lam, type = "l",
 #     col = "darkgreen", lwd = 2)
#lines(x = mod5.3$head, y = mod5.3$lam, type = "l",
# col = "firebrick", lwd = 2)

par(mai = c(0.8,0.4,0.4,0.35))
plot(x = mod5.2$head, y = mod5.2$lam, type = "l",
     col = "darkgreen", lwd = 2,
     xlab= "", ylab = "", ylim = c(0,70), cex.axis = 1.25)

polygon(x = c(rev(mod5.2$head), mod5.2$head),
        y = c(rev(mod5.2$up), mod5.2$low),
        col =rgb(0.2, 0.6, 0.2,0.25), border = NA)

mtext(side=3, 
      line=-2.3, at=0.001, adj=0, cex=1.4, "B. Type II - Saturating", col = "grey20")
par(mai = c(0.8,0.05,0.4,0.7))
plot(x = mod5.3$head, y = mod5.3$lam, type = "l",
     col = "firebrick", lwd = 2,
     xlab= "", ylab = "", ylim = c(0,70), cex.axis = 1.25)

polygon(x = c(rev(mod5.3$head), mod5.3$head),
        y = c(rev(mod5.3$up), mod5.3$low),
        col =rgb(0.8, 0.2, 0,0.25), border = NA)
mtext(side=3, 
      line=-2.3, at=0.001, adj=0, cex=1.4, "C. Type III - Sigmoidal", col = "grey20")
mtext("Host abundance", side = 1, line = -1.7, outer = TRUE,
      cex = 1.4)





# The following generates figure 7
# saved for manuscript by exporting as pdf 
# landscapr 10 x 7
r05<- exp(posterior5$b_3_m)
r05 <- log10(r05)
r05 <-density(r05)
dev.off()
par(mai = c(1.2,0.8,0.4,0.2))

plot(x = r05$x, y = r05$y,
     ylim = c(0, 1), type = "l",
     ylab = "", xlab = "")

mtext(side=1, line = 4.5,cex = 1.4,expression( paste("log"["10"], 
                  bgroup("(", frac( paste('R'['0,min']),
                  paste('R'['0,max'])), ")" ) )))
mtext(side=2, "Posterior density",
      line = 2.3, cex = 1.4)
polygon(c(r05$x, rev(r05$x)),
        c(r05$y, rep(0, length(r05$y))),
        col = rgb(0.6, 0.8, 1,0.6) , border = "slateblue4", lwd = 1.2)
abline(v = 0, lty = 2, lwd = 1.2)




