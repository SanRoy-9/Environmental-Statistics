# HomeWork Quest: Why does the plot look weird?
##1.1
library(faraway)
data(seeds)
View(seeds)
summary(seeds)

#plot
plot(germ~moisture, data=seeds, las=1, 
     ylab="germination [%]",
     xlab="moisture level",
     main="plot moisture level affecting germination",
     col=ifelse(covered=="yes","pink","turquoise"), 
     pch=16)
legend("bottomleft",cex=0.7,legend=c("covered","uncovered"),
       col=c("pink","turquoise"), 
       pch=16,
       bty="n")

##1.2 Analyse for statistical interaction
fm1 <- glm(germ~ moisture,data=seeds)
plot(fm1) #shows curvature --> quadratic term
fm2 <- glm(germ~ I(moisture^2), data=seeds)
plot(fm2)
fm3 <- glm(germ~ I(moisture^2)*covered, data=seeds)
plot(fm3)
summary(fm3)
fm4 <- glm(germ~ I(moisture^2)+covered, data=seeds)
plot(fm4)

AIC(fm1,fm2,fm3,fm4) 
anova(fm1,fm2,fm3,fm4) 

summary(aov(fm3))

##1.3 compute predictions for each cover type
newCov <- seq(min(seeds$moisture),max(seeds$moisture),length=101)
newUnCov <- seq(min(seeds$moisture),max(seeds$moisture),length=101)

predsCov <- predict(fm3, newdata = data.frame("moisture"=newCov, "covered"="yes"), se.fit=T)
predsUnCov <- predict(fm3, newdata = data.frame("moisture"=newUnCov, "covered"="no"), se.fit=T)

par(mar=c(4,4,1,1), mfrow=c(1,1))
plot(germ~moisture, data=seeds, las=1, 
     ylab="germination [%]",
     xlab="moisture level",
     main="plot moisture level affecting germination",
     col=ifelse(covered=="yes","pink","turquoise"), 
     pch=16)
legend("bottom",cex=0.7,legend=c("covered","uncovered"),
       col=c("pink","turquoise"), 
       pch=16,
       bty="n")
lines(newCov, predsCov$fit,lwd=2, col="pink")
lines(newCov, predsCov$fit + 2*predsCov$se.fit,lwd=1, col="pink", lty=2)
lines(newCov, predsCov$fit - 2*predsCov$se.fit,lwd=1, col="pink", lty=2)

lines(newUnCov, predsUnCov$fit,lwd=2, col="turquoise")
lines(newUnCov, predsUnCov$fit + 2*predsUnCov$se.fit,lwd=1, col="turquoise", lty=2)
lines(newUnCov, predsUnCov$fit - 2*predsUnCov$se.fit,lwd=1, col="turquoise", lty=2)
