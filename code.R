ptwmod2$early_Cat <- rep(NA, length(ptwmod2$fieldID))

ptwmod2$early_Cat[which(ptwmod2$early >= 0 & ptwmod2$early < 5)] <- "A"
ptwmod2$early_Cat[which(ptwmod2$early >= 5 & ptwmod2$early < 10)] <- "B"
ptwmod2$early_Cat[which(ptwmod2$early >= 10)] <- "C"

ptwmod2$early_Cat <- factor(ptwmod2$early_Cat, ordered = TRUE)


ptwmod2$late_Cat <- rep(NA, length(ptwmod2$fieldID))

ptwmod2$late_Cat[which(ptwmod2$late >= 0 & ptwmod2$late < 5)] <- "A"
ptwmod2$late_Cat[which(ptwmod2$late >= 5 & ptwmod2$late < 10)] <- "B"
ptwmod2$late_Cat[which(ptwmod2$late >= 10)] <- "C"

ptwmod2$late_Cat <- factor(ptwmod2$late_Cat, ordered = TRUE)


#######


mod1 <- clm(late_Cat ~ early + region, data = ptwmod2, link = 'logit')
mod1

summary(mod1)

anova(mod1)





fit1 <- predict(mod1, type = "prob", newdata = data.frame(region = rep("Paterson", 20), early = seq(1, 20)))$fit

plot(fit1[,1], ylim = c(0, 1), type = "o", ylab = "Probability", xlab = "Early cumulative", main = "Paterson")
points(fit1[,2], type = "o", col = "blue")
points(fit1[,3], type = "o", col = "red")

legend("right", c("x < 5", "5 <= x <10", "x >= 10"), col = c("black", "blue", "red"), lty = c(1, 1, 1))


fit1a <- predict(mod1, type = "prob", newdata = data.frame(region = rep("Basin City", 20), early = seq(1, 20)))$fit

plot(fit1a[,1], ylim = c(0, 1), type = "o", ylab = "Probability", xlab = "Early cumulative", main = "Basin City")
points(fit1a[,2], type = "o", col = "blue")
points(fit1a[,3], type = "o", col = "red")

legend("right", c("x < 5", "5 <= x <10", "x >= 10"), col = c("black", "blue", "red"), lty = c(1, 1, 1))

fit1b <- predict(mod1, type = "prob", newdata = data.frame(region = rep("Snake River", 20), early = seq(1, 20)))$fit

plot(fit1b[,1], ylim = c(0, 1), type = "o", ylab = "Probability", xlab = "Early cumulative", main = "Snake River")
points(fit1b[,2], type = "o", col = "blue")
points(fit1b[,3], type = "o", col = "red")

legend("right", c("x < 5", "5 <= x <10", "x >= 10"), col = c("black", "blue", "red"), lty = c(1, 1, 1))









#########

tt <- table(ptwmod2$fieldID, ptwmod2$late_Cat)
ptw2_DR <- data.frame(ptwmod2[, 1:4], as.data.frame.matrix(tt))

ptw2_DR1 <- aggregate(ptw2_DR[, 5:7], by = list(early = ptw2_DR$early, region = ptw2_DR$region), sum)

#ptw2_DR1$early <- aggregate(ptw2_DR[, 4], by = list(year = ptw2_DR$year, region = ptw2_DR$region), mean)[, 3]



#########

mod2 <- vglm(cbind(A, B, C) ~ early + region, 
             cumulative(reverse = FALSE, link = "logitlink", parallel = TRUE), data = ptw2_DR1)
mod2
summary(mod2)

anova(mod2)

fit_mod2 <- predict(mod2, newdata = data.frame(region = rep("Paterson", 100), early = seq(1, 100)), untransform = TRUE)

plot(fit_mod2[,1], type = "l", ylim = c(0, 1))
points(fit_mod2[,2] - fit_mod2[,1], type = "l")
points(1 - fit_bud2[,2], type = "l")





mod3 <- vglm(cbind(A, B, C) ~ early + region, cratio(reverse = FALSE), data = ptw2_DR)
mod3
summary(mod3)

anova(mod3)



plot(predict(mod3, type = "terms", newdata = data.frame(region = rep("Basin City", 100), early = seq(1, 100)))[,1])
plot(predict(mod3, newdata = data.frame(region = rep("Basin City", 100), early = seq(1, 100)))[,2])


