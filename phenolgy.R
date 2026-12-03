library(ordinal)

# should load data first

budworm_individuals$stage <- factor(budworm_individuals$stage, ordered = TRUE)

budworm_cm_cloglog_ordinal <- clm(stage ~ ddeg, data = budworm_individuals, link = 'cloglog')
summary(budworm_cm_cloglog_ordinal)

budworm_cm_logit_ordinal <- clm(stage ~ ddeg, data = budworm_individuals, link = 'logit')
summary(budworm_cm_logit_ordinal)


fit_ex <- predict(budworm_cm_cloglog_ordinal, type = "prob", newdata = data.frame(ddeg = seq(1, 2000)))$fit

plot(fit_ex[,1], ylim = c(0, 1), type = "l", xlim = c(0, 800))
points(fit_ex[,2], type = "l", col = "blue")
points(fit_ex[,3], type = "l", col = "red")
points(fit_ex[,4], type = "l", col = "red")
points(fit_ex[,5], type = "l", col = "red")
points(fit_ex[,6], type = "l", col = "red")
points(fit_ex[,7], type = "l", col = "red")

fit_ex1 <- predict(budworm_cm_logit_ordinal, type = "prob", newdata = data.frame(ddeg = seq(1, 2000)))$fit

plot(fit_ex1[,1], ylim = c(0, 1), type = "l", xlim = c(0, 800))
points(fit_ex1[,2], type = "l", col = "blue")
points(fit_ex1[,3], type = "l", col = "red")
points(fit_ex1[,4], type = "l", col = "red")
points(fit_ex1[,5], type = "l", col = "red")
points(fit_ex1[,6], type = "l", col = "red")
points(fit_ex1[,7], type = "l", col = "red")



#################
###############



library(VGAM)

budworm_cumulative_logit_vglm <- vglm(cbind(stage1, stage2, stage3, stage4, stage5, stage6, stage7) ~ ddeg,
                                      cumulative(reverse = FALSE, link = "logitlink", parallel = TRUE), data = budworm_table) # reproduces parameter estimates in table 2 of candy

summary(budworm_cumulative_logit_vglm)

budworm_sratio_logit_vglm <- vglm(cbind(stage1, stage2, stage3, stage4, stage5, stage6, stage7) ~ ddeg,
                                  sratio(link = "logitlink", parallel = FALSE), data = budworm_table)

summary(budworm_sratio_logit_vglm)


fit_bud2 <- predict(budworm_cumulative_logit_vglm, newdata = data.frame(ddeg = seq(1, 800)), untransform = TRUE)

plot(fit_bud2[,1], type = "l")
points(fit_bud2[,2] - fit_bud2[,1], type = "l")
points(fit_bud2[,3] - fit_bud2[,2], type = "l")
points(fit_bud2[,4] - fit_bud2[,3], type = "l")
points(fit_bud2[,5] - fit_bud2[,4], type = "l")
points(fit_bud2[,6] - fit_bud2[,5], type = "l")
points(1 - fit_bud2[,6], type = "l")






fit_bud3 <- predict(budworm_sratio_logit_vglm, newdata = data.frame(ddeg = seq(1, 800)), untransform = TRUE)

plot(fit_bud3[,1], type = "l")
points(fit_bud3[,2] - fit_bud3[,1], type = "l")
points(fit_bud3[,3] - fit_bud3[,2], type = "l")
points(fit_bud3[,4] - fit_bud3[,3], type = "l")
points(fit_bud3[,5] - fit_bud3[,4], type = "l")
points(fit_bud3[,6] - fit_bud3[,5], type = "l")
points(1 - fit_bud3[,6], type = "l")


#Using individuals give same results as with table

budworm_cumulative_logit_vglm <- vglm(stage ~ ddeg, data = budworm_individuals,
                                      cumulative(reverse = FALSE, link = "logitlink", parallel = TRUE)) # reproduces parameter estimates in table 2 of candy

summary(budworm_cumulative_logit_vglm)


