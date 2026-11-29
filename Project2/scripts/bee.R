install.packages("car")
install.packages("AER")

library(car)
library(AER)
library(ggplot2)

bee <- read.csv("Project2/data/Eulaema.csv")

str(bee)
summary(bee)

bee$method <- as.factor(bee$method)
bee$SA <- as.factor(bee$SA)

m_pois <- glm(
  Eulaema_nigrita ~ method + altitude + MAT + MAP + Tseason + Pseason + forest. + lu_het + offset(effort),
  family = poisson(link = "log"),
  data = bee
)

summary(m_pois)

vif(m_pois)

dispersion <- deviance(m_pois) / df.residual(m_pois)
dispersion

dispersiontest(m_pois)

m_quasipois <- glm(
  Eulaema_nigrita ~ method + altitude + MAT + MAP + Tseason + Pseason + forest. + lu_het + offset(effort),
  family = quasipoisson(link = "log"),
  data = bee
)
summary(m_quasipois)

library(MASS)
m_nb <- glm.nb(
  Eulaema_nigrita ~ method + altitude + MAT + MAP + Tseason + Pseason + forest. + lu_het + offset(effort),
  data = bee
)
summary(m_nb)

AIC(m_pois, m_nb)

vif(m_nb)


m_nb_step <- stepAIC(m_nb, direction = "both", trace = FALSE)
summary(m_nb_step)

vif(m_nb_step)


m_final_MAT <- glm.nb(
  Eulaema_nigrita ~ method + MAT + MAP + Tseason + Pseason + forest. + offset(effort),
  data = bee
)

m_final_alt <- glm.nb(
  Eulaema_nigrita ~ method + altitude + MAP + Tseason + Pseason + forest. + offset(effort),
  data = bee
)

AIC(m_final_MAT, m_final_alt)

summary(m_final_MAT)
vif(m_final_MAT)

#summary(m_final_alt)
#vif(m_final_alt)


m_best <- glm.nb(
  Eulaema_nigrita ~ method + MAP + Tseason + Pseason + forest. + offset(effort),
  data = bee
)
summary(m_best)


AIC(m_final_MAT, m_best)

results_table <- cbind(
  Estimate = coef(m_best),
  IRR = exp(coef(m_best)),
  exp(confint(m_best)),
  P_value = summary(m_best)$coefficients[, "Pr(>|z|)"]
)
round(results_table, 4)

new_data <- expand.grid(
  forest. = seq(0, 1, length.out = 100),
  method = factor(c("Net", "NetTraps", "Traps"), levels = levels(bee$method)),
  MAP = median(bee$MAP),
  Tseason = median(bee$Tseason),
  Pseason = median(bee$Pseason),
  effort = median(bee$effort) 
)

new_data$pred <- predict(m_best, newdata = new_data, type = "response")

par(mar = c(5, 5, 3, 2))
plot(bee$forest., bee$Eulaema_nigrita,
     pch = 16, col = rgb(0.5, 0.5, 0.5, 0.4),
     ylim = c(0, 400), 
     xlab = "Forest Cover Proportion (forest.)",
     ylab = "Predicted Abundance (Eulaema nigrita)",
     main = "Effect of Forest Cover")

cols <- c("Net" = "#D95F02", "NetTraps" = "#7570B3", "Traps" = "#1B9E77")
for (m in names(cols)) {
  sub <- subset(new_data, method == m)
  lines(sub$forest., sub$pred, col = cols[m], lwd = 3)
}
legend("topright", legend = names(cols), col = cols, lwd = 3, bty = "n", title = "Method")

