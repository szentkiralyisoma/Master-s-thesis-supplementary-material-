###########gdx data###########################
setwd("C:/Users/somas/OneDrive - University of Helsinki/studies/thesis/basic data")
gdx <- read.csv("kezelhető gdx adatok.csv", sep=";", dec=",")

male_ctrl <- gdx$cell.nr[gdx$sex == "m" & gdx$treatment == "none"]
male_gdx <- gdx$cell.nr[gdx$sex == "m" & gdx$treatment == "ORCHX"]

fem_ctrl <- gdx$cell.nr[gdx$sex == "f" & gdx$treatment == "none"]
fem_gdx <- gdx$cell.nr[gdx$sex == "f" & gdx$treatment == "OVX"]

wilcox.test(male_ctrl, male_gdx, exact=FALSE)
wilcox.test(fem_ctrl, fem_gdx, exact=FALSE)

############behavioral test###################
library(car)
activation <- read.csv("activation data.csv", sep=";", dec=",")

model <- aov(percentage ~ sex * exposure, data=activation)

shapiro.test(residuals(model))
leveneTest(percentage ~ sex * exposure, data=activation)
summary(model)

