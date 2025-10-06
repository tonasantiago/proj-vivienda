library(readxl)
library(tidyr)
library(survey)
library(nFactors)
library(semTools)
library(lavaan)

df <- read_excel("vivienda.xlsx")

df <- df %>% unite("UPM", CVE_AGEB:CVE_EDO, remove = FALSE)

library(survey)
design = svydesign(id=~df$UPM,strata=~df$REGION, weights=~df$WEIGHT, data=df)




for(i in 1:12) {
  var_original <- paste0("P48_", i)
  var_nueva <- paste0("P48_", i, "t")
  
  df[[var_nueva]][df[[var_original]] == "Siempre"] <- 4
  df[[var_nueva]][df[[var_original]] == "Casi siempre"] <- 3
  df[[var_nueva]][df[[var_original]] == "Algunas veces"] <- 2
  df[[var_nueva]][df[[var_original]] == "Casi nunca"] <- 1
  df[[var_nueva]][df[[var_original]] == "Nunca"] <- 0
}

varparaEFA <- paste0("P48_", 1:12, "t")
subset.EFA <- df[varparaEFA]
subset.EFA<- cbind(subset.EFA, df$WEIGHT)

ev <- eigen(cor(na.omit(subset.EFA)))

ap <- parallel(subject=nrow(subset.EFA),var=ncol(subset.EFA), rep=100,cent=.05)

nS <- nScree(x=ev$values, aparallel=ap$eigen$qevpea)

summary(nS)

HS.model <- "juegoproblema =~ P48_1t + P48_2t + P48_3t + P48_4t + P48_5t + P48_6t + P48_7t + P48_8t + P48_9t + P48_10t + P48_11t + P48_12t"

MyModel <- cfa(HS.model, data = subset.EFA, mimic = "Mplus", 
           sampling.weights = "WEIGHT", std.ov = TRUE,estimator ="MLR")

summary(MyModel, fit.measures = TRUE)



df <- cbind(df, predict(MyModel))

df$cluster <- NA
casos_completos <- !is.na(df$juegoproblema)

# K-means
tranclus<- kmeans(df$juegoproblema[casos_completos], 4, nstart = 999)
df$cluster[casos_completos] <- tranclus$cluster


centrinos <- tibble::as_tibble(tranclus$centers)
centrinos <- tibble::rowid_to_column(centrinos)
centrinos2 <- arrange(centrinos, V1)

attach(df)
df$nivelproblema[cluster == centrinos2$rowid[1]] <- "Sin riesgo"
df$nivelproblema[cluster == centrinos2$rowid[2]] <- "Bajo riesgo"
df$nivelproblema[cluster == centrinos2$rowid[3]] <- "Riesgo moderado"
df$nivelproblema[cluster == centrinos2$rowid[4]] <- "Jugador problemático"
detach(df)

df$nivelproblema[is.na(df$nivelproblema)] <- "No jugador"



# Ordenar etiquetas
df$nivelproblema <- factor(df$nivelproblema,levels = c("No jugador" ,"Sin riesgo", "Bajo riesgo", "Riesgo moderado", "Jugador problemático"))


 rm(design)
design = svydesign(id=~df$UPM,strata=~df$REGION, weights=~df$WEIGHT, data=df)

round(prop.table(svytable(~nivelproblema, design=design))*100,1)
