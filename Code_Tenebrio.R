#### Création de Vecteur ####

taille0 <- c(20, 25, 23, 25, 24, 27, 26, 21, 27, 22)
poids0 <- c(0.112, 0.092, 0.09, 0.103, 0.084, 0.111, 0.112,  0.085, 0.088, 0.074)
taille7 <- c(23, 23, 22 , 25, 23, 24, 27, 21, 23, 21)
poids7 <- c(0.105, 0.086, 0.083, 0.099, 0.079, 0.104, 0.102, 0.084, 0.083, 0.073 )
tubes <- c(1, 2, 3, 4, 5, 6, 7, 8, 9, 10)

#### Création data.frame ####

dttenebrion <- data.frame(time = rep(c("T0", "T7"), each = 10), tenebrion = rep(1:10, 2))
poids <- c(poids0, poids7)
dttenebrion$Poids <- poids
tailles <- c(taille0, taille7)
dttenebrion$Tailles <- tailles

#### Analyse statistique ####

j0 <- rbind(taille0, poids0)
colnames(j0) <- tubes

j7 <- rbind(taille7, poids7)
colnames(j7) <- tubes

library(ggplot2)

#### Analyse des poids ####

boxplot(poids0, poids7, main = "Poids des ténébrions")

ggplot(data = dttenebrion, aes(x=time, y = Poids, group = tenebrion, colour = tenebrion)) + 
  geom_line() + 
  geom_point(size = 4, shape = 21, fill = "white")
       
## Test d'homogénéité ##

# H0 les données suivent une loi normale
# H1 les données ne suivent pas une loi normal

shapiro.test(poids0) #p = 0.23
shapiro.test(poids7) #p = 0.15

# H0 est accepté car pour les 2 vecteurs, p >0.05.

# Homogénéité des variances. 

# H0 variance homogénes
# H1 variance hétérogénes

var.test(poids0, poids7, alternative = "two.sided") # p = 0.65

# DONC H0 est accepté

## Test des moyennes. ##

# H0 il n'y a pas de différences de moyenne.
# H1 il y à une différence de moyenne. 

t.test(poids0, poids7, var.equal = T, paired = T) # p = 0.0002

# Hypothése H1 est accepté, il y a différence entre les moyennes des poids pour j0 et j7. 

#### Analyse des tailles ####

boxplot(taille0, taille7, main = "taille des ténébrions")

## Test de normalité ##

# H0 les tailles suivent une loi normale.
# H1 les tailles ne suivent pas une loi normale. 

shapiro.test(taille0) # p = 0.57
shapiro.test(taille7) # p = 0.27

# p des  2 jeux de valeur suit une loi normale, donc H0 est retenue. 

## Test des variances ##

# H0 variances sont homogénes.
# H1 variance sont hétérogénes. 

var.test(taille0, taille7, alternative = "two.sided")

# p = 0.38 donc, H0 est retenue. 

## Test de moyenne ##

# H0 la moyenne des taille n'est pas significativement différentes.  
# H1 la moyenne des tailles est différentes ente j0 et j7.

t.test(taille0, taille7, var.equal = T, paired = T)

# p = 0.23, H0 est retenue. La différence de moyenne des tailles entre j0 et j7 n'est pas significative. 

#### Q2 Effet de la température avec le même traitement ####

## traitement Sciure et avoine. T = 5°C et T = 20°C

## Valeurs indépendantes. 

#### Analyse différence des poids 5 et 20 °C ####

deltaP_SCA <- poids7 / poids0
deltaP20 <-  c(0.9081633, 0.9278351, 1.0422535, 0.9411765, 1.1304348, 0.9272727, 0.9146341, 1.2439024, 1.0000000, 1.1132075)
boxplot(deltaP_5, deltaP_20, main = "Variation de masse des ténébrions")

## Test de normalité ##

# H0 les données suivent une loi normale
# H1 les données ne suivent pas une loi normal

shapiro.test(deltaP5)  # p = 0.22
shapiro.test(deltaP20) # p = 0.08

#pour nos 2 jeux de valeurs, p >0.05, donc H0 est retenue.

## Test d'homogénéité ##

# H0 variances sont homogénes.
# H1 variance sont hétérogénes.

var.test(deltaP5, deltaP20, alternative = "two.sided")

# p = 0.0001, H1 est retenue.

## Test de moyenne ##

# H0 la différence moyenne des variations des poids n'est pas significativement différentes.  
# H1 la différence de moyenne des variations des poids est significatives ente j0 et j7.

t.test(deltaP5, deltaP20, var.equal = F, paired = F)

# p = 0.09, l'hypothése H0 est retenue. 

wilcox.test(deltaP5, deltaP20).

# Résultats similaire à t.test

#### Analyse différence des tailles 5 et 20 °C ####

deltaT_SCA <- taille7 / taille0
deltaT20 <- c(0.6500000, 1.0454545, 0.9090909, 1.0476190, 1.0434783, 1.0909091, 1.0526316, 0.9565217, 1.0952381, 1.0000000)
boxplot(deltaT5, deltaT20, main = "variation des tailles")

#### Q3 Effet du traitement à une même température ####

## traitement Sciure et avoine. T = 5°C

## Valeurs indépendantes. 

#### Analyse différence des poids selon le milieu ####

## comparaison de k moyenne k >2

## test paramétrique : ANOVA

# condition 1 homogénéité des variances, barklet.test 

# 2 test ANOVA : 

# 3 Test Po

## test non paramétrique : Kruskal Wallis

#### Création data.frame ####

#### Analyse des poids 

substrat <- rep(c("SC + A", "A", "L", "SC", "SC + L", "A + L"), each = 10)
température <- rep("5°C", times = 60) 

deltaP_A <- c( 0.9759036,  0.9473684, 0.9578947, 0.9740260, 0.9864865,  1.0000000, 1.0087719, 1.0483871,
               1.0512821, 1.0602410 )
deltaP_L <- c(0.9285714, 0.9277108, 1.1000000, 0.8481013, 0.8837209, 0.8888889, 0.9313725,
             0.9367089, 0.9655172, 0.9732143)
deltaP_LA <- c(1.009009, 1.024390, 1.030303, 0.988764, 1.030769, 1.019608, 1.031915, 1.012195, 
              1.000000, 1.029126)
deltaP_LS <- c(1.0000000, 1.0300000, 0.9620253, 0.9895833, 0.9909910, 0.9382716, 0.8906250,
              0.9569892,  0.9583333, 1.0219780 )
deltaP_S<-c(1.0119048, 1.0, 1.0227273, 0.9541284, 1.0, 1.020202, 1.0, 1.044943, 1.0142857,0.9907407)

deltaP <- c(deltaP_SCA, deltaP_A, deltaP_L, deltaP_S, deltaP_LS, deltaP_LA)

dtpoids <- data.frame(substrat, température, deltaP) ; dtpoids

str(dtpoids)

deltaT_S <- c(0.8695652, 1.0, 1.0, 1.0, 1.0, 1.0, 0.8913043, 0.9545455, 1.1111111, 1.04347883)

deltaT_A <- c(1.0000000, 1.0500000, 1.0454545, 0.8181818, 1.0000000, 1.0000000, 1.0000000, 0.8888889,
              0.9545455, 0.9000000)
deltaT_L <- c(1.0,  1.0, 1.0, 1.0, 1.0, 1.1, 1.0, 1.0, 1.1, 1.0)

deltaT_LA <- c(1.000000, 1.045455, 1.052632, 1.045455, 1.000000, 1.041667, 1.000000, 
                1.000000, 1.000000, 1.000000)
deltaT_LSC <- c(1.0000000, 1.0000000, 1.0000000, 1.1428571, 1.1363636, 1.0476100, 
                0.9090909, 1.0909091, 1.0476190, 1.0000000)
deltaT <- c(deltaT_SCA, deltaT_A, deltaT_L, deltaT_S, deltaT_LSC, deltaT_LA)

dtpoids$taille <- deltaT

View(dtpoids)

str(dtpoids)

boxplot(deltaP~substrat, main = "Variation du poids selon le regime")

bartlett.test(deltaP~substrat, data = dtpoids) #p = 0.0003, H1 est retenue.

kruskal.test(deltaP~substrat, data = dtpoids) #p = 3.493e-05, H1 est retenue. 

# p < 0.05

library(dunn.test)

dunn.test(dtpoids$deltaP, g = dtpoids$substrat, method = "bonferroni", kw = TRUE)

# différence significative des poids entre les traitements avoine + litiére et litiére, sciure et litiére, sciure + avoine et sciure.

#### Analyse des tailles ####

means <- aggregate(taille ~ substrat, data = dtpoids, mean)

boxplot(taille~substrat, data = dtpoids, main = "Variation de la taille selon le regime") 

points(1:6, means$taille, col = "blue")

text(1:6, means$taille + 0.02, labels = means$taille)

bartlett.test(taille~substrat, data = dtpoids) #p = 0.01

# p <0.5 les tailles sont hétérogénes.

kruskal.test(deltaP~substrat, data = dtpoids)

dunn.test(dtpoids$taille, g = dtpoids$substrat, method = "bonferroni", kw = TRUE)

#### Corrélation Croissance taille poid selon, tous milieux confondus. 

boxplot(dtpoids$deltaP, dtpoids$taille, main = "variation poids taille", names = c("moyenne des poids", "moyenne des tailles"))

shapiro.test(dtpoids$deltaP)
shapiro.test(dtpoids$taille)

#### d'aprés les test wilcox, 

wilcox.test(dtpoids$deltaP, dtpoids$taille, paired = FALSE, alternative = "less")
 

#p = 0.02, H1 est retenue, il y a une différence significative de taux de croissance en taille
#, selon le régime alimentaire.

plot(dtpoids$deltaP, dtpoids$taille, main = "Taille en fonction du poids", ylab = "taille", xlab = "Poids")

rl <- lm(dtpoids$deltaP~dtpoids$taille) ; rl

summary(rl)

abline(a = 1.03575, b = -0.05525)

cor(dtpoids$deltaP, dtpoids$taille)

cor.test(x = dtpoids$deltaP, y = dtpoids$taille, method = "kendal")

# d'aprés le cor.test pas de corrélation, car p > 0.05. 

summary(rl)$r.squared

# r² donne le coefficeint directeur de la droite, ici 0.01, corfime le résultat du cor test ?

cov(x = dtpoids$deltaP, y = dtpoids$taille, method = "kendal")

cov(x = dtpoids$deltaP, y = dtpoids$taille, method = "spearman")
