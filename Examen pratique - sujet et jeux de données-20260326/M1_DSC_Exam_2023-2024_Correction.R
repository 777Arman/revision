#############################################################################
# Les jeux de données sont stockés sur le répertoire "Mes Documents/R/data"
# "Mes Documents", sous Windows, est le répertoire par défaut.


# 1 L'Étoile de la Mort contre la Première Vague

# Chargez le fichier CSV aliens_vague_1.csv
library('readr')
aliens_vague1 <- read_csv("~/R/data/aliens_vague_1.csv")
# et affichez le résumé de ce jeu de données.
summary(aliens_vague1)

# Effectuez une représentation par paires des données.
plot(aliens_vague1)

# Est-ce que le choix d’un tir de laser surpuissant capable de
# tout détruire sur une ligne droite vous paraît un choix pertinent ?

# Réponse : oui, les données se trouvent en ligne droite,
# que ce soit x2 en fonction de x1 ou X3 en fonction de x1.

# Quelles relations entre les variables x1, x2 et
# x3 vous attendez-vous à trouver dans ce cas ?

# On s'attend à des corrélations fortes entre ces variables.
cor(aliens_vague1)
# ce qui est le cas, avec des valeurs très proches de 1 (0.998 entre x1 et X2
# ou x3 et 0.997 entre x2 et x3)

# Représentation des données en 3 dimensions
library(rgl)
plot3d(aliens_vague1)
# les données se situent bien tout le long d'une ligne, en 3 dimensions

# Nous sommes dans le cas non pas d'une régression linéaire multiple,
# mais de deux droites de régression linéaire simples

modele1 <- lm(x2 ~ x1, data=aliens_vague1)

modele1

win.graph(800,600,10)
plot(aliens_vague1$x1, aliens_vague1$x2)
abline(modele1, col="red")

modele2 <- lm(x3 ~ x1, data=aliens_vague1)
modele2
win.graph(800,600,10)
plot(aliens_vague1$x1, aliens_vague1$x3)
abline(modele2, col="red")


bornesX <- range(aliens_vague1$x1)
nouvX <- seq(from=min(bornesX),to=max(bornesX), by=1)
coef1 <- modele1$coefficients
nouvY <- coef1[2] * nouvX + coef1[1]
coef2 <- modele2$coefficients
nouvZ <- coef2[2] * nouvX + coef2[1]

# Droite de régression avec les paramètres dans l'espace en 3 dimensions
plot3d(aliens_vague1)
# plot3d(x = nouvX, y= nouvY, z= nouvY, col="red")
rgl.spheres(x = nouvX, y= nouvY, z= nouvZ, col="red") 


###################################################

# 2 Les Super-Missiles Atomiques contre la Deuxième Vague

# Chargez le fichier CSV aliens_vague_2.csv 

library(readr)
space_battle <- read_csv("~/R/data/space_battle.csv")
View(space_battle)

# et affichez le résumé de ce nouveau jeu de données.
summary(space_battle)

# Effectuez une représentation par paires des données.
plot(space_battle)

# Est-ce que le choix d’envoyer plusieurs super-missiles
# capable de tout détruire dans un énorme rayon d’action 
# vous paraît un choix pertinent ?

# Oui

# Si oui, combien de missiles vous semblent nécessaires
# pour détruire les vaisseaux ennemis ?

# Les représentations par paires semblent indiquer que les vaisseaux
# ennemis sont regroupés dans cinq (5) ensembles différents

# Représentation avec une ACP
pc <- prcomp(space_battle)
biplot(pc)
# La représentation avec une ACP donne plutôt sept (7) ensembles différents
# Il faudrait ainsi 7 missiles plutôt que 5.

# Classification ascendante hiérarchique
the_distances <- dist(space_battle)

hc_c <- hclust(the_distances, method="complete")
hc_s <- hclust(the_distances, method="single")
hc_w <- hclust(the_distances, method="ward.D")
hc_a <- hclust(the_distances, method="average")

win.graph(800, 600, 10)
plot(hc_c, hang = -1, main="CAH avec lien complexe (Complete agglomeration method)")
rect.hclust(hc_c, k=7)

win.graph(800, 600, 10)
plot(hc_s, hang = -1, main="CAH avec lien simple (Single agglomeration method)")
rect.hclust(hc_s, k=7)

win.graph(800, 600, 10)
plot(hc_w, hang = -1, main="CAH avec méthode de Ward")
rect.hclust(hc_w, k=7)

win.graph(800, 600, 10)
plot(hc_a, hang = -1, main="CAH avec méthode d'agglomération moyenne")
rect.hclust(hc_a, k=7)

# Les dendrogrammes représentent bien, pour toutes les méthodes, 
# un ensemble de 7 groupes bien distincts.

# Classification par les k-means

mydata <- space_battle
n = nrow(mydata)

trace_BH <- 0 
trace_CH <- 0
x <- 0

for (k in 2:10)
{
  x <- c(x,k)
  print(paste("Test with k=",k))
  meilleurW <- Inf # On cherche une valeur de WSS minimale
  meilleurB <- 0 # On cherche une valeur de BSS maximale
  for (i in 1:5){
    kmeans.result <- kmeans(mydata,k)
    kmeans.result
    w <- (kmeans.result$tot.withinss/kmeans.result$totss)*100
    b <- (kmeans.result$betweenss/kmeans.result$totss)*100
    if (w < meilleurW){
      meilleurW <- w
      meilleurB <- b
    }
  }
  print(paste("WSS=",round(w,2),"%"))
  print(paste("BSS=",round(b,2),"%"))
  BH_index <- w / k
  print(paste("BH index=",round(BH_index,2)))
  trace_BH <- c(trace_BH,BH_index)
  CH_index <- (b / (k - 1)) / (w / (n - k))
  print(paste("CH index=",round(CH_index,2)))
  trace_CH <- c(trace_CH,CH_index)
  print("********")
}
x <- x[-1]
trace_CH <- trace_CH[-1]
trace_BH <- trace_BH[-1]

win.graph(800,600,10)
plot(x,trace_BH,type="l",xlab="nombre de clusters",
     ylab="indice de Ball et Hall")
# Sur la courbe de l'indice de Ball et Hall, le coude s'aplatit pour k = 7

win.graph(800,600,10)
plot(x,trace_CH,type="l",
     xlab="nombre de clusters",
     ylab="indice de Calinski et Harabasz")

require(ggplot2)
win.graph(800,600,10)
qplot(factor(x),trace_CH, 
      xlab="nombre de clusters",
      ylab="indice de Calinski et Harabasz") +
  geom_bar(stat = "identity")
# L'indice de Calinski et Harabasz est maximum pour k = 7

# Répétition 10 fois pour être sûr d'avoir le bon clustering
# (en raison du risque d'erreur en cas d'initilisation malheureuse)
k <- 7
meilleurW <- Inf # On cherche une valeur de WSS minimale
meilleurB <- 0 # On cherche une valeur de BSS maximale
for (i in 1:10){
  km.result <- kmeans(mydata,k)
  km.result
  w <- (km.result$tot.withinss/kmeans.result$totss)*100
  b <- (km.result$betweenss/kmeans.result$totss)*100
  if (w < meilleurW){
    meilleurW <- w
    meilleurB <- b
    meilleurKmeans <- km.result
  }
}
plot(space_battle, col=km.res$cluster)

# Représentation 3D des vaisseaux en 7 clusters de couleurs différentes
library(rgl)

plot3d(space_battle, col= km.res$cluster)
par(new=TRUE)
rgl.spheres(km.res$centers, radius= 50, col="purple")
# avec de "petites" sphères au centre des clusters

par(new=TRUE)
rgl.spheres(km.res$centers, radius= 200, col="red")
# avec des sphères plus grandes

print("Coordonnées des centres des clusters (destination des missiles)")
print(km.res$centers)

