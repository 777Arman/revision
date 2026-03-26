library(readr)

mydata <- read_csv("~/R/data/summer-travel-gps.csv")
View(mydata)

Nord <- mydata[which.max(mydata$lat),]
Nord

Sud <-  mydata[which.min(mydata$lat),]
Sud

Ouest <- mydata[which.min(mydata$lon),]
Ouest

Est <-  mydata[which.max(mydata$lon),]
Est

# Pas d'intérêt de faire une ACP :
# Il n'y a que 2 variables numériques, les coordonnées spatiales,
# donc on a déjà une représentation des données en 2 dimensions.


library(rworldxtra)
# Selection d'un sous-ensemble avec les informations par pays,
# la latitude et la longitude
locs <- mydata
# Attribution de coordonnees spatiales
coordinates(locs) <- c("lon","lat")

# Affichage brut des points (il est preferable d'effacer les anciens graphiques avant)
plot(locs)

# Utilisation d'une projection geographique :
# la fonction CRS (coordinate reference system) permet une transformation spatiale adaptee
# WG84 (World Geodetic System 1984) est un systeme geodesique mondial
# compose d'un systeme de coordonnees, d'un ellipsoide de reference
# (l'ellipsoide de revolution IAG GRS 80), et d'un geoide (EGM96).
# Le systeme geodesique mondial  WG84 est notamment utilise par
# le systeme de positionnement par satellite GPS.
crs.geo <- CRS("+proj=longlat +ellps=WGS84 +datum=WGS84")  # geographical, datum WGS84
proj4string(locs) <- crs.geo  # define projection system of our data
summary(locs)

# Affichage des points sur la carte dans une nouvelle fenetre, en couleur bleu acier
win.graph(800,600,10)
data(countriesHigh)
plot(locs, pch = 20, col = "red", lwd=3)
plot(countriesHigh, add=T, col="chocolate")
text(x=mydata$lon, y=mydata$lat,  labels=mydata$city, col="blue")




Portugal <- mydata[mydata$country == "Portugal",]
locsPortugal <- Portugal

# Attribution de coordonnees spatiales
coordinates(locsPortugal) <- c("lon","lat")

# Affichage brut des points (il est preferable d'effacer les anciens graphiques avant)
plot(locsPortugal)
crs.geo <- CRS("+proj=longlat +ellps=WGS84 +datum=WGS84")  # geographical, datum WGS84
proj4string(locsPortugal) <- crs.geo  # define projection system of our data

win.graph(800,600,10)
plot(locsPortugal, pch = 20, col = "red", lwd=3)
plot(countriesHigh, add=T)
text(x=mydata$lon, y=mydata$lat,  labels=Portugal$city, col="blue")


win.graph(800,600,10)
plot(x=Portugal$lon, y=Portugal$lat)

modele <- lm(lat~lon, data=Portugal)
modele

attributes(modele)
coef(modele)

abline(modele,col="green")

win.graph(800,600,10)
plot(locsPortugal, pch = 20, col = "red", lwd=3)
plot(countriesHigh, add=T)
abline(modele,col="green")

Portugal$NouvelleVille <- 1

NomsAutresVilles <- c("Funchal","Pombal","Ovar","Vilar Formoso")
AutresLatitudes <- c(32.65,39.916111,40.866667,40.608)
AutresLongitudes <- c(-16.916667,-8.628056, -8.633333,-6.83)
NouvellesVilles <- rep(1, 4)
Pays <- rep("Portugal", 4)
Nouveau <- rep(2, 4)

listeVilles <- list(AutresLatitudes, AutresLongitudes, NomsAutresVilles, Pays, Nouveau)

AutresVilles <- data.frame(listeVilles)

colnames(AutresVilles) <- c("lat","lon","city","country","NouvelleVille")

Portugal <- rbind(Portugal, AutresVilles)

win.graph(800,600,10)
locsPortugal2 <- Portugal

# Attribution de coordonnees spatiales
coordinates(locsPortugal2) <- c("lon","lat")

# Affichage brut des points (il est preferable d'effacer les anciens graphiques avant)
plot(locsPortugal2)
crs.geo <- CRS("+proj=longlat +ellps=WGS84 +datum=WGS84")  # geographical, datum WGS84
proj4string(locsPortugal2) <- crs.geo  # define projection system of our data

win.graph(800,600,10)
plot(locsPortugal2, pch = 20, col = Portugal$NouvelleVille , lwd=3)
plot(countriesHigh, add=T)
text(x=AutresVilles$lon, y=AutresVilles$lat,  labels=AutresVilles$city, col="blue")



crs.geo <- CRS("+proj=longlat +ellps=WGS84 +datum=WGS84")  # geographical, datum WGS84
proj4string(Portugal) <- crs.geo  # define projection system of our data

win.graph(800,600,10)
plot(locAutresVilles, pch = 20, col = "purple", lwd=3)
plot(locsPortugal, pch = 20, col = "red", lwd=3)
plot(countriesHigh, add=T)
# Ajout des noms des nouvelles villes :
text(x=mydata$lon, y=mydata$lat,  labels=Portugal$city, col="blue")
# Ajout de la droite de régression :
abline(modele,col="green")

# Ovar et Pombal sont bien situées sur le chemin (la droite de régression), mais
# ni Vilar Formoso (ville située à la frontière orientale avec l'Espagne)
# ni Funchal (ville située sur l'île de Madère).



#########################################

# Clustering

library(rworldxtra)
data(countriesHigh)
plot(locs, pch = 20, col = "red", lwd=3)
plot(countriesHigh, add=T)
text(x=mydata$lon, y=mydata$lat,  labels=mydata$city, col="blue")



library(graph4lg)
d <- function(X, Y) 
{
  distance <- dist_great_circle(X[2,1],
                                Y[2,1],
                                X[1,1],
                                Y[1,1]) / 1000
  return(distance)
}

n_c <- ncol(mydata)
n_r <- nrow(mydata)
dim <- n_r
A  <- matrix(nrow=2, ncol=1, 0)
B  <- matrix(nrow=2, ncol=1, 0)
distances <- matrix(nrow=dim, ncol=dim, 0)

for(i in 1:dim){
  # For each individual,
  for(j in 1:dim) # for each attribute,
  {
    A[1,1] <- mydata$lat[i]  # build the point A...
    A[2,1] <- mydata$lon[i]
    B[1,1] <- mydata$lat[j] # build the point B...
    B[2,1] <- mydata$lon[j]
    distances[i,j] <-  d(A,B) # Compute the distance between A and B
  }
}

the_distances <- as.dist(m=distances)
df <- as.data.frame(distances)
rownames(df) <- mydata$city
colnames(df) <- mydata$city



hc_c <- hclust(the_distances, method="complete")
hc_s <- hclust(the_distances, method="single")

win.graph(800, 600, 10)
plot(hc_c, hang = -1, labels=mydata$city, main="Complete agglomeration method")
win.graph(800, 600, 10)
plot(hc_s, hang = -1, labels=mydata$city, main="Single agglomeration method")

rect.hclust(hc_s, k=6)
groupes <- cutree(hc_s, k=6)


# Affichage des points sur la carte dans une nouvelle fenetre, en couleur bleu acier
win.graph(800,600,10)
data(countriesHigh)
plot(locs, pch = 20, col = groupes, lwd=3)
plot(countriesHigh, add=T)
text(x=mydata$lon, y=mydata$lat,  labels=mydata$country, col=groupes)




library("dbscan")
newdata <- mydata
names <- mydata$city
rownames(newdata) <- names
newdata$city <- NULL
newdata$country <- NULL
# dbscan_result <- dbscan(newdata, minPts = 1, eps=5)
dbscan_result <- dbscan(as.dist(distances), 
                        minPts = 1, 
                        eps=300)


dbscan_result
win.graph(800, 600, 10)
plot(locs, pch = 20, col=dbscan_result$cluster+1, lwd=3)
plot(countriesHigh, add=T)
