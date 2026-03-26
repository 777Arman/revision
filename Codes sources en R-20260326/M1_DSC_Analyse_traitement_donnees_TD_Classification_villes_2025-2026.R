library(readr)
mydata <- read_csv("~/R/data/villes_2026.csv")
View(mydata)

library(rworldxtra)

# Selection d'un sous-ensemble avec les informations par pays, la latitude et la longitude
locs <- mydata
head(locs)  # a simple data frame with coordinates

# Suppression des donnees avec des erreurs dans les coordonnees
#locs <- subset(locs, locs$lat < 90)

# Attribution de coordonnees spatiales
coordinates(locs) <- c("Longitude", "Latitude")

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
plot(locs, pch = 20, col = "steelblue")

library(rworldxtra)
data(countriesHigh)
plot(locs, pch = 20, col = "red", lwd=3)
plot(countriesHigh, add=T)
text(x=mydata$Longitude, y=mydata$Latitude,  labels=mydata$Villes, col="blue")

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
    A[1,1] <- mydata$Latitude[i]  # build the point A...
    A[2,1] <- mydata$Longitude[i]
    B[1,1] <- mydata$Latitude[j] # build the point B...
    B[2,1] <- mydata$Longitude[j]
    distances[i,j] <-  d(A,B) # Compute the distance between A and B
  }
}

the_distances <- as.dist(m=distances)
df <- as.data.frame(distances)
rownames(df) <- mydata$Villes
colnames(df) <- mydata$Villes



hc_c <- hclust(the_distances, method="complete")
hc_s <- hclust(the_distances, method="single")
hc_w <- hclust(the_distances, method="ward.D")
hc_a <- hclust(the_distances, method="average")

win.graph(800, 600, 10)
plot(hc_c, hang = -1, labels=mydata$Villes, main="Complete agglomeration method")
win.graph(800, 600, 10)
plot(hc_s, hang = -1, labels=mydata$Villes, main="Single agglomeration method")
win.graph(800, 600, 10)
plot(hc_w, hang = -1, labels=mydata$Villes, main="Ward agglomeration method")
win.graph(800, 600, 10)
plot(hc_a, hang = -1, labels=mydata$Villes, main="Average agglomeration method")



#########################################################
