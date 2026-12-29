pkgs <- installed.packages()

m <- matrix(c( 0,  9, 3, 6, 11,
               9,  0, 7, 5, 10,
               3,  7, 0, 9,  2,
               6,  5, 9, 0,  8,
              11, 10, 2, 8,  0), nrow = 5, byrow = T)
m


(d <- as.dist(m))


sampiris <- iris[c(1, 5, 6, 51, 55, 56, 101, 105, 106), ]
sampiris

(dl2.a <- round(dist(sampiris[,1:4], method = "euclidean", diag = FALSE), 2))


(dl2.b <- round(dist(sampiris[,1:4],
                     method = "minkowski",
                     diag = FALSE, p = 2), 2))

(dl2.b <- round(dist(sampiris[,1:4],
                     method = "minkowski",
                     diag = FALSE, p = 3), 2))

(dl1.a <- round(dist(sampiris[,1:4], method = "manhattan", diag = FALSE), 2))


(centerd <- colMeans(sampiris[,1:4]))

(covd <- cov(sampiris[,1:4]))

(dmah <- round(mahalanobis(sampiris[,1:4],
                           center = centerd,
                           cov = covd), 2))

(cord <- round(cor(t(sampiris[,1:4])), 3))

(dkp <- 1 - round(as.dist(cord), 3))

cord

#> similaridade
as.dist(cord)

#> distancia
1 - as.dist(cord)

# install.packages("proxy")
library("proxy")

summary(pr_DB)


# ==============================================================================
# Medidas de condordancia no R
# ==============================================================================

set.seed(1234)
(x <- matrix(sample(c(FALSE, TRUE), 16, rep = TRUE), ncol = 4))

dist(x, method = "Jaccard", by_rows = TRUE)
#> Para Jaccard o calculo e feito da seguinte forma:
#> Avaliamos a linha 1 comparado com a linha
#> Nos conferimos se as duas linhas contem TRUE, somente uma contem TRUE,
#> as duas sao False
#> Depois disso, fazemos [Numero de pares TRUE]/[Pares TRUE + Pelo menos um TRUE]
#> 1 - divisap = Jaccard


dist(x, method = "Dice", by_rows = TRUE)


#install.packages("mlbench")
library(mlbench)

data("Zoo")
animais <- Zoo

head(animais)


# ==============================================================================
# Algoritmos Nao-Hierarquicos
# ==============================================================================


data("faithful")

head(faithful, n = 5)

apply(faithful, 2, mean)

apply(faithful, 2, var)

faithfuls <- scale(faithful)
head(faithfuls, n = 5)


round(apply(faithfuls, 2, mean), 6)

apply(faithfuls, 2, var)

faithfulsd <- dist(faithfuls)
dim(faithfulsd)


faithfuls.km2 <- kmeans(faithfulsd, 2, iter.max = 1000)
faithfuls.km3 <- kmeans(faithfulsd, 3, iter.max = 1000)

faithfuls.k <- as.data.frame(cbind(faithfuls,
                                   km2 = faithfuls.km2$cluster,
                                   km3 = faithfuls.km3$cluster))

head(faithfuls.k)
faithfuls.k[1:5,]

plot(faithfuls.k$eruptions, faithfuls.k$waiting,,
     col = faithfuls.km2$cluster, pch = 16,
     main = "Faithful K-Mean G = 2",
     xlab = "Eruptions", ylab = "Waiting")

plot(faithfuls.k$eruptions, faithfuls.k$waiting,,
     col = faithfuls.km3$cluster, pch = 16,
     main = "Faithful K-Mean G = 3",
     xlab = "Eruptions", ylab = "Waiting")

# ==============================================================================
# Ligacao Simples
# ==============================================================================

hcag <- hclust(faithfulsd, "average")
hcag.2 <- cutree(hcag, 2)
table(hcag.2)

hcag.3 <- cutree(hcag, 3)
table(hcag.3)

faithfuls.hcag <- as.data.frame(cbind(faithfuls,
                                      g2 = hcag.2,
                                      g3 = hcag.3))

par(mfrow = c(1,2))
plot(faithfuls.hcag$eruptions, faithfuls.hcag$waiting,
     col = faithfuls.hcag$g2, pch = 16,
     xlab = "Eruptions", ylab = "Waiting",
     main = "Ligacao Simple (Media) G = 2")

plot(faithfuls.hcag$eruptions, faithfuls.hcag$waiting,
     col = faithfuls.hcag$g3, pch = 16,
     xlab = "Eruptions", ylab = "Waiting",
     main = "Ligacao Simple (Media) G = 3")
par(mfrow = c(1,1))


# ==============================================================================
# Algoritmos Probabilisticos - EM
# ==============================================================================

y <- faithful$waiting
n <- length(y)
p <- 0.1; mu1 <- 40; sig1 <- 4; mu2 <- 70; sig2 <- 7

hist(y, nclass = 11, prob = T, mains = "Estimativa EM",
     xlab = "Tempo de Espera (minutos",
     ylab = "Densidade",
     ylim = c(0,.05))

for (i in 1:25) {
  deny <- p*dnorm(y,mu1,sig1) + (1-p)*dnorm(y,mu2,sig2)
  p1 <- p*dnorm(y,mu1,sig1)/deny
  p2 <- 1 - p1

  p <- sum(p1)/n

  mu1 <- sum(p1*y)/sum(p1)
  mu2 <- sum(p2*y)/sum(p2)
  sig11 <- sum(p1*(y-mu1)^2)/ sum(p1)
  sig1 <- sqrt(sig11)
  sig22 <- sum(p2*(y-mu2)^2)/ sum(p2)
  sig2 <- sqrt(sig22)
  cat(i, round(c(p,mu1,sig1,mu2,sig2),3),'\n')

  den <- p*dnorm(x,mu1,sig1) + (1-p)*dnorm(x,mu2,sig2)
  lines(x, den, col = i, lty = 1)
}


# ==============================================================================
# Algoritmos Probabilisticos - GMM
# ==============================================================================

# install.packages("mclust")
library(mclust)

dmclust2 <- densityMclust(y, G = 2)
summary(dmclust2, parameters = 2)

plot(dmclust2, what = "density",
     data = y, breaks = 15,
     xlab = "Tempo de Espera (minutos)",
     ylab = "Densidade", col = "darkblue", lwd = 2,
     hist.col = "lightblue", hist.border = "black")


bidmclust <-  densityMclust(faithful)
summary(bidmclust, parameters = TRUE)


#par(mfrow = c(2,2))
plot(bidmclust, what = "density", type = "contour")
points(x=c(3.793066, 2.037596, 4.463245),
       y=c(77.521051, 54.491158, 80.833439),
       col = c("black", 'blue', "red"), pch = 19)

plot(bidmclust, what = "density",
     type = "image", xlim = c(1,5))
plot(bidmclust, what = "density",
     type = "hdr", xlim = c(1,5))
plot(bidmclust, what = "density",
     type = "persp", xlim = c(1,5))
bidmclust <- densityMclust(faithful, G=2)
par(mfrow = c(1,1))


plot(mclustBIC(faithful))

plot(mclustICL(faithful))





















