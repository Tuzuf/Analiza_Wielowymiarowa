############################### DANE ###########################################

install.packages("readxl")
library(readxl)

dane1 <- read_excel("C:/Users/marce/Desktop/Projekt_AW_Marcel.xlsx","Edukacja_Korelacja")
dane1 <- as.data.frame(dane1)
str(dane1)
View(dane1)

korelacja = dane1[, 1]
korelacja

dane <- dane1[,c(2:11)]                   # tylko cechy ilościowe
dane
View(dane)

dane2 <- dane1[,-1]
row.names(dane2) 
View(dane2)

################################################################################

install.packages("e1071")     # Packeges / Install
library(e1071)
install.packages("psych")
library(psych)

########################## KORELACJE ###########################################

install.packages("corrplot")
library(corrplot)
install.packages("MASS")
library(MASS)
install.packages("ppcor")
library(ppcor)


cor(dane)                       # korelacja całkowita Pearson
cor(dane[c(1, 4, 7, 9)])        # wybrane zmienne
kor=round(cor(dane), 3)
print(kor)
pcor(dane)                      # korelacja cząstkowa Pearson
pkor=round(pcor(dane)$estimate, 3)
print(pkor)

corrplot(kor, method = "circle")
corrplot(pkor, method = "circle")
par(mfrow = c(1,2))
corrplot(kor, method = "circle")
corrplot(pkor, method = "circle")

par(mfrow = c(1,1))   # wracamy do jednego wykresu

################################################################################

install.packages("corrr")
library(corrr)
install.packages("ggcorrplot")
library(ggcorrplot)
install.packages("FactoMineR")
library("FactoMineR")
install.packages("factoextra")
library(factoextra)
install.packages("ggrepel")
library(ggrepel)
install.packages("ggplot2")
library(ggplot2)
install.packages("ggfortify")
library(ggfortify)

################################################################################

dane_pca <- prcomp(dane, scale = TRUE)


# wartości własne
eig.val <- get_eigenvalue(dane_pca)
eig.val                                       

# ładunki składowe
print(dane_pca)                               
View(dane_pca)

dane_pca$x                          # współrzędne przypadków

# korelacje zmienncyh ze składową
pc.dane <- princomp(dane, cor = TRUE)     
str(pc.dane)
View(pc.dane)
round(cor(dane, pc.dane$scores), 3)     

pc.dane$loadings              # ładunki składowe
pc.dane$sdev                  # odchylenie standardowe składowych głównych
pc.dane$center                # średnie zmiennych
pc.dane$scale                 # odchylenie standardowe zmiennych
pc.dane$scores                # współrzędne przypadków
View(pc.dane$scores)

################################################################################

# wykres osypiska - liniowy + odcięcie na poziomie wartości własnej równej 1
screeplot(dane_pca, type = "lines", main = "Wykres osypiska")
abline(1,0, col = 'red', lty = 2)   

# wykres osypiska - słupkowy + odcięcie na poziomie wartości własnej równej 1
screeplot(dane_pca, type = "barplot", col = "lightblue", main = "")                 
abline(1,0, col = 'red', lty = 2)

fviz_eig(dane_pca, addlabels = TRUE, 
ylim = c(0, 60),
main="Scree Plot")

install.packages("GGally")
library(GGally)

View(dane2)
ggplot(pc.dane$scores,  aes(Comp.1, Comp.2))+
  geom_point() + # Show dots
  geom_text(
    label=rownames(dane2), 
    colour = "red",
    nudge_x = 0.2, nudge_y = 0.2, 
    check_overlap = T)  

biplot(dane_pca)

################################################################################

samochody = dane1[, 1]

fviz_pca_biplot(dane_pca, 
                repel = TRUE,
                col.var = "deepskyblue",
                title = "Biplot", geom="point")

fviz_pca_biplot(dane_pca, repel = FALSE, col.var = "blue", col.ind = "black") + geom_text(
  label=row.names(dane2))

fviz_pca_biplot(dane_pca, repel = FALSE, col.var = "blue", col.ind = "black") + geom_text(
  label=samochody)

fviz_pca_var(dane_pca, repel = TRUE,
                col.var = "blue",
                col.ind = "black")

fviz_pca_var(dane_pca, col.var = "cos2", 
             gradient.cols = c("blue", "black", "red"), repel = TRUE)

################################################################################



