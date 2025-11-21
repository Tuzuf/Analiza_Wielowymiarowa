######################### ZBIÓR DANYCH #########################################

install.packages("readxl")
library(readxl)

dane1 <- read_excel("C:/Users/marce/Desktop/Projekt_AW_Marcel.xlsx","Edukacja_Korelacja")
dane1 <- as.data.frame(dane1)
str(dane1)
View(dane1)

wojewodztwa = dane1[, 1]
wojewodztwa

dane <- dane1[,c(2:20)]                   # tylko cechy ilościowe
dane
View(dane)

dane2 <- dane1[,-1]
row.names(dane2) <- wojewodztwa
View(dane2)

######################### STANDARYZACJA ########################################

scd <- scale (dane, center = T)
scd
scd = round(scd, digits = 4) #ilosc miejsc po ,
View(scd)

################################################################################

mean(dane$X1)                                   # średnia arytmetyczna
median(dane$X1)                                 # mediana  
quantile(dane$X1)                               # kwantyle - kwartyle
quantile(dane$X1, c(0.1, 0.25, 0.75, 0.9)) #1 decyl, 1 kwartal, 3 kwartal itd.
pvec <- seq(0, 1, 0.25)
pvec
quantile(dane$X1, pvec)
pvec <- seq(0, 1, 0.1)  #od 1 decyla i podaj wszystkie kolejno o 1 centyl wieksze
pvec
quantile(dane$X1, pvec)                        # decyle
IQR(dane$X1)                                   # rozstęp kwartylowy
var(dane$X1)                                   # wariancja
sd(dane$X1)                                    # odchylenie standardowe  
v <- (sd(dane$X1) / mean(dane$X1))*100  #wspolczynnik zmiennosci
v
sqrt(var(dane$X1))

################################################################################

install.packages(e1071)     # Packeges / Install
library(e1071)             #skosnoscw tej biblio packages>install>e1071>zazn w packages

skewness(dane$X1)       #skosnosc 

summary(dane)     

################################################################################

install.packages("psych")
library(psych)

describe(dane)

########################## WSPÓŁCZYNNIK GINIEGO ################################

install.packages("EnvStats")               
library(EnvStats)
install.packages("laeken")
library(laeken)
install.packages("tidyverse")
library(tidyverse)

gini_c=c()

for(i in 1:ncol(dane))
{
  value_gini = apply(dane, 2, gini)
  search_value=value_gini[[i]]$value
  gini_c=c(gini_c, search_value)
}

result=dane %>%
  reframe(zmienne = colnames(dane),
          średnia = (colMeans(dane)),
          odchylenie = apply(dane, 2, sd),
          skośność = apply(dane, 2, skewness),
          współczynnik_zmienności = odchylenie / średnia *100)

result$gini = gini_c
for(i in 2:ncol(result))
{
  result[,i] = round(as.numeric(unlist(result[,i])), 2)
}

result

View(result)

############################# WYKRESY ##########################################
########################## HISTOGRAMY ##########################################

install.packages("ggplot2")
library(ggplot2)
install.packages("gridExtra")
library(gridExtra)

hist(dane$X1)
hist(dane$X1, breaks = 4)

h <- hist(dane$X1, ylim = c(0,3))
h <- hist(dane$X1, ylim = c(0,6))

hist(dane$X1, 
     breaks = 5, 
     main = "Histogram dla zmiennej szybkość", 
     xlab= "Ocena szybkości", 
     ylab = "Liczba samochodów")

hist(dane$X1,
     main = "Histogram dla zmiennej szybkość",
     xlab = "Ocena szybkości",
     xlim = c(0,10),
     ylab = "Liczba samochodów",
     col = "darkmagenta",
     freq = TRUE)

hist(dane$X1,
     main = "Histogram dla zmiennej szybkość",
     xlab = "Ocena",
     xlim = c(0,10),
     ylim = c(0,6),
     col = "darkblue",
     freq = TRUE)

komfort <- ggplot(dane, aes(x = komfort)) +
  geom_histogram(color = "black", fill = "blue", bins = 5)
prowadzenie <- ggplot(dane, aes(x = prowadzenie)) +
  geom_histogram(color = "black", fill = "green", bins = 5)
szybkość <- ggplot(dane, aes(x = szybkość)) +
  geom_histogram(color = "black", fill = "yellow", bins = 5)
przyspieszenie <- ggplot(dane, aes(x = przyspieszenie)) +
  geom_histogram(color = "black", fill = "red", bins = 5)

grid.arrange(komfort, prowadzenie, szybkość, przyspieszenie)

################################################################################

epdfPlot(dane$komfort, xlab = "KOMFORT")
epdfPlot(dane$komfort, epdf.col = "red",  main = "ROZKŁAD OCENY KOMFORTU", xlab = "KOMFORT")

############################## BOXPLOT #########################################

boxplot(dane$szybkość)

boxplot(dane$szybkość,
        main = "Zróżnicowanie szybkości samochodów.",
        xlab = "OCENA",
        ylab = "SZYBKOŚĆ",
        col = "orange",
        border = "brown",
        horizontal = TRUE,
        notch = FALSE)

boxplot(dane$szybkość,
        main = "Zróżnicowanie szybkości samochodów.",
        xlab = "OCENA",
        ylab = "SZYBKOŚĆ",
        col = "springgreen1",
        border = "brown",
        horizontal = FALSE,
        notch = FALSE)

boxplot(dane$szybkość,
        main = "Zróżnicowanie szybkości samochodów.",
        xlab = "OCENA",
        ylab = "SZYBKOŚĆ",
        col = "turquoise1",
        border = "maroon1",
        horizontal = FALSE,
        notch = TRUE)

################################################################################

install.packages("lattice")
library(lattice)

komfort <- ggplot(dane, aes(x = komfort)) +
  geom_boxplot(color = "black", fill = "lightyellow")
prowadzenie <- ggplot(dane, aes(x = prowadzenie)) +
  geom_boxplot(color = "black", fill = "lightpink")
szybkość <- ggplot(dane, aes(x = szybkość)) +
  geom_boxplot(color = "black", fill = "darkslategray1")
przyspieszenie <- ggplot(dane, aes(x = przyspieszenie)) +
  geom_boxplot(color = "black", fill = "aquamarine")

grid.arrange(komfort, prowadzenie, szybkość, przyspieszenie)

############################ KORELACJE I WYKRESY ROZRZUTU ######################

plot(dane$szybkość ~ dane$prowadzenie, lty = 4, col = "red", lwd = 5, 
     main = "WYKRES ROZRZUTU", col.main = "RED", xlab = "PROWADZENIE",
     ylab = "SZYBKOŚĆ")

plot(dane$szybkość ~ dane$prowadzenie, type = "p",
     col = "tomato", 
     lwd= 1,
     cex = 1.5,
     pch = 25,
     main = "Wykres rozrzutu", 
     xlab = "SZYBKOŚĆ",
     ylab = "PROWADZENIE")

plot(dane$szybkość, dane$prowadzenie, pch = 16, col = gray(.3, .5))

############ 

install.packages("yarrr")
library(yarrr)
yarrr::piratepal("all")                     # paleta kolorów

plot(x = dane$komfort, 
     y = dane$szybkość,
     xlab = "KOMFORT", 
     ylab = "SZYBKOŚĆ", 
     pch = 16, 
     col = yarrr::piratepal("nemo", trans = .7)) 

ggplot(dane, aes(x=komfort, y=prowadzenie)) +
  geom_point() + # Show dots
  geom_text(
    label=rownames(dane2), 
    nudge_x = 0.25, nudge_y = 0.25, 
    check_overlap = T)  

ggplot(dane, aes(x=komfort, y=prowadzenie)) +
  geom_point() + # Show dots
  geom_label(label=rownames(dane2), col = "darkmagenta",
    nudge_x = 0.25, nudge_y = 0.25, 
    check_overlap = T)  

################################################################################

install.packages("corrplot")
library(corrplot)

cor(dane)                    # korealacja całkowita Pearson
kor=round(cor(dane), 4)
print(kor)

corrplot(kor, method = "circle")
corrplot(kor, method = "square")
corrplot(kor, method = "ellipse")
corrplot(kor, method = "number")
corrplot(kor, method = "color")
corrplot(kor, method = "pie")
corrplot.mixed(kor, lower = "ellipse", upper = "number")

########################### WYKRESY ROZRZUTU I WYKRESY PUDEŁKOWE ################
# POŁąCZENIE WYKRESU ROZRZUTU Z WYKRESAMI PUDEŁKOWYMI

install.packages("ggExtra")
library(ggExtra)

p <-ggplot(dane, aes(komfort, szybkość, color = prowadzenie, 
                     size=2)) + geom_point() + theme(legend.position = "none")
ggMarginal(p, type= "boxplot")

p <- ggplot(dane, aes(komfort, prowadzenie, 
                      size=2)) + geom_point() + theme(legend.position = "none") 
ggMarginal(p, type="boxplot")

################################################################################

par(mfrow = c(1,2))
corrplot(kor, method = "circle")
corrplot(kor, method = "square")
corrplot(kor, method = "ellipse")
corrplot(kor, method = "number")
corrplot(kor, method = "color")
corrplot(kor, method = "pie")

par(mfrow = c(2,2))
corrplot(kor, method = "circle")
corrplot(kor, method = "square")
corrplot(kor, method = "ellipse")
corrplot(kor, method = "number")

par(mfrow = c(1,1))
corrplot(kor, method = "circle")

