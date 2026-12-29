# ==============================================================================
# Importação do Dados
# ==============================================================================


#> getwd()
endereco <- "C:/Luis_Felipe/01_Universidade/Semestre_2026_2/Analise_Mutivariada_1/R/Prova 3/Dados/Pizza.xlsx"

#read.table(endereco, header= TRUE)

pizza_completo <- readxl::read_excel(endereco,
                                     sheet = "Completo")
head(pizza_completo, n=3)
#> Colando MARCA como fator (pode ser um problema lá na frente)
pizza_completo$Marca <- factor(pizza_completo$Marca)
head(pizza_completo, n=3)

#> Lendo a tabela de medias e transformando a coluna MARCA para fator
pizza_medias <- readxl::read_excel(endereco,
                                   sheet = "Medias")
pizza_medias$Marca <- factor(pizza_medias$Marca)
pizza_medias #> pizza_medias ja e referente a tabela 2.10

#> Salvando o Dicionario no R
dicionario <- readxl::read_excel(endereco,
                                 sheet = "Dicionário",
                                 range = "A3:B12")
dicionario #> Só para ter fácil acesso ao dicionario sem precisar trocar de aba,
           #> ou recriar a tabela no R por completo

# function(r,g,b) {
#   hsv(r,g,b)
# }

# ==============================================================================
# Analise Exploratoria Inicial
# ==============================================================================
pkgs <- installed.packages()

if (!("andrews" %in% pkgs)) install.packages("andrews"); library(andrews)

andrews(pizza_completo, clr = 1, lwd = 1, ymax = 4.5,
        palcol = rainbow)
#> o Andrews plot nos indica algumas diferencas entre os grupos na nossa analise
#> exploratoria inicial

pizza_100id <- pizza_completo[,-2]
cor(pizza_100id[,2:8])
cov(pizza_medias[,2:8])
#> Nos sabemos que as quantidades estao avaliadas em gramas, portanto, e natural
#> pensar que talvez seja uma boa ideia padronizar esses dados
#> Nesse caso, talvez possamos utilizar simplesmente a correlacao
cord_pizzas <- cor(pizza_medias[,2:8])
as.dist(cord_pizzas)

# ==============================================================================
# Lista 9 - Questao 74
# ==============================================================================
# a)
# ==============================================================================


pkgs <- installed.packages()

if (!("cluster" %in% pkgs)) install.packages("cluster"); library(cluster)
if (!("proxy" %in% pkgs)) install.packages("proxy"); library(proxy)
# install.packages(c("rlang", "vctrs"), type = "binary")
# install.packages("factoextra", type = "binary")
# install.packages(c("FactoMineR", "ggpubr", "factoextra"), dependencies = TRUE)

if (!("factoextra" %in% pkgs)) install.packages("factoextra"); library(factoextra)

#dist_pizza <- dist()

#> Padroniza as distancias
scale(pizza_medias[,2:8])

(z.pizza_medias <- scale(pizza_medias[,2:8]))

(dist_pizza <- dist(z.pizza_medias, method = "euclidean"))

hc_pizza <- hclust(dist_pizza, method = "complete") #> complete = +distante
hc_pizza

plot(hc_pizza, labels = pizza_medias$Marca)

# Fazendo pelo pacote 'factoextra'
hc2_pizza <- hcut(dist_pizza, hc_method = "complete", stand = FALSE, k = 3)
fviz_dend(hc2_pizza, rect = T, rect_border = "black",
          k_colors = c("blue", "red", "green"),
          main = "Dendograma - Vizinho Mais Distante (k=3)")
cutree(hc2_pizza, k = 3) # [1] 1, 2, 2, 2, 3, 3, 3, 3, 2, 2
                         #     A, B, C, D, E, F, G, H, I, J
#> Nota-se pelo algoritmo, que a marca A fica separa num grupo sozinha, as
#> marcas E, F, G, H, compoe outro grupo e, B, C, D, I e J ficam no mesmo grupo.

hc3_pizza <- hcut(dist_pizza, hc_method = "complete", stand = FALSE, k = 5)
fviz_dend(hc3_pizza, rect = T, rect_border = "black",
          k_colors = c("blue", "red", "green", "orange2", "lightpink"),
          main = "Dendograma - Vizinho Mais Distante (k=5)")
cutree(hc3_pizza, k =5) # [1] 1 2 3 3 4 4 4 4 5 5
pizza_medias
dist_pizza
#> E possivel perceber pela matriz de distancias e tabela de medias que a
#> separacao dos grupos realmente faz sentido,


# ==============================================================================
# b)
# ==============================================================================

# whc_pizza <- hcut(dist_pizza, hc_method = "ward.D", stand = FALSE, k = 3)
# fviz_dend(hc2_pizza, rect = T, rect_border = "black",
#           k_colors = c("blue", "red", "green"),
#           main = "Dendograma - Metodo de Ward (k=3)")

whc2_pizza <- hclust(dist_pizza, method = "ward.D")

plot(whc2_pizza, hang = -1, main = "Dendograma - Metodo de Ward",
     xlab = "Ward")
cutree(whc2_pizza, k = 2) # [1] 1, 1, 1, 1, 2, 2, 2, 2, 1, 1
cutree(whc2_pizza, k = 3) # [1] 1, 2, 2, 2, 3, 3, 3, 3, 2, 2
cutree(whc2_pizza, k = 5) # [1] 1, 2, 3, 3, 4, 4, 4, 4, 5, 5
                          #     A, B, C, D, E, F, G, H, I, J
dist_pizza

# ==============================================================================
# c)
# ==============================================================================


#> A grande diferenca dos algoritmos, e que Ward opta por unir a marca A (1) as
#> marcas B, C, D, I e J, antes de unir todas as marcas num grupo so (o ultimo
#> grupo formado pelo metodos aglomerativos vai representar o grupo de "todos"),
#> enquanto que no algorimo de maior distancia, os ultimos dois grupos
#> correspondiam a marca A, sozinha, e o restante das marcas noutro grupo.
#> O restante do lgorimto ocorreu de maneira identica.




# ==============================================================================
# Lista 10 -  Questao 86
# ==============================================================================
# Importacao dos Dados
# ==============================================================================

install.packages("gclus")
library(gclus)

data("bank")
# force(bank)

head(bank, n=3); tail(bank, n=3)

if (!("MASS" %in% pkgs)) install.packages("MASS"); library(MASS)


adl.notas <- lda(bank[,2:7], grouping = bank[,1])
adl.notas

adl.notas$svd
adl.notas$scaling # Coeficientes das vriaveis da funcao discriminante

# media ponderada pela piori
mediapond <- adl.notas$prior %*% adl.notas$means
mediapond
# constante da funcao discriminante
constante <- mediapond %*% adl.notas$scaling
constante

adl.notas$scaling*sqrt(adl.notas$svd)
constante*sqrt(adl.notas$svd)

adl.notas_predito <- predict(adl.notas)
adl.notas_predito

adl.notas_predito$class
(ldaconf <- table(bank[,1], adl.notas_predito$class))


# ==============================================================================
# Classificação com função linear de discriminantes
# ==============================================================================

# set.seed(222036032)

# amostraf <- sample(1:100, size = 50, replace = FALSE)
# amostrav <- sample(101:200, size = 50, replace = FALSE)
amostra <- sample(1:200, size = 130, replace = FALSE)

amostra <- sort(amostra)

notas.treino <- bank[c(amostra),]
notas.valida <- bank[c(-amostra),]


adl.notas1 <- lda(notas.treino[,2:7], grouping = notas.treino[,1])

adl.notas1_predito <- predict(adl.notas1)
(ldaconf1 <- table(notas.treino[,1], adl.notas1_predito$class))


# prevnotas <- predict(adl.notas1, notas.valida[,2:7])

notas.total <- rbind(notas.treino, notas.valida)

# (ldaconf2 <- table(notas.valida[,1], prevnotas$class))

adl.prevtudo <- predict(adl.notas1, notas.total[,2:7])

(ldaconf3 <- table(notas.total[,1], adl.prevtudo$class))

# ==============================================================================
# Classificação com função quadratica de discriminantes
# ==============================================================================

#> selecionando uma amostra para testar testar o nosso modelo depois
amostra <- sample(1:200, size = 130, replace = FALSE)

amostra <- sort(amostra)

#> Separa em dus bases, uma de treino do modelo, a outra de validacao
notas.treino <- bank[c(amostra),]
notas.valida <- bank[c(-amostra),]

#> faz analise do discrminante quadratico: estamos tentando detectar se a nota e
#> falsa ou verdadeira
adq.notas <- qda(notas.treino[,2:7], grouping = notas.treino[,1])
adq.notas

#> Com base no nosso modelo, fazemos uma predicao
adq_preditos <- predict(adq.notas)
adq_preditos$class

# Une as bases de treino e validação por linhas
notas.total <- rbind(notas.treino, notas.valida)

# matriz de confusao para a predicao dos dados de treino
mconf <- table(notas.treino[,1], adq_preditos$class)

# identifica o erro, caso exista, se nao retorna um vetor nulo
erro <- which(notas.treino[,1] != adq_preditos$class)

notas.treino[erro,]
#>    Status Length  Left Right Bottom  Top Diagonal
#> 70      0  214.9 130.2 130.2      8 11.2    139.6

#> Utiliza o modelo do treino para fazer validação da base total
adq.prevtudo2 <- predict(adq.notas, notas.total[,2:7])

#> Fazemos outras matriz de confusao e verificamos os resultados de predicao do
#> modelo
mconf2 <- table(notas.total[,1], adq.prevtudo2$class)

#> Encontra o erro do modelo, caso exista
erro2 <- which(notas.total[,1] != adq.prevtudo2$class)
notas.total[erro,]
#> Status Length  Left Right Bottom  Top Diagonal
#> 70      0  214.9 130.2 130.2      8 11.2    139.6

#> Foram feitas diversas amostras utilizando o modelo de discriminante quadratico
#> para distinguir a que grupo cada nota pertencia, e constantemente, a observa-
#> ção de nota falsa da linha 70 se encontra entre as notas erroneamente acusadas
#> como verdadeiras. Em algumas poucas ocasiões, o modelo apresenou 100% de pre-
#> cisão em determinar a que grupo -- falso(0) ou verdadeiro(1) -- cada nota
#> pertencia

#install.packages("klaR")
library(klaR)

partimat(factor(Status) ~ Bottom + Diagonal, data = bank,
         method = "lda", main = "Gráfico de Partição - LDA")

partimat(factor(Status) ~ Bottom + Diagonal, data = bank,
         method = "qda", main = "Gráfico de Partição - QDA")
#> Utilizando as variáveis de espeaçamento da parte inferior da nota e diagonal,
#> nos já obtemos um acerto favorável

partimat(factor(Status) ~ Length + Left, data = bank,
         method = "lda", main = "Gráfico LDA - Largura x Tamanho Esquerdo")

partimat(factor(Status) ~ Length + Left, data = bank,
         method = "qda", main = "Gráfico LDA - Largura x Tamanho Esquerdo")
#> Apenas para comparação dos modelos, foram selecionadas duas variáveis
#> julgadas não muito distintas pela análise exploratória iicial dos dados.
#> Comparado com o gráfico 2D anterior, vemos que claramente o modelo tem mais
#> dificuldades de distinguir as notas verdadeiras das falsas.


# ==============================================================================
# Classificação com mistura de normais, utilizando o mclust
# ==============================================================================
library(mclust)

bank$Status <- factor(bank$Status)

head(bank, n=2); tail(bank, n=2)


# ==============================================================================
# MCLUST - analise para dois grupos
# ==============================================================================

dmclust <- densityMclust(bank$Diagonal, G = 2)
dmclust2 <- densityMclust(bank$Bottom, G = 2)

plot(dmclust, what = "density", data = bank$Diagonal,
     breaks = 20, hist.col = "orange", hist.border = "black",
     xlab = "Diagonal")

plot(dmclust2, what = "density", data = bank$Bottom,
     breaks = 20, hist.col = "orange", hist.border = "black",
     xlab = "Espaçamento Inferior")

bimclust.notas <- densityMclust(bank[,c(5,7)], G = 2)
summary(bimclust.notas, parameters = T)

plot(bimclust.notas, what = "density")
points(x = c(8.310602, 10.50842), y = c(141.532478, 139.44966), pch = 19,
       col = c("blue", "green"))
points(x = bank$Bottom, y = bank$Diagonal, col = bank$Status)

plot(bimclust.notas, what = "density",
     type = "image")

plot(bimclust.notas, what = "density",
     type = "persp")

# ==============================================================================
# MCLUST - analise para três grupos
# ==============================================================================

dmclust.G3 <- densityMclust(bank$Diagonal, G = 3)
dmclust2.G3 <- densityMclust(bank$Bottom, G = 3)

plot(dmclust.G3, what = "density", data = bank$Diagonal,
     breaks = 20, hist.col = "orange", hist.border = "black",
     xlab = "Diagonal")

plot(dmclust2.G3, what = "density", data = bank$Bottom,
     breaks = 20, hist.col = "orange", hist.border = "black",
     xlab = "Espaçamento Inferior")

bimclust.notas.G3 <- densityMclust(bank[,c(5,7)], G = 3)
summary(bimclust.notas.G3, parameters = T)

plot(bimclust.notas.G3, what = "density")
points(x = c(8.319196, 8.685407, 10.84104),
       y = c(141.525464, 138.465526, 139.61551),
       col = c("blue", "green", "red"), pch =19)
points(x = bank$Bottom, y = bank$Diagonal, col = bank$Status)

plot(bimclust.notas.G3, what = "density",
     type = "image")

plot(bimclust.notas.G3, what = "density",
     type = "persp")



plot(mclustICL(bank[,c(5,7)]), main = "Critério de Seleção - ICL")
plot(mclustBIC(bank[,c(5,7)]), main = "Critério de Seleção - BIC")

plot(bank$Bottom, bank$Diagonal, col = bank$Status, pch = 16)
#> Os criterios de Maxima Verossimilhanca Integrada e Informação Bayeasiana nos
#> indica que na verdade existem 3 grupos distintos, ao invés de dois. Na
#> prática, quando nós analisamos os gráficos 2D da Diagonal x Espaçamento
#> Inferior, o que nós percebemos é que algumas notas falsas se aproximam
#> bastante das notas verdadeiras no quesito "Espaçamento Inferior", mas acabam
#> destoando na medida da diagonal.
#> Comicamente, os critérios sugerem a seleção de 3 ou 4 (ou mais) grupos, ao
#> invés de 2.


# ==============================================================================
# MCLUST - analise para quatro grupos
# ==============================================================================

dmclust.G4 <- densityMclust(bank$Diagonal, G=4)
dmclust2.G4 <- densityMclust(bank$Bottom, G=4)

plot(dmclust.G4, what = "density", data = bank$Diagonal,
     breaks = 20, hist.col = "orange", hist.border = "black",
     xlab = "Diagonal")

plot(dmclust2.G4, what = "density", data = bank$Bottom,
     breaks = 20, hist.col = "orange", hist.border = "black",
     xlab = "Espaçamento Inferior")


bimclust.notas.G4 <- densityMclust(bank[,c(5,7)], G = 4)
summary(bimclust.notas.G4)
bimclust.notas.G4$parameters

plot(bimclust.notas.G4, what = "density")
points(x = c(8.320762, 8.683507, 10.26555, 11.64726),
       y = c(141.518004, 138.528460, 139.67270, 139.53386),
       col = c("blue", "green", "red", "orange"), pch =19)
points(x = bank$Bottom, y = bank$Diagonal, col = bank$Status)

plot(bimclust.notas.G4, what = "density", type = "image")

plot(bimclust.notas.G4, what = "density", type = "persp")

#> O que é plausível de se pensar diante das análises, é que o grupo formado
#> pelas notas verdadeiras exige um controle de qualidade muito superior às
#> notas falsas, fazendo com que o algoritmo detecte vário grupos para as notas
#> falsas, enquanto agrupa a maioria das notas verdadeiras numa só normal
#> bivariada. A constatação de que as notas falsas tem um controle de qualidade
#> menos rigoroso, parece lógico, afinal, a instituição responsável por imprimir
#> o dinheiro está muito mais preocupada em manter um alto padrão da notas,
#> exatamente para evitar o confundimento com notas falsas.




# ==============================================================================
# Classificação com função logistica
# ==============================================================================

library(gclus)
library(dplyr)
library(pROC)
# install.packages("ResourceSelection")
library(ResourceSelection)

data(bank)
head(bank) #

# ==========================================================
# Ajuste na amostra completa (para comparar o APER)
# ==========================================================
bankmod_full <- glm(Status ~ Length + Left + Right + Bottom + Top + Diagonal,
                    family = binomial(link = 'logit'), data = bank)

summary(bankmod_full)

# Probabilidades preditas e classificação com ponto de corte k = 0.5
bankpred_full <- predict(bankmod_full, newdata = bank, type = 'response')
pred_full <- ifelse(bankpred_full >= 0.5, 1, 0)

(tab.confusao_full <- table(Previsto = pred_full, Real = bank$Status))

acuracia_full <- sum(diag(tab.confusao_full)) / sum(tab.confusao_full)
aper_full <- 1 - acuracia_full
print(paste("Acurácia (Completa):", acuracia_full))
print(paste("APER (Completa):", aper_full))

# ==========================================================
# Divisão Treino/Teste
# ==========================================================
# set.seed(123)
index <- sample(1:nrow(bank), 0.6 * nrow(bank))
bank.tr <- bank[index, ]
bank.ts <- bank[-index, ]

bankmod <- glm(Status ~ Length + Left + Right + Bottom + Top + Diagonal,
               family = binomial(link = 'logit'), data = bank.tr)

summary(bankmod)

# Teste de bondade de ajuste de Hosmer-Lemeshow
hoslem.test(bank.tr$Status, fitted(bankmod), g = 10)

# Predição no conjunto de teste
bankpred <- predict(bankmod, newdata = bank.ts, type = 'response')
pred <- ifelse(bankpred >= 0.5, 1, 0)

(tab.confusao <- table(Previsto = pred, Real = bank.ts$Status))

acuracia <- sum(diag(tab.confusao)) / sum(tab.confusao)
aper_ts <- 1 - acuracia
print(paste("Acurácia (Teste):", acuracia))
print(paste("APER (Teste):", aper_ts))

# Curva ROC e AUC (usando as probabilidades preditas bankpred)
roc_bank <- roc(bank.ts$Status, bankpred)
plot(roc_bank, main = 'Curva ROC - Notas Suíças',
     xlab = 'Especificidade',
     ylab = 'Sensibilidade', col = 'darkblue')

roc_bank$auc









