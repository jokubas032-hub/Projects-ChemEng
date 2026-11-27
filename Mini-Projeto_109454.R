###Pergunta 1

#Alínea 1
dados<-read.csv("https://web.tecnico.ulisboa.pt/paulo.soares/iadme/dados/house_sales.csv")
all(!is.na(dados))
class(dados$PropertyType)
is.character(dados$PropertyType)
table(dados$PropertyType)
length(dados$PropertyType)
dados$PropertyType <- as.factor(dados$PropertyType)
levels(dados$PropertyType)<-c("Multiplex","Single Family","Townhouse")
is.factor(dados$PropertyType)  

#Alínea 2a
dados$DocumentDate <- as.Date(dados$DocumentDate)
class(dados$DocumentDate)
dados$DocumentDate<-format(dados$DocumentDate, "%Y")
names(dados)[names(dados) == "DocumentDate"] <- "YrSale"

#Alínea 2b
dados$YrSale<-as.numeric(dados$YrSale)
dados$Age <- dados$YrSale - pmax(dados$YrBuilt, dados$YrRenovated)
dados$YrBuilt <- NULL
dados$YrRenovated <- NULL
median(dados$Age)
mad(dados$Age)


###Pergunta 3
#Alínea a
x<-c(dados$Bedrooms)
z<-(x-median(x))/mad(x)
summary(z>3)
zmax<-tail(order(z),2)
print(zmax)
R3_1<-c(dados$Bathrooms[zmax[1]],dados$Bedrooms[zmax[1]],dados$LivingArea[(zmax[1])])
R3_2<-c(dados$Bathrooms[zmax[2]],dados$Bedrooms[zmax[2]],dados$LivingArea[(zmax[2])])
print(R3_1)
print(R3_2)

###Pergunta 4
library(GGally)
dados_4<-dados
dados_4$Basement<-NULL
dados_4$PropertyType<-NULL
ggcorr(dados_4)
cor(dados_4, method="spearman")

###Pergunta 5
library(GGally)
library(dplyr)
dados_5<-read.csv("https://web.tecnico.ulisboa.pt/paulo.soares/iadme/dados/house_sales_transf.csv")

semente <- 2951
set.seed(semente)

n <- nrow(dados_5)
teste.index <- sample(n, size = 0.2 * n)

teste <- dados_5[teste.index, ]
treino <- dados_5[-teste.index, ]

#Alínea 1
mod1<-lm(LogAdjSalePrice~.,data=treino)
anv1<-anova(mod1)
print(anv1)
ss<-anv1[["Sum Sq"]]    
SST<-sum(ss)
print(SST)

#Alínea 2
summary(mod1)
confint(mod1, level = 0.95)

#Alínea 3
dadosnovos<-treino
dadosnovos$Basement<-NULL
dadosnovos$PropertyType<-NULL
ggcorr(dadosnovos)
cor(dadosnovos, method="spearman")

#Alínea 4
mod2<-lm(LogAdjSalePrice~.-Bedrooms-Bathrooms,data=treino)

treinonovo <- treino |> filter(LogAdjSalePrice >= 4.5)
mod3<-lm(LogAdjSalePrice~.-Bedrooms-Bathrooms, data=treinonovo)
anv3<-anova(mod3) 
ss<-anv3[["Sum Sq"]]  
SST<-sum(ss)
SSE<-tail(ss,1)
SSR<-SST-SSE
ss[3]/(SST-sum(ss[1:2]))

#Alínea 5
mod4 <- lm(LogAdjSalePrice ~ (. - Bedrooms - Bathrooms - PropertyType)^2,data = treinonovo)
coefs <- summary(mod4)$coefficients
remover <- rownames(coefs)[grepl(":", rownames(coefs))&coefs[,4] > 0.05]
formula_nova <- update(formula(mod4),paste(". ~ . -", paste(remover, collapse=" - ")))
mod5 <- lm(formula_nova, data = treinonovo)
summary(mod5)
deltaR<-summary(mod5)$adj.r.squared-summary(mod1)$adj.r.squared
print(deltaR)

#Alínea 7
pred <- predict(mod5, newdata = teste)
rmse <- sqrt(mean((teste$LogAdjSalePrice - pred)^2))
rmse