###Script 01 - Tutorial de Elaboração de Equações IDF 


### 1: Importação de dados (padrão INMET)

# Coleta e organização dos dados
library(tidyverse)
library(readr)

dados_max<- read_delim("seus_dados.csv", #substituir "seus_dados.csv" com o nome do arquivo que contém sua base de dados
                       delim = ";", escape_double = FALSE, col_types = cols(`Data Medicao` = col_date(format = "%Y-%m-%d"), 
                                                                            `PRECIPITACAO TOTAL, DIARIO (AUT)(mm)` = col_double()), 
                       locale = locale(decimal_mark = ",", grouping_mark = "."), 
                       trim_ws = TRUE, skip = 10) %>% 
  mutate("...3"=NULL) %>% #eliminação da última coluna vazia
  rename(Data=`Data Medicao`, Prec=`PRECIPITACAO TOTAL, DIARIO (AUT)(mm)`) %>% #mudança dos nomes das colunas
  na.omit()    #NAs atrapalham a comparação entre valores, pode dar erro ao usar a função nativa "max"
View(dados_max) #visualização dos dados

#OBS: essa importação foi organizada com base na formatação das planilhas (em formato .csv) disponibilizadas 
#pelo Instituto Nacional de Meteorologia (INMET), na qual as 10 primeiras linhas são informações 
#da estação meteorológica, e os dados estão dispostos nas demais linhas, em 2 colunas: 
#data e precipitação. para outros formatos de base de dados basta adaptar essa importação.

#Série de máxima precipitação diária anual
max_diario<- dados_max %>% 
  group_by(year(Data)) %>% 
  summarise(Prec=max(Prec)) %>% #para a metodologia IDF, usamos apenas os máximos anuais
  rename(Ano=`year(Data)`)
View(max_diario)

#----------------------------------------------------------------------------------------

### 2: Estacionariedade da série

#Primeiro verificamos se existe tendência nos dados
# Hipóteses do teste Man-Kendall
# H0 (hipótese nula):  Não há tendência presente nos dados.
# H1 (hipótese alternativa):  Há tendência nos dados. A tendência pode ser positiva ou negativa.
library(trend)
trend::mk.test(max_diario$Prec)
#interpretação: se o p-valor for menor do que o nível de significância, tem evidência para rejeitar a hipótese nula

#Dependendo do resultado do teste de Man-Kendall, insere-se a informação da presença de tendência 
#na série de dados, para o cálculo dos testes a seguir,
#através dos atributos "type"

# Hipóteses do teste ADF
# H0 (hipótese nula): a série é não estacionária 
# H1 (hipótese alternativa):  a série é estacionária
library(urca)
teste_ADF<- ur.df(max_diario$Prec,type="drift") #caso haja tendência, type="trend"
teste_ADF
summary(teste_ADF)
# o valor da estatística do teste é comparada ao valor de tau, no nível de 
#significância adotado (1%,5% ou 10%). 
#interpretação: Se o valor da estatística for menor que o valor crítico, rejeita a hipótese nula.

# Hipóteses do teste KPSS
# H0 (hipótese nula): a série é estacionária (com ou sem tendência determinística)
# H1 (hipótese alternativa):  a série é não estacionária
teste_KPSS<-ur.kpss(max_diario$Prec,type="mu") #caso haja tendência, type= "tau"
summary(teste_KPSS)
#interpretação: Se o valor da estatística for maior que o valor crítico, rejeita a hipótese nula.

#----------------------------------------------------------------------------------------

### 3: Distribuição em função de probabilidade

#Distribuição dos valores extremos 
library(extRemes)
(fitGEV <- fevd(max_diario$Prec, 
                type="Gumbel",       #Tipo escolhido: distribuição de gumbel
                method = c("MLE"),    #MLE = Método de máxima verossimilhança.
                units ="mm",          
                time.units = "days")) #medição de dados diários 

#Calcular a precipitação associada aos TR 
(precipitacao <- return.level(fitGEV, #encontra tempos de retorno (objeto do tipo return level!)
                              do.ci = FALSE, 
                              return.period = c(2, 5, 10, 25, 30, 40, 50, 100))) #aqui pode arbitrar os TR
plot(fitGEV, #avaliação gráfica do ajuste (opcional)
     type = "density", #gráfico de densidade
     main = "Ajuste da Distribuição Gumbel aos Dados de Precipitação",
     col = "black",          # curva empírica em preto
     col.line = "blue",      # curva modelada em azul
     lty.line = 2,          # linha tracejada para o modelo
     lwd = 1,               # espessura das linhas
     show.hist = FALSE,     # não mostrar histograma
     legend.text = NULL)  # texto da legenda

#----------------------------------------------------------------------------------------

### 4: Verificação do ajuste estatístico (teste Kolmogorov-Smirnov: ks.test)

# Extrair os parâmetros ajustados em fitGEV anteriormente
mu  <- fitGEV$results$par["location"]  #extraindo o parâmetro de locação usado em gumbel
sigma <- fitGEV$results$par["scale"]   #extraindo o parâmetro de escala

# Função de CDF da distribuição de Gumbel
library(evd)
pgumbel_custom <- function(q) {
  evd::pgumbel(q, loc = mu, scale = sigma) #criando uma gumbel usando os parâmetros extraídos acima 
}

# Teste de aderência (ks test)
resultado <- ks.test(max_diario$Prec, pgumbel_custom) %>% #Comparando dados com a função de gumbel
  print()

#hipótese nula (H0) postula que as duas amostras são provenientes da mesma distribuição
#hipótese alternativa (H1) sugere que elas vêm de distribuições diferentes.

#interpretação: se p-valor abaixo do nível de significancia, tem evidência para rejeitar h0
#obs: pode apresentar mensagem de aviso por conter observações repetidas (2 ou mais valores iguais)

#----------------------------------------------------------------------------------------

### 5: Cálculo das Curvas IDF

# Precipitação diária de acordo com TR (resultado de gumbel)
tabela_prec<- precipitacao %>% 
  tibble() %>% 
  mutate(TR=c(2, 5, 10, 25, 30, 40, 50, 100)) %>%  #criando vetor com os tempos de retorno
  rename(P=".")%>% 
  pivot_wider(names_from = TR,values_from = P)
View(tabela_prec)

# Cálculo dos valores de intensidade pelos coeficientes de segregação:
#Baseado no método de desagregação das chuvas, a intensidade é dada por: 
#I= Prec(gumbel)*[c*60/td];  -------------------- (Eq. 1)
#onde:
#Prec(gumbel) -> é o valor de precipitação retornado da distribuição de Gumbel
#onde c -> coeficientes de segregação das chuvas (CETESB, 1986)
#td -> tempo de duração 

coef_seg<-tibble(TR=c(0.12047*60/5,0.19133*60/10,0.322927*60/25,0.35431*60/30, #calculado o segundo termo da Eq.1: [c*60/td]
                      0.4788*60/60,0.8208*60/360,0.969*60/720,1.14*60/1440))   

intensidade<-as.matrix(coef_seg)%*%as.matrix(tabela_prec) %>% #resultado acima multiplicado pelo primeiro termo "Prec(gumbel)"
  as.data.frame() %>% 
  mutate(duracao=c(5,10,25,30,60,360,720,1440)) #tempos de duração, conforme coeficientes da CETESB
View(intensidade)
write.table(x=intensidade,file="Tabela valores observados.csv",row.names=FALSE,dec=",",sep=";")

#----------------------------------------------------------------------------------------

### 6: Cálculo dos coeficientes da Equação IDF

#Ajustando formato para planilha longa (pivotando o conteudo acima)
dados_obs<-intensidade %>% 
  pivot_longer(cols= `2`:`100`) %>% 
  rename(retorno=`name`,i=value) %>% 
  mutate(retorno=as.numeric(retorno))
View(dados_obs) #dados observados

#Usando a função nls() para estimar os valores dos coeficientes a, b, c e d:
library(nls2) #non-linear least-squares
MMQ <- nls(i ~ (a * retorno^b) / (duracao + c)^d, data = dados_obs,
           start = list(a = 100, b = 1, c = 1, d = 1)) #algoritmo default p/ convergir é gauss-newton
MMQ
modelr::rsquare(MMQ, dados_obs)
#avaliar o ajuste dos coeficientes da equação IDF pelo resultado do MMQ

#----------------------------------------------------------------------------------------

