###Script 01 - Análise da Estacionariedade da Série e outros testes
#(dados ANA - estação Oratório)

library(tidyverse)
library(readxl)

## Inserir nome do arquivo aqui
nome_arquivo <- "2241004_Chuvas excel.xlsx"

dados_brutos <- read_excel(nome_arquivo, skip = 13)
View(dados_brutos)

### 1: ORGANIZAÇÃO DOS DADOS
#Foram filtrados os dados de interesse, precipitação 
#selecionando aqueles com nível de consistência=2, quando disponível
dados<- as.data.frame(dados_brutos) %>% #bdjlsa
  filter(year(Data) > 2005 | NivelConsistencia == 2) %>% #nível disponível apenas depois de 2005
  select(Data,Chuva01:Chuva31) %>% #selecionando todos os dias do mês
  pivot_longer(values_to = "Prec", names_to= "Dia", cols = Chuva01:Chuva31) %>% #botando em formato longo
  mutate(Dia = str_remove(Dia, "Chuva"),Mes=month(Data),Ano=year(Data), Data=NULL) %>% #registrando valores das datas
  mutate(Data=ISOdate(Ano,Mes,Dia,0,0,0)) %>% #salvando formato em data completa
  filter(day(Data) <= days_in_month(Data))
View(dados) 

##Cálculo de dados ausentes por ano
ausentes <- dados %>%
  group_by(Ano) %>%
  summarise(Porcentagem_NA = round(sum(is.na(Prec) / n()) * 100 ,digits=2))# Porcentagem de NA
View(ausentes)

##Extração da maior precipitação diária por ano
maximos <-  
  dados %>% 
  group_by(Ano) %>% 
  reframe(Pmax = max(Prec,na.rm=T))
View(maximos)

#----------------------------------------------------------------------------------------

### 2: TESTES DE HIPÓTESE
## Teste de Pettitt
# Verifica se há mudança brusca nos dados, ou seja, um ponto de descontinuidade na série.

# Hipóteses do teste
# H0: Não há mudança (um ponto de descontinuidade) na série.
# H1: Há mudança (um ponto de descontinuidade) da série.

# Verificando quebra de estrutura na série temporal:
resultado_pettitt <- maximos$Pmax %>% 
  trend::pettitt.test() %>% 
  print()

# Observando em que ano se encontra a quebra estrutural:
ano_da_quebra<-maximos$Ano[resultado_pettitt$estimate] %>% 
  print()

# Separando a série em 2 períodos a partir do ano da quebra
antigo<-maximos %>% 
  filter(maximos$Ano<=ano_da_quebra)
recente<-maximos %>% 
  filter(maximos$Ano>ano_da_quebra)

#----------------------------------------------------------------------------------------

## Teste T-student -
resultado_tstudent<-t.test(antigo$Pmax, recente$Pmax) %>% 
  print()

#Hipótese nula do teste é que as médias das amostra são iguais
#Hipótese alternativa é que as médias da amostras são diferentes.

#Nota:    O teste-t de Welch é uma adaptação do teste t de Student, 
#que é mais confiável quando as duas amostras têm variâncias desiguais 
#e tamanhos de amostra desiguais. O teste-t padrão do R utiliza essa variação do teste-t.
#Era uma prática usual testar se as variâncias das amostras eram semelhantes ou não 
#antes de aplicar o teste-t.
#Por isso o padrão do R é que o teste-t já seja feito dessa forma.

#----------------------------------------------------------------

#Teste F-Snedecor 
resultado_fsnedecor<-var.test(antigo$Pmax, recente$Pmax, alternative = "two.sided") %>% 
  print()

#Hipótese nula do teste é que as variâncias das mesmas são estatisticamente semelhantes
#Hipótese alternativa é que as variâncias são diferentes

#---------------------------------------------------------------

### 3: ANÁLISE DE TENDÊNCIA

## Teste de Mann Kendall 
# utilizado para determinar se uma série temporal possui uma tendência de 
# alteração (aumento ou diminuição) estatisticamente significativa.

# Hipóteses do teste
# H0 (hipótese nula):  Não há tendência presente nos dados.
# H1 (hipótese alternativa):  Há tendência nos dados. A tendência pode ser positiva ou negativa.
# Se o valor p do teste for inferior a algum nível de significância (Ex.: 1%, 5% e 10%), 
# então há evidência estatisticamente significativa de que uma tendência está presente nos dados da série temporal.

#1-Análise de tendência do período completo

resultado_mann_kendal<- trend::mk.test(maximos$Pmax) %>% 
  print()   #ver p-valor

resultado_estimador_sen <- maximos$Pmax %>% 
  trend::sens.slope(conf.level = 0.95) %>% #Estimator de Sen- Magnitude da tendência.
  print()

#GRAFICO DE TENDENCIA DO PERIODO TODO
library(dplyr)
library(ggplot2)

grafico_tendencia <- maximos %>% 
  ggplot2::ggplot() + 
  aes(x = Ano, y = Pmax) + 
  geom_line(color = 'steelblue', linetype = 1, lwd = 1) + 
  geom_smooth(aes( 
    colour = 'Linha de tendência'), 
    method = lm, # Para method = lm estamos definindo que queremos uma reta de regressão linear. 
    fill='darksalmon',se=F)+
  theme_minimal(base_size = 18) + 
  scale_y_continuous('Precipitação (mm/dia)',
                     limits = c(40,200), 
                     breaks = seq(40,200, 50)) + 
  scale_x_continuous(' ', limits = c(1960,2024),
                     breaks = seq(1960, 2024,20))+
  labs(colour = NULL) + theme(legend.position=c(0.74, 0.1)) 

grafico_tendencia + 
  geom_label(aes(x = 1960,
                 y =150,
                 hjust = 0, 
                 vjust = 0, 
                 label = paste('Slope =',round(S$estimates, 7),'mm/ano','\n', #S$estimates retorna o coeficiente angular
                               'p-value =',round(S$p.value, 7))), #printa o p-valor também
             label.size = NA, fill = NA)

#2-Análise de tendência de dois períodos
sen_antigo <- antigo$Pmax %>% 
  trend::sens.slope(conf.level = 0.95) %>% 
  print()
sen_recente <- recente$Pmax %>% 
  trend::sens.slope(conf.level = 0.95) %>% 
  print()


#GRAFICO DE TENDÊNCIA DE DOIS PERIODOS

grafico_tendencia_dois_periodos <- maximos %>% 
  ggplot2::ggplot() + 
  aes(x = Ano, y = Pmax) + 
  geom_line(color = 'steelblue', linetype = 1, lwd = 1) + 
  geom_smooth(data = filter(maximos, Ano <= 1986), method = lm, se = FALSE, color = "darkred", lwd = 1) +
  geom_smooth(data = filter(maximos, Ano > 1986), method = lm, se = FALSE, color = "darkgreen", lwd = 1) +
  geom_label(aes(x = 1970,
                 y =45,
                 hjust = 0, 
                 vjust = 0, 
                 label = paste('Slope =',round(sen_antigo$estimates, 7),'mm/ano','\n', #S$estimates retorna o coeficiente angular
                               'p-value =',round(sen_antigo$p.value, 7) #printa o p-valor também
                 )), 
             label.size = NA, fill = NA)+
  geom_label(aes(x = 1990,
                 y =175,
                 hjust = 0, 
                 vjust = 0, 
                 label = paste('Slope =',round(sen_recente$estimates, 7),'mm/ano','\n',
                               'p-value =',round(sen_recente$p.value, 7))), 
             label.size = NA, fill = NA)

grafico_tendencia_dois_periodos

#--------------------------------------------------------------------------------------------

### 4: Estacionariedade da Série
library(urca)
# Hipóteses do teste ADF
# H0 (hipótese nula): a série é não estacionária 
# H1 (hipótese alternativa):  a série é estacionária
resultado_teste_ADF<- ur.df(maximos$Pmax,type="trend") 
summary(resultado_teste_ADF)
#Se o valor da estatística for mais negativo que o adotado, rejeita a hipótese nula.

# Hipóteses do teste KPSS
# H0 (hipótese nula): a série é estacionária (com ou sem tendência determinística)
# H1 (hipótese alternativa):  a série é não estacionária
resultado_teste_KPSS<-ur.kpss(maximos$Pmax,type="tau")
summary(resultado_teste_KPSS)
#Se o valor da estatística for maior que o valor crítico, rejeita a hipótese nula.


