#Pacotes
library(tidyverse)
library(oaxaca)
library(quantreg)
library(lmtest)
library(orcutt)
library(AER)
library(marginaleffects)
library(tseries)
library(stats)

#Criando a dummy para identificar o estudante
educ_rendim_morador$ESTUDANTE <- ifelse(educ_rendim_morador$ESCOLARIDADE_ATIVO < 8, 1, 0)
educ_rendim_morador$ESTUDANTE <- replace_na(educ_rendim_morador$ESTUDANTE, 0)

#Visualizando a base de dados
view(educ_rendim_morador)
sum(is.na(educ_rendim_morador$ANOS_ESTUDO))

#Sumarizando a variavel PARENTESCO
?table
tab = table(educ_rendim_morador$PARENTESCO[educ_rendim_morador$ESTUDANTE==1])
total = sum(tab)
(tab/total)*100

#Criando variaveis auxiliares na identificacao
estudante_1 <- educ_rendim_morador %>%
  filter(ESTUDANTE == 1 & PARENTESCO == 1) %>%
  group_by(COD_UPA, NUM_DOM, NUM_UC) %>%
  summarise(ESTUDANTE_1 = 1)

estudante_2 <- educ_rendim_morador %>%
  filter(ESTUDANTE == 1 & PARENTESCO == 2) %>%
  group_by(COD_UPA, NUM_DOM, NUM_UC) %>%
  summarise(ESTUDANTE_2 = 1)

estudante_4 <- educ_rendim_morador %>%
  filter(ESTUDANTE == 1 & PARENTESCO == 4) %>%
  group_by(COD_UPA, NUM_DOM, NUM_UC) %>%
  summarise(ESTUDANTE_4 = 1)

estudante_5 <- educ_rendim_morador %>%
  filter(ESTUDANTE == 1 & PARENTESCO == 5) %>%
  group_by(COD_UPA, NUM_DOM, NUM_UC) %>%
  summarise(ESTUDANTE_5 = 1)

estudante_6 <- educ_rendim_morador %>%
  filter(ESTUDANTE == 1 & PARENTESCO == 6) %>%
  group_by(COD_UPA, NUM_DOM, NUM_UC) %>%
  summarise(ESTUDANTE_6 = 1)

#Juntando as bases
educ_rendim_morador <- left_join(educ_rendim_morador, estudante_1)
educ_rendim_morador <- left_join(educ_rendim_morador, estudante_2)
educ_rendim_morador <- left_join(educ_rendim_morador, estudante_4)
educ_rendim_morador <- left_join(educ_rendim_morador, estudante_5)
educ_rendim_morador <- left_join(educ_rendim_morador, estudante_6)

#Substituindo NA por 0
educ_rendim_morador$ESTUDANTE_1 <- replace_na(educ_rendim_morador$ESTUDANTE_1,0)
educ_rendim_morador$ESTUDANTE_2 <- replace_na(educ_rendim_morador$ESTUDANTE_2,0)
educ_rendim_morador$ESTUDANTE_4 <- replace_na(educ_rendim_morador$ESTUDANTE_4,0)
educ_rendim_morador$ESTUDANTE_5 <- replace_na(educ_rendim_morador$ESTUDANTE_5,0)
educ_rendim_morador$ESTUDANTE_6 <- replace_na(educ_rendim_morador$ESTUDANTE_6,0)

#Identificando o pai e a mae para os casos em que O PARENTESCO do ESTUDANTE eh 1,2,4,5 ou 6
aux <- educ_rendim_morador %>%
  mutate(PAI = ifelse((ESTUDANTE_1 == 1 & PARENTESCO == 8 & SEXO == 1|
                        ESTUDANTE_2 == 1 & PARENTESCO == 9 & SEXO == 1 |
                        ESTUDANTE_4 == 1 & PARENTESCO == 1 & SEXO == 1 | 
                        ESTUDANTE_4 == 1 & PARENTESCO == 2 & SEXO == 1 | 
                        ESTUDANTE_5 == 1 & PARENTESCO == 1 & SEXO == 1 |
                        ESTUDANTE_5 == 1 & PARENTESCO == 2 & SEXO == 1 |
                        ESTUDANTE_6 == 1 & PARENTESCO == 1 & SEXO == 1 |
                        ESTUDANTE_6 == 1 & PARENTESCO == 2 & SEXO == 1), 1, 0)) %>%
  mutate(MAE = ifelse((ESTUDANTE_1 == 1 & PARENTESCO == 8 & SEXO == 2|
                        ESTUDANTE_2 == 1 & PARENTESCO == 9 & SEXO == 2 |
                        ESTUDANTE_4 == 1 & PARENTESCO == 1 & SEXO == 2 | 
                        ESTUDANTE_4 == 1 & PARENTESCO == 2 & SEXO == 2 |
                        ESTUDANTE_5 == 1 & PARENTESCO == 1 & SEXO == 2 |
                        ESTUDANTE_5 == 1 & PARENTESCO == 2 & SEXO == 2 |
                        ESTUDANTE_6 == 1 & PARENTESCO == 1 & SEXO == 2 |
                        ESTUDANTE_6 == 1 & PARENTESCO == 2 & SEXO == 2), 1, 0))

#Criando variaveis correspondentes a renda e idade dos pais para os casos em que O PARENTESCO do 
#ESTUDANTE eh 1,2,4,5 ou 6
aux2 <- aux %>%
  filter(ESTUDANTE_1 == 1 | ESTUDANTE_2 == 1 | ESTUDANTE_4 == 1 | ESTUDANTE_5 == 1 |
           ESTUDANTE_6 == 1) %>%
  mutate(IDADE_PAI = ifelse(PAI == 1, IDADE, 0), IDADE_MAE = ifelse(MAE == 1, IDADE, 0),
    REND_PAI = ifelse(PAI == 1, RENDIM_TOTAL, 0), REND_MAE = ifelse(MAE == 1, RENDIM_TOTAL,0),
    ANOS_ESTUDO_PAI = ifelse(PAI == 1, ANOS_ESTUDO, 0), ANOS_ESTUDO_MAE = 
      ifelse(MAE == 1, ANOS_ESTUDO, 0)) %>%
  group_by(COD_UPA, NUM_DOM, NUM_UC) %>%
  summarise(IDADE_PAI = max(unique(IDADE_PAI)), IDADE_MAE = max(unique(IDADE_MAE)),
            REND_PAI = max(unique(REND_PAI)), REND_MAE = max(unique(REND_MAE)), 
            ANOS_ESTUDO_PAI = max(unique(ANOS_ESTUDO_PAI)), ANOS_ESTUDO_MAE = 
              max(unique(ANOS_ESTUDO_MAE)))

#Juntando as bases
aux2 <- left_join(aux,aux2)

#Identificando os pais para os demais casos
aux3 <- aux %>%
  filter(ESTUDANTE_1 == 0 & ESTUDANTE_2 == 0 & ESTUDANTE_4 == 0 & ESTUDANTE_5 == 0 &
           ESTUDANTE_6 == 0) %>%
  filter(SEXO == 1) %>%
  group_by(COD_UPA, NUM_DOM, NUM_UC) %>%
  summarise(idade_max_homem = max(unique(IDADE)))

aux4 <- aux %>%
  filter(ESTUDANTE_1 == 0 & ESTUDANTE_2 == 0 & ESTUDANTE_4 == 0 & ESTUDANTE_5 == 0 &
           ESTUDANTE_6 == 0) %>%
  filter(SEXO == 2) %>%
  group_by(COD_UPA, NUM_DOM, NUM_UC) %>%
  summarise(idade_max_mulher = max(unique(IDADE)))
  
aux5 <- full_join(aux3, aux4)

aux5 <- aux5 %>%
  filter(idade_max_homem >= 25 &  idade_max_homem <= 65 & idade_max_mulher >= 25 & 
           idade_max_mulher <=65) %>%
  mutate(IDADE_PAI = unique(idade_max_homem), IDADE_MAE = unique(idade_max_mulher)) %>%
  filter(abs(IDADE_PAI - IDADE_MAE ) <= 10)

#Juntando as bases do caso ii)
base <- inner_join(educ_rendim_morador, aux5)

# Renda e anos de estudo dos pais para os demais casos
base$REND_PAI <- ifelse(base$IDADE == base$idade_max_homem & base$SEXO == 1, base$RENDIM_TOTAL, 0)
base$REND_MAE <- ifelse(base$IDADE == base$idade_max_mulher & base$SEXO == 2, base$RENDIM_TOTAL, 0)
base$ANOS_ESTUDO_PAI <- ifelse(base$IDADE == base$idade_max_homem & base$SEXO == 1, base$ANOS_ESTUDO, 0)
base$ANOS_ESTUDO_MAE <- ifelse(base$IDADE == base$idade_max_mulher & base$SEXO == 2, base$ANOS_ESTUDO, 0)

#Juntando as bases de ambos os casos
base <- right_join(base,aux2)

#Filtrandoidade dos pais maior do que zero
base <- base %>%
  filter(IDADE_PAI >= 0, IDADE_MAE >= 0)

#Substituindo ESCOLARIDADE = NA por 0
base$ESCOLARIDADE_ATIVO[which(is.na(base$ESCOLARIDADE_ATIVO))] <- 0
base$ESCOLARIDADE_INATIVO[which(is.na(base$ESCOLARIDADE_INATIVO))] <- 0

#Ajustando a base e sumarizando as variveis a serem utilizadas no modelo
base_ajust <- base %>%
  group_by(COD_UPA, NUM_DOM, NUM_UC) %>%
  summarise(UF = unique(UF), PESO =  unique(PESO_FINAL), GASTOS = sum(unique(GASTOS_CURSO_REGULAR), 
                                                                      unique(GASTOS_CURSO_EXTRA), 
                                                                      unique(GASTOS_LIVROS_DIDATICOS), 
                                                                      unique(GASTOS_MATERIAL_ESCOLAR)), 
            TIPO_SITUACAO_REG = unique(TIPO_SITUACAO_REG), ANOS_ESTUDO_MAX = max(unique(ANOS_ESTUDO)),
            RENDA_UC = unique(RENDA_UC),
            CURSO_SUPERIOR_ATIVO = ifelse(max(ESCOLARIDADE_ATIVO) > 7,1,0), 
            CURSO_SUPERIOR_INATIVO = ifelse(max(ESCOLARIDADE_INATIVO) > 7,
                                    1, 0), ESTUDANTES_BASICO = unique(ESTUDANTES_BASICO),
            ESTUDANTES = sum(unique(ESTUDANTES_BASICO), unique(ESTUDANTES_SUP)),
            IDADE_PAI = unique(IDADE_PAI), IDADE_MAE = unique(IDADE_MAE),
            REND_PAI = sum(unique(REND_PAI)), REND_MAE = sum(unique(REND_MAE)),
            ANOS_ESTUDO_PAI = unique(ANOS_ESTUDO_PAI), ANOS_ESTUDO_MAE = unique(ANOS_ESTUDO_MAE),
            RAZAO = as.numeric((unique(REND_MAE)/(unique(REND_MAE)+unique(REND_PAI))))) %>%
  filter(abs(IDADE_PAI - IDADE_MAE) <= 10) %>%
  filter(ESTUDANTES_BASICO > 0)

#Transformando TIPO_SITUACAO_REG em 0/1
base_ajust$TIPO_SITUACAO_REG <- ifelse(base_ajust$TIPO_SITUACAO_REG == 2, 1, 0)

#Visualizando a base
view(base_ajust)

#Criando dummies de estado
library(fastDummies)
base_ajust <- dummy_cols(base_ajust, "UF")
view(base_ajust)

#Exportar dados
?write.csv
write.table(base_ajust, file="base_pof.educ.csv", sep = ",")
###################################################################################################

#----------------------------------------------------------------------

## Modelo 1 - Oaxaca-Blinder ## 
?oaxaca
ob_mod_1 <- oaxaca(formula = GASTOS ~ TIPO_SITUACAO_REG + ANOS_ESTUDO + RENDA_UC + 
                     CURSO_SUPERIOR + IDADE_PAI + IDADE_MAE| BARGANHA, 
                 data = base_ajust, group.weights = 0)

summary(ob_mod_1)

ob_mod_2 <- oaxaca(formula = GASTOS ~ RENDA_UC | BARGANHA, 
                 data = base_ajust, group.weights = 0)
summary(ob_mod_2)


## Modelo 2 - MQO ##
base_ajust  <- base_ajust %>%
  filter(RENDA_UC > 0)

log <- lm(formula = log(GASTOS + 1) ~ log(RENDA_UC) + TIPO_SITUACAO_REG + ANOS_ESTUDO_PAI +
              ANOS_ESTUDO_MAE + CURSO_SUPERIOR_ATIVO + CURSO_SUPERIOR_INATIVO +
              IDADE_PAI + IDADE_
            data = base_ajust, weights = PESO)

summary(log)

#--------------------------------------------------------------------------------------------------

## Modelo 3 - Regressao quantilica nos gastos ##
log_rq <- rq(formula = log(GASTOS + 1) ~ log(RENDA_UC) + TIPO_SITUACAO_REG + ANOS_ESTUDO_PAI + 
                 ANOS_ESTUDO_MAE + CURSO_SUPERIOR_ATIVO + CURSO_SUPERIOR_ATIVO + IDADE_PAI + 
                IDADE_MAE + ESTUDANTES + 
                 UF_11 + UF_12 + UF_13 + UF_14 + UF_15 + UF_16 + 
                 UF_17 + UF_21 + UF_22 + UF_23 + UF_24 + UF_25 + UF_26 + UF_27 + UF_28 +
                 UF_29 + UF_31 + UF_32 + UF_33 + UF_35 + UF_41 + UF_43 + UF_50 + UF_51 +
                 UF_52 + UF_53 + RAZAO, tau = c(0.25, 0.5, 0.75, 0.9),
               data = base_ajust, weights = PESO)
summary(log_rq)

#--------------------------------------------------------------------------------------------------

## Modelo 4 - Tobit ##
?tobit
tobit_log <- tobit(formula = log(GASTOS+1) ~ log(RENDA_UC) + TIPO_SITUACAO_REG + ANOS_ESTUDO_PAI + 
            ANOS_ESTUDO_MAE + CURSO_SUPERIOR_ATIVO + CURSO_SUPERIOR_INATIVO +
            IDADE_PAI + IDADE_MAE + ESTUDANTES + UF_11 + UF_12 + UF_13 + UF_14 + UF_15 + UF_16 + 
            UF_17 + UF_21 + UF_22 + UF_23 + UF_24 + UF_25 + UF_26 + UF_27 + UF_28 +
            UF_29 + UF_31 + UF_32 + UF_33 + UF_35 + UF_41 + UF_43 + UF_50 + UF_51 +
            UF_52 + UF_53 + RAZAO, 
          data = base_ajust, left = 0, weight = PESO, x = TRUE)
summary(tobit_log)

#Efeito marginal na media
me <- pnorm(sum(apply(tobit_log$x,2,FUN=mean) * tobit_log$coef)/tobit_log$scale) * 
  tobit_log$coef[-1]
me

#Plot dos efeitos marginais por niveis das variaveis explicativas
library(ggeffects)
?ggpredict
ggpredict(tobit_log, "ANOS_ESTUDO_MAE")
plot(ggpredict(tobit_log, "ANOS_ESTUDO_MAE"))
plot(ggpredict(tobit_log, "RENDA_UC"))
plot(ggpredict(tobit_log, "IDADE_MAE"))
plot(ggpredict(tobit_log, "RAZAO"))

#Teste de Normalidade dos residuos
?survreg
res_log <- residuals(tobit_log)
jarque.bera.test(res_log)

hist(res_log, breaks = 50)

#Teste de Normalidade do ln dos Gastos
?jarque.bera.test
jarque.bera.test(log(base_ajust$GASTOS+1))
hist(log(base_ajust$GASTOS+1))

#--------------------------------------------------------------------------------------------------

## Modelo 5 - Tobit filtrando GASTOS > 0 ##
base_gastos <- base_ajust %>%
  filter(GASTOS > 0)

tobit_log2 <- tobit(formula = log(GASTOS+1) ~ log(RENDA_UC) + TIPO_SITUACAO_REG + ANOS_ESTUDO_PAI + 
                     ANOS_ESTUDO_MAE + CURSO_SUPERIOR_ATIVO + CURSO_SUPERIOR_INATIVO +
                     IDADE_PAI + IDADE_MAE + ESTUDANTES + UF_11 + UF_12 + UF_13 + UF_14 + UF_15 + 
                      UF_16 + UF_17 + UF_21 + UF_22 + UF_23 + UF_24 + UF_25 + UF_26 + UF_27 + UF_28 +
                     UF_29 + UF_31 + UF_32 + UF_33 + UF_35 + UF_41 + UF_43 + UF_50 + UF_51 +
                     UF_52 + UF_53 + RAZAO, 
                   data = base_gastos, weights = PESO, left = 0)
summary(tobit_log2)

#Teste de Normalidade dos residuos
?survreg
res_log2 <- residuals(tobit_log2)
jarque.bera.test(res_log2)

#Teste de Normalidade do ln dos Gastos
?jarque.bera.test
jarque.bera.test(log(base_gastos$GASTOS+1))
hist(log(base_gastos$GASTOS+1))

#####################################################################################################

## Modelo 6 - Regressao quantilica na renda ##

base_rq <- base_ajust %>%
  arrange(RENDA_UC) #ordenando pela renda (crescente)

# 25% #
base_rq1 <- base_rq[0:3322,]
rq1 <- lm(GASTOS/RENDA_UC ~ log(RENDA_UC) + TIPO_SITUACAO_REG + ANOS_ESTUDO + CURSO_SUPERIOR_ATIVO +
     CURSO_SUPERIOR_INATIVO +
     IDADE_PAI + IDADE_MAE + ESTUDANTES + UF_11 + UF_12 + UF_13 + UF_14 + UF_15 + UF_16 + 
     UF_17 + UF_21 + UF_22 + UF_23 + UF_24 + UF_25 + UF_26 + UF_27 + UF_28 +
     UF_29 + UF_31 + UF_32 + UF_33 + UF_35 + UF_41 + UF_43 + UF_50 + UF_51 +
     UF_52 + UF_53 + RAZAO, 
   data = base_rq1, weights = PESO)
summary(rq1)

# 50 % #
base_rq2 <- base_rq[0:6645,]
rq2 <- lm(GASTOS/RENDA_UC ~ log(RENDA_UC) + TIPO_SITUACAO_REG + ANOS_ESTUDO + CURSO_SUPERIOR_ATIVO +
            CURSO_SUPERIOR_INATIVO +
            IDADE_PAI + IDADE_MAE + ESTUDANTES + UF_11 + UF_12 + UF_13 + UF_14 + UF_15 + UF_16 + 
            UF_17 + UF_21 + UF_22 + UF_23 + UF_24 + UF_25 + UF_26 + UF_27 + UF_28 +
            UF_29 + UF_31 + UF_32 + UF_33 + UF_35 + UF_41 + UF_43 + UF_50 + UF_51 +
            UF_52 + UF_53 + RAZAO, 
          data = base_rq2, weights = PESO)
summary(rq2)

# 75% #
base_rq3 <- base_rq[0:9967,]
rq3 <- lm(GASTOS/RENDA_UC ~ log(RENDA_UC) + TIPO_SITUACAO_REG + ANOS_ESTUDO + CURSO_SUPERIOR_ATIVO +
            CURSO_SUPERIOR_INATIVO +
            IDADE_PAI + IDADE_MAE + ESTUDANTES + UF_11 + UF_12 + UF_13 + UF_14 + UF_15 + UF_16 + 
            UF_17 + UF_21 + UF_22 + UF_23 + UF_24 + UF_25 + UF_26 + UF_27 + UF_28 +
            UF_29 + UF_31 + UF_32 + UF_33 + UF_35 + UF_41 + UF_43 + UF_50 + UF_51 +
            UF_52 + UF_53 + RAZAO, 
          data = base_rq3, weights = PESO)
summary(rq3)
