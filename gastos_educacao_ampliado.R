#Diretorio de trabalho
setwd("C:/Users/00hcr/Documents/POF_17_18")

# Leitura do REGISTRO - DESPESA INDIVIDUAL 
despesa_individual <- readRDS("DESPESA_INDIVIDUAL.rds")
unique(despesa_individual$QUADRO)
class(despesa_individual)
dim(despesa_individual)

#Selecionando apenas as despesas com cursos regulares
library(tidyverse)
cursos_regulares <- despesa_individual %>%
  select("UF", "TIPO_SITUACAO_REG", "COD_UPA", "NUM_DOM", "NUM_UC", "COD_INFORMANTE", "QUADRO", 
         "V9001", "V9002", "V8000","V9011", "V8000_DEFLA", "FATOR_ANUALIZACAO", "PESO_FINAL", 
         "RENDA_TOTAL") %>%
  filter(QUADRO == 49 | QUADRO == 48) %>% #Quadro referente a educ
  filter(grepl("49001", V9001) | grepl("49002", V9001) | grepl("49003", V9001) | 
           grepl("49004", V9001) | grepl("49005", V9001) | grepl("49006", V9001) |
           grepl("49007", V9001) | grepl("48078", V9001) | 
           grepl("48079", V9001))%>% #Despesas com educ basica
  subset(V8000<9999999) #Retirando as despesas com valores ignorados (10000000)
dim(cursos_regulares)
#view(cursos_regulares)

#Substituindo V9011 = NA por V9011 = 1
cursos_regulares$V9011[which(is.na(cursos_regulares$V9011))] <- 1
#view(cursos_regulares)

#Agrupando por UC e sumarizando algumas variaveis
cursos_regulares_ajust <- cursos_regulares %>%
  group_by(COD_UPA, NUM_DOM, NUM_UC) %>%
  summarise(UF = unique(UF), TIPO_SITUACAO_REG = unique(TIPO_SITUACAO_REG),
            GASTOS_CURSO_REGULAR = sum(V8000_DEFLA*V9011*FATOR_ANUALIZACAO), PESO_FINAL = unique(PESO_FINAL),
            RENDA_UC = unique(RENDA_TOTAL)*12)
dim(cursos_regulares_ajust)
#view(cursos_regulares_ajust)

#Selecionando apenas as despesas com cursos extracurriculares
cursos_extra <- despesa_individual %>%
  select("UF", "TIPO_SITUACAO_REG", "COD_UPA", "NUM_DOM", "NUM_UC", "COD_INFORMANTE", "QUADRO", 
         "V9001", "V9002", "V8000","V9011", "V8000_DEFLA", "FATOR_ANUALIZACAO", "PESO_FINAL", 
         "RENDA_TOTAL") %>%
  filter(QUADRO == 49) %>% #Quadro referente a educ
  filter(grepl("49014", V9001) | grepl("49015", V9001) | grepl("49016", V9001) |
           grepl("49017", V9001) | grepl("49018", V9001) | grepl("49022", V9001)) %>% #Despesas com educ basica
  subset(V8000<9999999) #Retirando as despesas com valores ignorados (10000000)
dim(cursos_extra)
#view(cursos_extra)

#Substituindo V9011 = NA por V9011 = 1
cursos_extra$V9011[which(is.na(cursos_extra$V9011))] <- 1
#view(cursos_extra)

#Agrupando por UC e sumarizando algumas variaveis
cursos_extra_ajust <- cursos_extra %>%
  group_by(COD_UPA, NUM_DOM, NUM_UC) %>%
  summarise(UF = unique(UF), TIPO_SITUACAO_REG = unique(TIPO_SITUACAO_REG),
            GASTOS_CURSO_EXTRA = sum(V8000_DEFLA*V9011*FATOR_ANUALIZACAO), PESO_FINAL = unique(PESO_FINAL),
            RENDA_UC = unique(RENDA_TOTAL)*12)
dim(cursos_extra_ajust)
#view(cursos_extra_ajust)

#Selecionando apenas as despesas com cursos livros didaticos
livros_didaticos <- despesa_individual %>%
  select("UF", "TIPO_SITUACAO_REG", "COD_UPA", "NUM_DOM", "NUM_UC", "COD_INFORMANTE", "QUADRO", 
         "V9001", "V9002", "V8000","V9011", "V8000_DEFLA", "FATOR_ANUALIZACAO", "PESO_FINAL", 
         "RENDA_TOTAL") %>%
  filter(QUADRO == 49) %>% #Quadro referente a educ
  filter(grepl("49030", V9001) | grepl("49031", V9001) | grepl("49032", V9001) |
           grepl("49033", V9001)) %>% #Despesas com educ basica
  subset(V8000<9999999) #Retirando as despesas com valores ignorados (10000000)
dim(livros_didaticos)
#view(livros_didaticos)

#Substituindo V9011 = NA por V9011 = 1
livros_didaticos$V9011[which(is.na(livros_didaticos$V9011))] <- 1
#view(livros_didaticos)

#Agrupando por UC e sumarizando algumas variaveis
livros_didaticos_ajust <- livros_didaticos %>%
  group_by(COD_UPA, NUM_DOM, NUM_UC) %>%
  summarise(UF = unique(UF), TIPO_SITUACAO_REG = unique(TIPO_SITUACAO_REG),
            GASTOS_LIVROS_DIDATICOS = sum(V8000_DEFLA*V9011*FATOR_ANUALIZACAO), 
            PESO_FINAL = unique(PESO_FINAL), RENDA_UC = unique(RENDA_TOTAL)*12)
dim(livros_didaticos_ajust)
#view(livros_didaticos_ajust)

#Selecionando apenas as despesas com materiais escolares
material_escolar <- despesa_individual %>%
  select("UF", "TIPO_SITUACAO_REG", "COD_UPA", "NUM_DOM", "NUM_UC", "COD_INFORMANTE", "QUADRO", 
         "V9001", "V9002", "V8000","V9011", "V8000_DEFLA", "FATOR_ANUALIZACAO", "PESO_FINAL", 
         "RENDA_TOTAL") %>%
  filter(QUADRO == 32) %>% #Quadro referente a educ
  subset(V8000<9999999) #Retirando as despesas com valores ignorados (10000000)
dim(material_escolar)
#view(material_escolar)

#Substituindo V9011 = NA por V9011 = 1
material_escolar$V9011[which(is.na(material_escolar$V9011))] <- 1
#view(livros_didaticos)

#Agrupando por UC e sumarizando algumas variaveis
material_escolar_ajust <- material_escolar %>%
  group_by(COD_UPA, NUM_DOM, NUM_UC) %>%
  summarise(UF = unique(UF), TIPO_SITUACAO_REG = unique(TIPO_SITUACAO_REG),
            GASTOS_MATERIAL_ESCOLAR = sum(V8000_DEFLA*V9011*FATOR_ANUALIZACAO), 
            PESO_FINAL = unique(PESO_FINAL), RENDA_UC = unique(RENDA_TOTAL)*12)
dim(material_escolar_ajust)
#view(material_escolar_ajust)

#Selecionando apenas as despesas com ensino superior
ens_superior <- despesa_individual %>%
  select("UF", "TIPO_SITUACAO_REG", "COD_UPA", "NUM_DOM", "NUM_UC", "COD_INFORMANTE", "QUADRO", 
         "V9001", "V9002", "V8000","V9011", "V8000_DEFLA", "FATOR_ANUALIZACAO", "PESO_FINAL", 
         "RENDA_TOTAL") %>%
  filter(QUADRO == 49) %>% #Quadro referente a educ
  filter(grepl("49008", V9001) | grepl("49009", V9001) | grepl("49010", V9001) |
           grepl("49011", V9001) |  grepl("49012", V9001)) %>%
  subset(V8000<9999999) #Retirando as despesas com valores ignorados (10000000)
dim(ens_superior)
#view(ens_superior)

#Substituindo V9011 = NA por V9011 = 1
ens_superior$V9011[which(is.na(ens_superior$V9011))] <- 1
#view(ens_superior)

#Agrupando por UC e sumarizando algumas variaveis
ens_superior_ajust <- ens_superior %>%
  group_by(COD_UPA, NUM_DOM, NUM_UC) %>%
  summarise(UF = unique(UF), TIPO_SITUACAO_REG = unique(TIPO_SITUACAO_REG),
            GASTOS_ENS_SUPERIOR = sum(V8000_DEFLA*V9011*FATOR_ANUALIZACAO), 
            PESO_FINAL = unique(PESO_FINAL), RENDA_UC = unique(RENDA_TOTAL)*12)
dim(ens_superior_ajust)
#view(ens_superior_ajust)

#Juntando as bases
gastos_educ <- full_join(cursos_regulares_ajust, cursos_extra_ajust)
gastos_educ <- full_join(gastos_educ, livros_didaticos_ajust)
gastos_educ <- full_join(gastos_educ, material_escolar_ajust)
gastos_educ <- full_join(gastos_educ, ens_superior_ajust)
dim(gastos_educ)
#view(gastos_educ)

#Substituindo NA por 0
gastos_educ$GASTOS_CURSO_REGULAR[which(is.na(gastos_educ$GASTOS_CURSO_REGULAR))] <- 0
gastos_educ$GASTOS_CURSO_EXTRA[which(is.na(gastos_educ$GASTOS_CURSO_EXTRA))] <- 0
gastos_educ$GASTOS_LIVROS_DIDATICOS[which(is.na(gastos_educ$GASTOS_LIVROS_DIDATICOS))] <- 0
gastos_educ$GASTOS_MATERIAL_ESCOLAR[which(is.na(gastos_educ$GASTOS_MATERIAL_ESCOLAR))] <- 0
gastos_educ$GASTOS_ENS_SUPERIOR[which(is.na(gastos_educ$GASTOS_ENS_SUPERIOR))] <- 0
#view(gastos_educ)

#Selecionando apenas as despesas com educ (de acordo com o codigo - V9001)
#class(dados$V9001)
#dados$V9001 <- as.character(dados$V9001)
#class(dados$V9001)

#dados_educ <- dados %>%
#filter(grepl("3200", V9001) | grepl("32011", V9001) | grepl("32012", V9001) | grepl("32013", V9001) |
#grepl("32014", V9001) | grepl("32022", V9001) | grepl("32023", V9001) | grepl("32024", V9001)
#| grepl("32025", V9001) | grepl("32026", V9001) | grepl("32027", V9001) | grepl("32028", V9001)
#| grepl("32029", V9001) | grepl("32030", V9001) |  grepl("32031", V9001) |  grepl("32032", V9001)
#|  grepl("32034", V9001) |  grepl("32036", V9001) |  grepl("32037", V9001) |  grepl("32045", V9001)
#|  grepl("32046", V9001) |  grepl("32055", V9001) |  grepl("32056", V9001) |  grepl("32058", V9001)
#|  grepl("32060", V9001) | grepl("32061", V9001) | grepl("32062", V9001) | grepl("32066", V9001)
#| grepl("32067", V9001) | grepl("32068", V9001) | grepl("32069", V9001) | grepl("32072", V9001)
#| grepl("32074", V9001) | grepl("32075", V9001) | grepl("32076", V9001) | grepl("32077", V9001)
#| grepl("32078", V9001) | grepl("32082", V9001) | grepl("32084", V9001) | grepl("32085", V9001)
#| grepl("32999", V9001) | grepl("38044", V9001) | grepl("38045", V9001) | grepl("48013", V9001)
#| grepl("48016", V9001) | QUADRO == 49)

# Leitura do REGISTRO - RENDIMENTO DO TRABALHO
rendim_trab <- readRDS("RENDIMENTO_TRABALHO.rds")
rendim_trab <- rendim_trab %>%
  select("UF", "TIPO_SITUACAO_REG", "COD_UPA", "NUM_DOM", "NUM_UC", "COD_INFORMANTE", "V8500", 
         "V8500_DEFLA", "V9011", "FATOR_ANUALIZACAO", "PESO_FINAL", "V5302", "V5303", "V5304", "V5305")
dim(rendim_trab)
#view(rendim_trab)
unique(rendim_trab$V5302)

#Agrupando por Informante e sumarizando algumas variaveis
rendim_trab_ajust <- rendim_trab %>%
  group_by(COD_UPA, NUM_DOM, NUM_UC, COD_INFORMANTE) %>%
  subset(V8500<9999999) %>%
  summarise(UF = unique(UF), TIPO_SITUACAO_REG = unique(TIPO_SITUACAO_REG),
            RENDIM_TRAB = sum(V8500_DEFLA*V9011), PESO_FINAL = unique(PESO_FINAL),
           TRABALHO_FORMAL = ifelse(V5302 == 1 & V5304 == 1 | V5302 == 2 | V5302 == 3 & V5304 == 1 |
                                      V5302 == 4 & V5303 == 1 | V5302 == 4 & V5304 == 1 |
                                      V5302 == 5 & V5305 == 1, 1, 0))
dim(rendim_trab_ajust)
#view(rendim_trab_ajust)
mean(rendim_trab_ajust$TRABALHO_FORMAL)

# Leitura do REGISTRO - OUTROS RENDIMENTOS
outros_rendim <- readRDS("OUTROS_RENDIMENTOS.rds")
outros_rendim <- outros_rendim %>%
  select("UF", "TIPO_SITUACAO_REG", "COD_UPA", "NUM_DOM", "NUM_UC", "COD_INFORMANTE", "V8500", 
         "V8500_DEFLA", "V9011", "FATOR_ANUALIZACAO", "PESO_FINAL") %>%
  subset(V8500<9999999)

#Agrupando por Informante e sumarizando algumas variaveis
outros_rendim_ajust <- outros_rendim %>%
  group_by(COD_UPA, NUM_DOM, NUM_UC, COD_INFORMANTE) %>%
  summarise(UF = unique(UF), TIPO_SITUACAO_REG = unique(TIPO_SITUACAO_REG),
            OUTROS_RENDIM = sum(V8500_DEFLA*V9011), PESO_FINAL = unique(PESO_FINAL))
dim(outros_rendim_ajust)
#view(outros_rendim_ajust)

# Leitura do REGISTRO - MORADOR
morador <- readRDS("MORADOR.rds")
morador_ajust <- morador %>%
  group_by(COD_UPA, NUM_DOM, NUM_UC, COD_INFORMANTE) %>%
  summarise(UF = unique(UF), TIPO_SITUACAO_REG = unique(TIPO_SITUACAO_REG), IDADE = unique(V0403), 
            SEXO = unique(V0404), COR_RACA = unique(V0405), 
            COR_RACA_B = ifelse(V0405 == 1 | V0405 == 3, 1, 0), 
            COR_RACA_P = ifelse(V0405 == 2 | V0405 == 4 | V0405 == 5, 1, 0),
            COR_RACA_NA = ifelse(V0405 == 9, 1, 0),
            ESCOLARIDADE_ATIVO = unique(V0419), ESCOLARIDADE_INATIVO = unique(V0425),
            ANOS_ESTUDO = unique(ANOS_ESTUDO),
            PARENTESCO = unique(V0306), PESO_FINAL = unique(PESO_FINAL), RENDA_UC = RENDA_TOTAL*12)
dim(morador_ajust)
#view(morador_ajust)

morador_ajust2 <- morador %>%
  filter(V0419 < 8 & is.na(V0419)==FALSE) %>% #Filtrando apenas estudantes de educ basica
  group_by(COD_UPA, NUM_DOM, NUM_UC) %>% #Agrupando por UC
  summarise(ESTUDANTES_BASICO = sum(V0415)) #num de estudantes por UC
#view(morador_ajust2)

morador_ajust3 <- morador %>%
  filter(V0419 >= 8 & is.na(V0419)==FALSE) %>% #Filtrando apenas estudantes de ens superior
  group_by(COD_UPA, NUM_DOM, NUM_UC) %>% #Agrupando por UC
  summarise(ESTUDANTES_SUP = sum(V0415)) #num de estudantes por UC
#view(morador_ajust3)

morador_ajust4 <- full_join(morador_ajust2, morador_ajust3)
morador_ajust5 <- inner_join(morador_ajust4, morador_ajust)

dim(morador_ajust4)
dim(morador_ajust5)
#view(morador_ajust5)

#Juntando os data frames
educ_morador <- right_join(gastos_educ, morador_ajust5)
dim(educ_morador)
#view(educ_morador)

educ_rendim_morador <- left_join(educ_morador, rendim_trab_ajust)
educ_rendim_morador <- left_join(educ_rendim_morador, outros_rendim_ajust)
dim(educ_rendim_morador)
#view(educ_rendim_morador)

#Substitunido rendim_trab = NA por 0, outros_rendim = NA por 0 e gastos com educ = NA por 0
#Substituindo ESTUDANTES_BASICO = 0 por NA e ESTUDANTES_SUP = NA por 0
educ_rendim_morador$RENDIM_TRAB[which(is.na(educ_rendim_morador$RENDIM_TRAB))] <- 0
educ_rendim_morador$OUTROS_RENDIM[which(is.na(educ_rendim_morador$OUTROS_RENDIM))] <- 0
educ_rendim_morador$GASTOS_CURSO_REGULAR[which(is.na(educ_rendim_morador$GASTOS_CURSO_REGULAR))] <- 0
educ_rendim_morador$GASTOS_CURSO_EXTRA[which(is.na(educ_rendim_morador$GASTOS_CURSO_EXTRA))] <- 0
educ_rendim_morador$GASTOS_LIVROS_DIDATICOS[which(is.na(educ_rendim_morador$GASTOS_LIVROS_DIDATICOS))] <- 0
educ_rendim_morador$GASTOS_MATERIAL_ESCOLAR[which(is.na(educ_rendim_morador$GASTOS_MATERIAL_ESCOLAR))] <- 0
educ_rendim_morador$GASTOS_ENS_SUPERIOR[which(is.na(educ_rendim_morador$GASTOS_ENS_SUPERIOR))] <- 0
educ_rendim_morador$ESTUDANTES_BASICO[which(is.na(educ_rendim_morador$ESTUDANTES_BASICO))] <- 0
educ_rendim_morador$ESTUDANTES_SUP[which(is.na(educ_rendim_morador$ESTUDANTES_SUP))] <- 0
dim(educ_rendim_morador)
#view(educ_rendim_morador)

sum(is.na(educ_rendim_morador))
sum(is.na(educ_rendim_morador$TRABALHO_FORMAL), is.na(educ_rendim_morador$ESCOLARIDADE_ATIVO), 
    is.na(educ_rendim_morador$ESCOLARIDADE_INATIVO))
unique(educ_rendim_morador$RENDA_UC)

#Criando uma variavel que representa o rendimento total
educ_rendim_morador <- educ_rendim_morador %>%
  mutate(RENDIM_TOTAL = RENDIM_TRAB + OUTROS_RENDIM)
#view(educ_rendim_morador)

################################################

# Arrumando o tipo das variaveis
educ_rendim_morador$COD_UPA <- as.character(educ_rendim_morador$COD_UPA)
educ_rendim_morador$NUM_DOM <- as.character(educ_rendim_morador$NUM_DOM)
educ_rendim_morador$NUM_UC <- as.character(educ_rendim_morador$NUM_UC)
educ_rendim_morador$COD_INFORMANTE <- as.character(educ_rendim_morador$COD_INFORMANTE)
educ_rendim_morador$UF <- as.factor(educ_rendim_morador$UF)
educ_rendim_morador$TIPO_SITUACAO_REG <- as.factor(educ_rendim_morador$TIPO_SITUACAO_REG)
educ_rendim_morador$SEXO <- as.factor(educ_rendim_morador$SEXO)
educ_rendim_morador$PARENTESCO <- as.factor(educ_rendim_morador$PARENTESCO)
educ_rendim_morador$TRABALHO_FORMAL <- as.factor(educ_rendim_morador$TRABALHO_FORMAL)
str(educ_rendim_morador)

#Criando dummies
library(fastDummies)
educ_rendim_morador <- dummy_cols(educ_rendim_morador, "UF")
educ_rendim_morador <- dummy_cols(educ_rendim_morador, "TIPO_SITUACAO_REG")
educ_rendim_morador <- dummy_cols(educ_rendim_morador, "SEXO")
educ_rendim_morador <- dummy_cols(educ_rendim_morador, "PARENTESCO")
#view(educ_rendim_morador)

#Exportar dados
?write.csv
write.table(educ_rendim_morador, file="educ_rendim_morador.csv", sep = ",")
