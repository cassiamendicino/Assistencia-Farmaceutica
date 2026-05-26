######################################################################################################################################################
################################################      05 DE OUTUBRO DE 2024        ###################################################################
###############################################        TRATAMENTO ILTB QUANTITATIVO POR MM  ##########################################################
##############################################   versao R 4.0.3  ###############################################################
############################################  CASSIA CP MENDICINO  #############################################################
########################################### MY LORDY GIVE-ME STRAING TO CARRY ON ###############################################
################################## SANCTA MARIA, MATER DEI, ORA PRO NOBIS PECCATORIBUS #######################################

#FONTE DE INFORMAÇÕES: 
#RELATORIO SISTEMA DE INFECÇÃO LATENTE PARA TUBERCULOSE (IL-TB) NOMINAIS E SEM FILTRO
#TABELAS DE MUNICÍPIOS PDR 2024 

#ATUALIZAÇÃO QUADRIMESTRALL


library(writexl)#Exportar em Excel
library(lubridate)#convercao da data
library(data.table)
library(readxl) #importar em Excel
library(dplyr) # função %>%"
library(tidyr) #comando pivot_wider
rm(list = ls())

####################################################  IMPORTAÇÃO  #######################################################################################

ILTB<-read_excel("C:/Users/Cássia/Desktop/SES/Bancos_brutos/banco_bruto_ILTB.xlsx")
MUNICIPIOS<-read_excel("C:/Users/Cássia/Desktop/SES/Bancos_brutos/TABELA DE MUNICÍPIOS PDR 2026.xlsx")

MUNICIPIOS<-read_excel("C:/Users/x3996631/Desktop/CÁSSIA/Bancos_brutos/TABELA DE MUNICÍPIOS PDR 2026.xlsx")
ILTB<-read_excel("C:/Users/x3996631/Desktop/CÁSSIA/Bancos_brutos/banco_bruto_ILTB.xlsx")

#################################################### ILTB  #########################################################################
### ALTERAÇÃO DO NOME DA VARIÁVEL   ###
names(ILTB)[names(ILTB)=="Data de início do tratamento atual"]<-"DT_TT_ATUAL" 
names(ILTB)[names(ILTB)=="Data de notificação"]<-"DT_NOTIF"
names(ILTB)[names(ILTB)=="Nome de registro"]<-"Nome_registro"
names(ILTB)[names(ILTB)=="Data de nascimento"]<-"Data_nascimento"
names(ILTB)[names(ILTB)=="Unidade de tratamento inicial - Município"]<-"Município"
names(ILTB)[names(ILTB)=="Unidade de tratamento inicial - Município (Cod. IBGE)"]<-"Cod. IBGE"


### TRATAMENTO DAS DUPLICIDADES: 
ILTB<-unique(ILTB)
  #Criação da variável ID, para exclusão das duplicidades nas notificações
ILTB$ID <- seq_len(nrow(ILTB))
  #Selecionar os registros onde Nome de registro = Data de nascimento = Data.de.início.do.tratamento.atual
ILTB_duplicadas <- ILTB %>%
  filter(duplicated(paste(Nome_registro,Data_nascimento, DT_TT_ATUAL)) | duplicated(paste(Nome_registro,Data_nascimento, DT_TT_ATUAL), fromLast = TRUE))
  #Permanecer a notificação com maior número de informações, NA_counts: variável com a quantidade de Na's em cada linha
ILTB_duplicadas$NA_counts <- rowSums(is.na(ILTB_duplicadas)) 
  #Ordenar por nome e quantidade crescente NA_counts
ILTB_duplicadas<- ILTB_duplicadas[order(ILTB_duplicadas$Nome_registro,ILTB_duplicadas$NA_counts), ] 
  #Excluir a primeira linha para permanecerem as linhas restantes com maior numero de Na's
ILTB_duplicadas<- ILTB_duplicadas[duplicated(ILTB_duplicadas$Nome_registro), ]  
  #Vetor com as notificacoes para serem excluidas:
ILTB_duplicadas_excluir<- unique(ILTB_duplicadas$ID) 
  #Exclusao das notificacoes em duplicidade:
ILTB<-ILTB[!ILTB$ID %in% ILTB_duplicadas_excluir, ] 


###   DATAS ###
ILTB$DT_NOTIF<- as.Date(ILTB$DT_NOTIF, origin = "1899-12-30")
ILTB$MES_ANO <- format(ILTB$DT_NOTIF, "%B/%Y")

###   SELECIONANDO NOTIFICAÇÕES ; considerar os 12 últimos meses, NECESSÁRIO ALTERAR AS DATAS TODO MÊS
ILTB_2025 <- subset(ILTB, DT_NOTIF >= as.Date("2025-03-01"))

 #Seleção das variáveis para o pareamento
ILTB_2025<-ILTB_2025[,c("Município","Medicamentos","MES_ANO")]


##  Separação do banco de acordo com o esquema de tratamento   ##
ILTB_Isoniazida<-subset(ILTB_2025,Medicamentos=="Isoniazida - 6H" |Medicamentos=="Isoniazida - 9H")
ILTB_Rifampicina<-subset(ILTB_2025,Medicamentos=="Rifampicina - 4R")
ILTB_Rifampicina_Isoniazida <-subset(ILTB_2025,Medicamentos=="Rifampicina + Isoniazida - 3RH (dispersíveis pediátricos)")
ILTB_Rifapentina_Isoniazida<-subset(ILTB_2025,Medicamentos=="Rifapentina + Isoniazida - 3HP")


##  ILTB_Isoniazida
  #Total de dispensações/município/mês#
ILTB_Isoniazida<-ILTB_Isoniazida %>% select(-Medicamentos)
ILTB_Isoniazida <- ILTB_Isoniazida %>%
  group_by(Município, MES_ANO) %>%
  summarise(Contagem = n(), .groups = "drop") %>%
  pivot_wider(names_from = MES_ANO, values_from = Contagem, values_fill = 0)
  #Variável URS#
names(MUNICIPIOS)[names(MUNICIPIOS)=="Unidade Regional de Saúde"]<-"URS"
MUNICIPIOS$URS<-gsub("Diamantina", "DIAMANTINA",MUNICIPIOS$URS)
names(MUNICIPIOS)[names(MUNICIPIOS)=="CÓDIGO"]<- "IBGE"
names(MUNICIPIOS)[names(MUNICIPIOS)=="NM_MUNICIP"]<- "Município"
MUNICIPIOS<-MUNICIPIOS[,c("URS","IBGE","Município")]
ILTB_Isoniazida<- merge(ILTB_Isoniazida, MUNICIPIOS, by = c("Município")) 

  #VARIÁVEL "TOTAL"# NECESSÁRIO ATUALIZAR SEMPRE OS 12 ÚLTIMOS MESES
ILTB_Isoniazida <- ILTB_Isoniazida %>%
  mutate(TOTAL = rowSums(select(.,"março/2025","abril/2025","maio/2025","junho/2025","julho/2025","agosto/2025",
                                "setembro/2025","outubro/2025","novembro/2025","dezembro/2025",
                                "janeiro/2026","fevereiro/2026"), na.rm = TRUE))
  #ORDENAÇÃO DAS VARIÁVEIS# 
ILTB_Isoniazida<-ILTB_Isoniazida[,c("URS","IBGE","Município",
                                    "março/2025","abril/2025","maio/2025","junho/2025","julho/2025","agosto/2025",
                                    "setembro/2025","outubro/2025","novembro/2025","dezembro/2025","janeiro/2026",
                                    "fevereiro/2026","TOTAL")]
#ORDENAÇÃO DAS LINHAS#
ILTB_Isoniazida <- ILTB_Isoniazida %>%
  arrange(URS, Município)


##  ILTB_Rifampicina
  #Total de dispensações/município/mês#
ILTB_Rifampicina<-ILTB_Rifampicina %>% select(-Medicamentos)
ILTB_Rifampicina <- ILTB_Rifampicina %>%
  group_by(Município, MES_ANO) %>%
  summarise(Contagem = n(), .groups = "drop") %>%
  pivot_wider(names_from = MES_ANO, values_from = Contagem, values_fill = 0)
  #Variável URS#
ILTB_Rifampicina<- merge(ILTB_Rifampicina, MUNICIPIOS, by = c("Município")) 
  #VARIÁVEL "TOTAL"# NECESSÁRIO ATUALIZAR SEMPRE OS 12 ÚLTIMOS MESES
ILTB_Rifampicina <- ILTB_Rifampicina %>%
  mutate(TOTAL = rowSums(select(.,"março/2025","abril/2025","maio/2025","junho/2025","julho/2025","agosto/2025",
                                "setembro/2025","outubro/2025","novembro/2025","dezembro/2025","janeiro/2026",
                                "fevereiro/2026"), na.rm = TRUE))
#ORDENAÇÃO DAS VARIÁVEIS# NECESSÁRIO ATUALIZAR SEMPRE OS 12 ÚLTIMOS MESES
ILTB_Rifampicina<-ILTB_Rifampicina[,c("URS","IBGE","Município",
                                      "março/2025","abril/2025","maio/2025","junho/2025",
                                      "julho/2025","agosto/2025","setembro/2025","outubro/2025",
                                      "novembro/2025","dezembro/2025","janeiro/2026","fevereiro/2026","TOTAL")]
#ORDENAÇÃO DAS LINHAS#
ILTB_Rifampicina <- ILTB_Rifampicina %>%
  arrange(URS, Município)


##  ILTB_Rifampicina_Isoniazida
#Total de dispensações/município/mês#
ILTB_Rifampicina_Isoniazida<-ILTB_Rifampicina_Isoniazida %>% select(-Medicamentos)
ILTB_Rifampicina_Isoniazida <- ILTB_Rifampicina_Isoniazida %>%
  group_by(Município, MES_ANO) %>%
  summarise(Contagem = n(), .groups = "drop") %>%
  pivot_wider(names_from = MES_ANO, values_from = Contagem, values_fill = 0)
#Variável URS#
ILTB_Rifampicina_Isoniazida<- merge(ILTB_Rifampicina_Isoniazida, MUNICIPIOS, by = c("Município")) 
#VARIÁVEL "TOTAL"#NECESSÁRIO ATUALIZAR SEMPRE OS 12 ÚLTIMOS MESES
ILTB_Rifampicina_Isoniazida <- ILTB_Rifampicina_Isoniazida %>%
  mutate(TOTAL = rowSums(select(.,"março/2025","abril/2025","maio/2025","junho/2025","julho/2025","agosto/2025",
                                "setembro/2025","outubro/2025","novembro/2025","dezembro/2025","janeiro/2026",
                                "fevereiro/2026",), na.rm = TRUE))
#ORDENAÇÃO DAS VARIÁVEIS #NECESSÁRIO ATUALIZAR SEMPRE OS 12 ÚLTIMOS MESES
ILTB_Rifampicina_Isoniazida<-ILTB_Rifampicina_Isoniazida[,c("URS","IBGE","Município",
                                                            "março/2025","abril/2025","maio/2025","junho/2025",
                                                            "julho/2025","agosto/2025","setembro/2025","outubro/2025",
                                                            "novembro/2025","dezembro/2025","janeiro/2026","fevereiro/2026",
                                                            "TOTAL")]
#ORDENAÇÃO DAS LINHAS#
ILTB_Rifampicina_Isoniazida <- ILTB_Rifampicina_Isoniazida %>%
  arrange(URS, Município)


##  ILTB_Rifapentina_Isoniazida
#Total de dispensações/município/mês#
ILTB_Rifapentina_Isoniazida<-ILTB_Rifapentina_Isoniazida %>% select(-Medicamentos)
ILTB_Rifapentina_Isoniazida <- ILTB_Rifapentina_Isoniazida %>%
  group_by(Município, MES_ANO) %>%
  summarise(Contagem = n(), .groups = "drop") %>%
  pivot_wider(names_from = MES_ANO, values_from = Contagem, values_fill = 0)
#Variável URS#
ILTB_Rifapentina_Isoniazida<- merge(ILTB_Rifapentina_Isoniazida, MUNICIPIOS, by = c("Município")) 
#VARIÁVEL "TOTAL"## NECESSÁRIO ATUALIZAR SEMPRE OS 12 ÚLTIMOS MESES
ILTB_Rifapentina_Isoniazida <- ILTB_Rifapentina_Isoniazida %>%
  mutate(TOTAL = rowSums(select(.,"março/2025","abril/2025","maio/2025","junho/2025","julho/2025","agosto/2025",
                                  "setembro/2025","outubro/2025","novembro/2025",
                                "dezembro/2025","janeiro/2026","fevereiro/2026",), na.rm = TRUE))
#ORDENAÇÃO DAS VARIÁVEIS# # NECESSÁRIO ATUALIZAR SEMPRE OS 12 ÚLTIMOS MESES
ILTB_Rifapentina_Isoniazida<-ILTB_Rifapentina_Isoniazida[,c("URS","IBGE","Município",
                                                            "março/2025","abril/2025","maio/2025","junho/2025",
                                                            "julho/2025","agosto/2025","setembro/2025","outubro/2025",
                                                            "novembro/2025","dezembro/2025","janeiro/2026","fevereiro/2026",
                                                            "TOTAL")]
#ORDENAÇÃO DAS LINHAS#
ILTB_Rifapentina_Isoniazida <- ILTB_Rifapentina_Isoniazida %>%
  arrange(URS, Município)



##  EXPORTAÇÃO    ##
write_xlsx(ILTB_Isoniazida, path="C:/Users/Cássia/Desktop/SES/Medicamentos/Estimativa para distribuição de medicamentos/Bancos_tratados/ILTB_Isoniazida.xlsx")
write_xlsx(ILTB_Rifampicina, path="C:/Users/Cássia/Desktop/SES/Medicamentos/Estimativa para distribuição de medicamentos/Bancos_tratados/ILTB_Rifampicina.xlsx")
write_xlsx(ILTB_Rifampicina_Isoniazida, path="C:/Users/Cássia/Desktop/SES/Medicamentos/Estimativa para distribuição de medicamentos/Bancos_tratados/ILTB_Rifampicina_Isoniazida.xlsx")
write_xlsx(ILTB_Rifapentina_Isoniazida, path="C:/Users/Cássia/Desktop/SES/Medicamentos/Estimativa para distribuição de medicamentos/Bancos_tratados/ILTB_Rifapentina_Isoniazida.xlsx")

write_xlsx(ILTB_Isoniazida, path="C:/Users/x3996631/Desktop/CÁSSIA/Medicamentos/Bancos_tratados/ILTB_Isoniazida.xlsx")
write_xlsx(ILTB_Rifampicina, path="C:/Users/x3996631/Desktop/CÁSSIA/Medicamentos/Bancos_tratados/ILTB_Rifampicina.xlsx")
write_xlsx(ILTB_Rifampicina_Isoniazida, path="C:/Users/x3996631/Desktop/CÁSSIA/Medicamentos/Bancos_tratados/ILTB_Rifampicina_Isoniazida.xlsx")
write_xlsx(ILTB_Rifapentina_Isoniazida, path="C:/Users/x3996631/Desktop/CÁSSIA/Medicamentos/Bancos_tratados/ILTB_Rifapentina_Isoniazida.xlsx")


##   AGRUPAR MANUALMENTE CADA BANCO EM ABAS COLAR CABEÇALHO E ENCAMINHAR   ###



##############################################################     END CODE  ######################################################################
#########################################################    07 DE OUTUBRO 2024   ##############################################################
#############################################THANKS GOD MY FATHER - THANS MARY VIRGEM, MY MOTHER ############################


