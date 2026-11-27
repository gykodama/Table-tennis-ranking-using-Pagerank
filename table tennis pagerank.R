library(httr)
library(jsonlite)
library(dplyr)
library(tidyverse)
library(lubridate)
library(tidyr)
library(readxl)
library(stringdist)
library(data.table)
library(corrr)
library(ggcorrplot)
library(FactoMineR)
library(factoextra)
library(igraph)
library(CEGO)
library(Rankcluster)
library(TopKLists)
wtt_get_match_json <- function(event_id, match_code) {
  url <- paste0(
    "https://liveeventsapi.worldtabletennis.com/api/cms/GetMatchCardDetails/",
    event_id, "/", match_code,
    "?use_live_match_cache=false"
  )
  
  resp <- GET(
    url,
    add_headers(
      `Accept` = "application/json, text/plain, */*",
      `Accept-Language` = "en-US,en;q=0.9",
      `ApiKey` = "2bf8b222-532c-4c60-8ebe-eb6fdfebe84a",
      `secapimkey` = "S_WTT_882jjh7basdj91834783mds8j2jsd81",
      `Origin` = "https://www.worldtabletennis.com",
      `Referer` = "https://www.worldtabletennis.com/",
      `User-Agent` = "Mozilla/5.0"
    )
  )
  
  stop_for_status(resp)
  
  json_txt <- content(resp, as = "text", encoding = "UTF-8")
  fromJSON(json_txt, flatten = TRUE)
}




funcao_linha_unica <- function(base) {
  
  
  evento = c(base$eventId)
  posicao = which(id.campeonatos[,2] == evento)
  nome_evento = c(id.campeonatos[posicao,1])
  rodada = rodada
  player_1 = base$competitiors$competitiorName[1]
  player_2 = base$competitiors$competitiorName[2]
  nation_1 = base$competitiors$competitiors$competitiorOrg[1]
  nation_2 = base$competitiors$competitiors$competitiorOrg[2]
  id_1 = base$competitiors$competitiorId[1]
  id_2 = base$competitiors$competitiorId[2]
  pais_1 = base$competitiors$competitiorOrg[1]
  pais_2 = base$competitiors$competitiorOrg[2]
  pontos_1 = as.vector(base$competitiors$scores[1])
  pontos_2 = as.vector(base$competitiors$scores[2])
  timeout_1 = base$competitiors$compTimeout[1]
  timeout_2 = base$competitiors$compTimeout[2]
  cartao_1 = base$competitiors$compCardY[1]
  cartao_2 = base$competitiors$compCardY[2]
  tempo <- base$matchDateTime$duration
  tempo_min = hms(tempo)
  tempo_minutos <- round(as.numeric(tempo_min) / 60,2)
  
  
  df <- data.frame(evento,nome_evento,rodada,sexo,id_1,player_1,pais_1,id_2,player_2,pais_2,pontos_1,pontos_2,timeout_1,timeout_2,cartao_1,cartao_2,tempo_minutos)
  df <- df %>%
    separate(col= pontos_1,into = c("p11","p12","p13","p14","p15","p16","p17"), sep = ",")
  df_final <- df %>%
    separate(col=pontos_2,into = c("p21","p22","p23","p24","p25","p26","p27"), sep = ",")
  df_final[is.na(df_final)] = 0
  sets_1 = 0
  sets_2 = 0
  for (i in 1:7){
    set1 = paste0("p1",i)
    set2 = paste0("p2",i)
    p1 = as.numeric(df_final[[set1]])
    p2 = as.numeric(df_final[[set2]])

    if(p1 == 0 & p2 ==0)next
    if(p1>p2){
      sets_1 <- sets_1 + 1
    }else if (p2>p1){
      sets_2 <- sets_2 + 1
    }else{
      next}
    }
  df_final$sets_1 = sets_1
  df_final$sets_2 = sets_2
  print(df_final)
}

teste = wtt_get_match_json(3084,"TTEMSINGLES-----------FNL-000100----------")
final =funcao_linha_unica(teste)

#Geracao dos dados
id.campeonatos <- read.csv("~/Documents_old/UFSCar/11o semestre/TCC/id campeonatos.txt", header=FALSE)
todas.rodadas <- read.table("~/Documents_old/UFSCar/11o semestre/TCC/todas rodadas.txt", quote="\"", comment.char="")
base_dados_linha = data.frame()
for(evento in id.campeonatos[,2]){
  for(rodada in todas.rodadas[,1]){
    partida = wtt_get_match_json(evento,rodada)
    df_confronto = funcao_linha_unica(partida)
    df_confronto$rodada = rodada
    base_dados_linha = rbind(base_dados_linha,df_confronto)
  }
  
}

#Finals comeca ja nas oitavas
rodadas3112 <- read.table("~/Documents_old/UFSCar/11o semestre/TCC/rodadas 3112.txt", quote="\"", comment.char="")
for(rodada in rodadas3112[,1]){
  partida = wtt_get_match_json(3112,rodada)
  df_confronto = funcao_linha_unica(partida)
  df_confronto$rodada = rodada
  base_dados_linha = rbind(base_dados_linha,df_confronto)
  print(df_confronto)
}
base_dados_linha
base_dados_linha[is.na(base_dados_linha)] = 0
setwd("C:/Users/gykod/OneDrive/Documentos/Documents_old/UFSCar/11o semestre/TCC")
write.csv(base_dados_linha,"base de dados linha.csv", row.names = FALSE)




#Adicionar ranking jogador 1 jogador 2
ranking_masc <- read_excel("Documents_old/UFSCar/11o semestre/TCC/ranking masc dec.xlsx")
ranking_fem <- read_excel("Documents_old/UFSCar/11o semestre/TCC/ranking fem dec.xlsx")
ranking_masc <- ranking_masc %>%
  unite(nome,nome1,nome2, sep = " ", remove = TRUE)
ranking_fem <- ranking_fem %>%
  unite(nome,nome1,nome2,sep = " ",remove = TRUE)
ranking_masc
ranking_fem

#Teste de dist de nomes
# nome1 <- base.de.dados.linha$player_1[16]
# nome1
# nome2 <- ranking_fem$nome[5]
# nome2
# stringdist(nome1,nome2,method = 'jaccard')
# nome3 = "abc"
# nome4 = "ABC"
# stringdist(nome3,nome4,method='jaccard')
# base.de.dados.linha$rank_1[16] <- ranking_fem$Rank[5] 


#FEM PLAYER 1
base.de.dados.linha$rank_1 <- 0
base.de.dados.linha$rank_2 <- 0
for (j in seq_len(nrow(base.de.dados.linha))) {
  nome_2 <- base.de.dados.linha$player_1[j]
  for (i in seq_len(nrow(ranking_fem))) {
    nome_1 <- ranking_fem$nome[i]
    distancia <- stringdist(nome_1, nome_2, method = "jaccard")
    if (distancia == 0) {
      base.de.dados.linha$rank_1[j] <- ranking_fem$rank[i]
      break
    }
  }
}
#FEM PLAYER 2
for (j in seq_len(nrow(base.de.dados.linha))) {
  nome_2 <- base.de.dados.linha$player_2[j]
  for (i in seq_len(nrow(ranking_fem))) {
    nome_1 <- ranking_fem$nome[i]
    distancia <- stringdist(nome_1, nome_2, method = "jaccard")
    if (distancia == 0) {
      base.de.dados.linha$rank_2[j] <- ranking_fem$rank[i]
      break
    }
  }
}
#MASC PLAYER 1
for (j in seq_len(nrow(base.de.dados.linha))) {
  nome_2 <- base.de.dados.linha$player_1[j]
  for (i in seq_len(nrow(ranking_masc))) {
    nome_1 <- ranking_masc$nome[i]
    distancia <- stringdist(nome_1, nome_2, method = "jaccard")
    if (distancia == 0) {
      base.de.dados.linha$rank_1[j] <- ranking_masc$rank[i]
      break
    }
  }
}
#MASC PLAYER 2
for (j in seq_len(nrow(base.de.dados.linha))) {
  nome_2 <- base.de.dados.linha$player_2[j]
  for (i in seq_len(nrow(ranking_masc))) {
    nome_1 <- ranking_masc$nome[i]
    distancia <- stringdist(nome_1, nome_2, method = "jaccard")
    if (distancia == 0) {
      base.de.dados.linha$rank_2[j] <- ranking_masc$rank[i]
      break
    }
  }
}
#Gerar mas e fem
sexo <- c()
for (rodada in base.de.dados.linha.final$rodada){
  sexo <- append(sexo,substr(rodada,4,4))
}
#Gerar fase
fase <- c()
for (rodada in base.de.dados.linha.final$rodada){
  fase <- append(fase,substr(rodada,23,25))
}

base.de.dados.linha.final <- base.de.dados.linha
base.de.dados.linha.final <- cbind(base.de.dados.linha.final,sexo,fase)
write.csv(base.de.dados.linha.final,"base de dados linha final.csv", row.names = FALSE)



#Ajustar para os que não computou ranking
sem_rank_1 = which(base.de.dados.linha.final$rank_1 == 0)
no_rank_1 = c()
for (numero in sem_rank_1){
  player = base.de.dados.linha.final$player_1[numero]
  categoria = base.de.dados.linha.final$sexo[numero]
  df_no_rank_1 = data.frame(player,categoria)
  no_rank_1 <- rbind(no_rank_1,df_no_rank_1)
}
no_rank_1

sem_rank_2 = which(base.de.dados.linha.final$rank_2 == 0)
no_rank_2 = c()
for (numero in sem_rank_2){
  player = base.de.dados.linha.final$player_2[numero]
  categoria = base.de.dados.linha.final$sexo[numero]
  df_no_rank_2 = data.frame(player,categoria)
  no_rank_2 <- rbind(no_rank_2,df_no_rank_2)
}
no_rank_2
sem_ranks = rbind(no_rank_1,no_rank_2)
sem_ranks_no_rep = unique(sem_ranks)

rank_manual =  c(82,212,26,120,389)
sem_rank_ajust <- cbind(sem_ranks_no_rep,rank_manual)
nomes <- sem_rank_ajust$player
for(jogador in nomes){
    indice <- c(which(base.de.dados.linha.final$player_1 == jogador))
    base.de.dados.linha.final$rank_1[indice] <- sem_rank_ajust$rank_manual[sem_rank_ajust$player == jogador]
}
for(jogador in nomes){
  indice <- c(which(base.de.dados.linha.final$player_2 == jogador))
  base.de.dados.linha.final$rank_2[indice] <- sem_rank_ajust$rank_manual[sem_rank_ajust$player == jogador]
}



#Verificar se tem rank 0
unique(c(base.de.dados.linha.final$rank_1,base.de.dados.linha.final$rank_2))

#reordenar
setcolorder(base.de.dados.linha.final,c("evento","nome_evento","rodada","fase","sexo",
                                        "id_1","pais_1","player_1","rank_1","id_2","pais_2","player_2","rank_2",
                                      "p11","p12","p13","p14","p15","p16","p17","p21","p22","p23","p24","p25","p26","p27",
                                      "timeout_1","timeout_2","cartao_1","cartao_2","tempo_minutos","sets_1","sets_2"))
write.csv(base.de.dados.linha.final,"base de dados linha final.csv", row.names = FALSE)
#LER BASE DE DADOS FINAL
base.de.dados.linha.final <- read.csv("~/Documents_old/UFSCar/11o semestre/TCC/base de dados linha final.csv")
view(base.de.dados.linha.final)
nrow(base.de.dados.linha.final)
vetor <- c(base_masc$player_1,base_masc$player_2)
length(unique(vetor))
a = c(base_fem$player_1,base_fem$player_2)
length(unique(a))

base_masc <- filter(base.de.dados.linha.final, sexo == "M")
base_fem <- filter(base.de.dados.linha.final, sexo == "W")
R32 = mean(base_masc$tempo_minutos[base_masc$fase == "R32"])
R8FN = mean(base_masc$tempo_minutos[base_masc$fase == "8FN"])
RQFN = mean(base_masc$tempo_minutos[base_masc$fase == "QFN"])
RSFN = mean(base_masc$tempo_minutos[base_masc$fase == "SFN"])
RFN= mean(base_masc$tempo_minutos[base_masc$fase == "FNL"])
medias_masc = c(R32,R8FN,RQFN,RSFN,RFN)
rod = c("R32","R8FN","RQFN","RSFN","RF")
barplot(medias_masc,
        main = "Tempo médio de partidas por rodada masculina",
        xlab = "Rodadas",
        ylab = "Minutos",
        names.arg = rod,
        col = "#08E9DE",
        ylim = c(0,50))

R32 = mean(base_fem$tempo_minutos[base_fem$fase == "R32"])
R8FN = mean(base_fem$tempo_minutos[base_fem$fase == "8FN"])
RQFN = mean(base_fem$tempo_minutos[base_fem$fase == "QFN"])
RSFN = mean(base_fem$tempo_minutos[base_fem$fase == "SFN"])
RFN= mean(base_fem$tempo_minutos[base_fem$fase == "FNL"])
medias_fem = c(R32,R8FN,RQFN,RSFN,RFN)
rod = c("R32","R8FN","RQFN","RSFN","RF")
barplot(medias_fem,
        main = "Tempo médio de partidas por rodada feminina",
        xlab = "Rodadas",
        ylab = "Minutos",
        names.arg = rod,
        col = "purple",
        ylim = c(0,50))

contagem_pais_masc <- bind_rows(
  base_masc %>%
    select(nome = player_1, pais = pais_1),
  base_masc %>%
    select(nome = player_2, pais = pais_2),

  distinct(nome, pais) %>%
  count(pais, sort = TRUE))

top_masc_pais <- head(contagem_pais_masc, 15)
barplot(top_masc_pais$n,
        names.arg = top_masc_pais$pais,
        main = "Quantidade de atletas homens por país",
        xlab = "Países",
        ylab = "Atletas",
        col = "#08E9DE",
        las = 2,
        cex.names = 0.8,
        ylim = c(0,25))

contagem_pais_fem <- bind_rows(
  base_fem %>%
    select(nome = player_1, pais = pais_1),
  base_fem %>%
    select(nome = player_2, pais = pais_2)
) %>%
  distinct(nome, pais) %>%
  count(pais, sort = TRUE)

top_fem_pais <- head(contagem_pais_fem, 15)
barplot(top_fem_pais$n,
        names.arg = top_fem_pais$pais,
        main = "Quantidade de atletas mulheres por país",
        xlab = "Países",
        ylab = "Atletas",
        col = "purple",
        las = 2,
        cex.names = 1,
        ylim = c(0,25))


pais_RFN_masc = c(base_masc$pais_1[base_masc$fase == "FNL"],
            base_masc$pais_2[base_masc$fase == "FNL"])
pais_RNF_freq = table(pais_RFN_masc)
barplot(sort(pais_RNF_freq,decreasing = TRUE),
        main = "Paises nas finais masculinas",
        xlab = "Paises",
        ylab = "Frenquência",
        col = "#08E9DE",
        las = 2,
        ylim = c(0,25))

pais_RFN_fem = c(base_fem$pais_1[base_fem$fase == "FNL"],
                  base_fem$pais_2[base_fem$fase == "FNL"])
pais_RNF_freq_fem = table(pais_RFN_fem)
barplot(sort(pais_RNF_freq_fem,decreasing = TRUE),
        main = "Paises nas finais femininas",
        xlab = "Paises",
        ylab = "Frenquência",
        col = "purple",
        las = 2,
        ylim = c(0,25))
#DF por player
players = c(base.de.dados.linha.final$player_1,base.de.dados.linha.final$player_2)
players_unique = unique(players)

for (jogador in players_unique){
  for(i in 1:nrow(base.de.dados.linha.final)){
    if(jogador == base.de.dados.linha.final$player_1[i]){
      
    }
  }
}


library(dplyr)





#ponderacao
base_ponderada <- base.de.dados.linha.final
for (i in 1:nrow(base_ponderada)){
  if(base_ponderada$fase[i] == "R32"){
    base_ponderada$weight[i] <- 1
  }else if (base_ponderada$fase[i] == "8FN"){
    base_ponderada$weight[i] <- 2
  }else if (base_ponderada$fase[i] == "QFN"){
    base_ponderada$weight[i] <- 3
  }else if (base_ponderada$fase[i] == "SFN"){
    base_ponderada$weight[i] <- 4
  } else {
    base_ponderada$weight[i] <- 5}
}

for (i in 1:nrow(base_ponderada)){
  base_ponderada$r1[i] <- round(1/base_ponderada$rank_1[i],3)
  base_ponderada$r2[i] <- round(1/base_ponderada$rank_2[i],3)
}

# base_ponderada <- base_ponderada %>%
#   mutate(
#     pontos_1 = rowSums(across(p11:p17),na.rm = TRUE),
#     pontos_2 = rowSums(across(p21:p27),na.rm = TRUE)
#   )

base_ponderada$score_p11 <- (base_ponderada$p11 * base_ponderada$weight)/(base_ponderada$r2)
base_ponderada$score_p12 <- (base_ponderada$p12 * base_ponderada$weight)/(base_ponderada$r2)
base_ponderada$score_p13 <- (base_ponderada$p13 * base_ponderada$weight)/(base_ponderada$r2)
base_ponderada$score_p14 <- (base_ponderada$p14 * base_ponderada$weight)/(base_ponderada$r2)
base_ponderada$score_p15 <- (base_ponderada$p15 * base_ponderada$weight)/(base_ponderada$r2)
base_ponderada$score_p16 <- (base_ponderada$p16 * base_ponderada$weight)/(base_ponderada$r2)
base_ponderada$score_p17 <- (base_ponderada$p17 * base_ponderada$weight)/(base_ponderada$r2)
base_ponderada$score_den_1 <-  (base_ponderada$weight/base_ponderada$r2)

base_ponderada$score_p21 <- (base_ponderada$p21 * base_ponderada$weight)/(base_ponderada$r1)
base_ponderada$score_p22 <- (base_ponderada$p22 * base_ponderada$weight)/(base_ponderada$r1)
base_ponderada$score_p23 <- (base_ponderada$p23 * base_ponderada$weight)/(base_ponderada$r1)
base_ponderada$score_p24 <- (base_ponderada$p24 * base_ponderada$weight)/(base_ponderada$r1)
base_ponderada$score_p25 <- (base_ponderada$p25 * base_ponderada$weight)/(base_ponderada$r1)
base_ponderada$score_p26 <- (base_ponderada$p26 * base_ponderada$weight)/(base_ponderada$r1)
base_ponderada$score_p27 <- (base_ponderada$p27 * base_ponderada$weight)/(base_ponderada$r1)
base_ponderada$score_den_2 <- (base_ponderada$weight/base_ponderada$r1)
view(base_ponderada)


#ao inves de pontos, usar tempo e ver como fica score tambem 
# ja fazer produto - se nao ranking fica praticamente nada
#na monografica explicar porque usar multiplicacao e nao outra conta

base_ponderada_masc <- filter(base_ponderada, sexo == "M")
base_ponderada_fem <- filter(base_ponderada, sexo == "W")
#MASC
base_ponderada_masc <- bind_rows(
  
  # jogador 1
  base_ponderada_masc %>%
    transmute(
      nome = player_1,
      id = id_1,
      rank = rank_1,
      pais = pais_1,
      score_set_1 = score_p11,
      score_set_2  = score_p12 ,
      score_set_3  = score_p12 ,
      score_set_4  = score_p14 ,
      score_set_5  = score_p15 ,
      score_set_6  = score_p16 ,
      score_set_7  = score_p17 ,
      tempo = tempo_minutos,
      den = score_den_1
    ),
  
  # jogador 2
  base_ponderada_masc %>%
    transmute(
      nome = player_2,
      id = id_2,
      rank = rank_2,
      pais = pais_2,
      score_set_1 = score_p21,
      score_set_2  = score_p22 ,
      score_set_3  = score_p22 ,
      score_set_4  = score_p24 ,
      score_set_5  = score_p25 ,
      score_set_6  = score_p26 ,
      score_set_7  = score_p27 ,
      tempo = tempo_minutos,
      den = score_den_2
    )
)

# agora agrega por jogador
df_score_atleta_masc <- base_ponderada_masc %>%
  group_by(nome, id, rank, pais) %>%
  summarise(
    score_1 = sum(score_set_1, na.rm = TRUE),
    score_2 = sum(score_set_2, na.rm = TRUE),
    score_3 = sum(score_set_3, na.rm = TRUE),
    score_4 = sum(score_set_4, na.rm = TRUE),
    score_5 = sum(score_set_5, na.rm = TRUE),
    score_6 = sum(score_set_6, na.rm = TRUE),
    score_7 = sum(score_set_7, na.rm = TRUE),
    tempo_minutos = sum(tempo),
    den_total = round(sum(den,na.rm = TRUE),3),
    score_f1 = round(score_1/den_total,3),
    score_f2 = round(score_2/den_total,3),
    score_f3 = round(score_3/den_total,3),
    score_f4 = round(score_4/den_total,3),
    score_f5 = round(score_5/den_total,3),
    score_f6 = round(score_6/den_total,3),
    score_f7 = round(score_7/den_total,3),
    jogos = n(),
    .groups = "drop"
  )

view(df_score_atleta_masc)
write.csv(df_score_atleta_masc, "base de dados atleta masc.csv", row.names = FALSE)

#FEM
base_ponderada_fem <- bind_rows(
  
  # jogador 1
  base_ponderada_fem %>%
    transmute(
      nome = player_1,
      id = id_1,
      rank = rank_1,
      pais = pais_1,
      score_set_1 = score_p11,
      score_set_2  = score_p12 ,
      score_set_3  = score_p12 ,
      score_set_4  = score_p14 ,
      score_set_5  = score_p15 ,
      score_set_6  = score_p16 ,
      score_set_7  = score_p17 ,
      tempo = tempo_minutos,
      den = score_den_1
    ),
  
  # jogador 2
  base_ponderada_fem %>%
    transmute(
      nome = player_2,
      id = id_2,
      rank = rank_2,
      pais = pais_2,
      score_set_1 = score_p21,
      score_set_2  = score_p22 ,
      score_set_3  = score_p22 ,
      score_set_4  = score_p24 ,
      score_set_5  = score_p25 ,
      score_set_6  = score_p26 ,
      score_set_7  = score_p27 ,
      tempo = tempo_minutos,
      den = score_den_2
    )
)

# agora agrega por jogador
df_score_atleta_fem <- base_ponderada_fem %>%
  group_by(nome, id,rank, pais) %>%
  summarise(
    score_1 = sum(score_set_1, na.rm = TRUE),
    score_2 = sum(score_set_2, na.rm = TRUE),
    score_3 = sum(score_set_3, na.rm = TRUE),
    score_4 = sum(score_set_4, na.rm = TRUE),
    score_5 = sum(score_set_5, na.rm = TRUE),
    score_6 = sum(score_set_6, na.rm = TRUE),
    score_7 = sum(score_set_7, na.rm = TRUE),
    tempo_minutos = sum(tempo),
    den_total = round(sum(den,na.rm = TRUE),3),
    score_f1 = round(score_1/den_total,3),
    score_f2 = round(score_2/den_total,3),
    score_f3 = round(score_3/den_total,3),
    score_f4 = round(score_4/den_total,3),
    score_f5 = round(score_5/den_total,3),
    score_f6 = round(score_6/den_total,3),
    score_f7 = round(score_7/den_total,3),
    #tempo_final = round(tempo_minutos/den_total)
    jogos = n(),
    .groups = "drop"
  )

view(df_score_atleta_fem)
write.csv(df_score_atleta_fem, "base de dados atleta fem.csv", row.names = FALSE)



#grafos 
base.de.dados.linha.final <- read.csv("~/Documents_old/UFSCar/11o semestre/TCC/base de dados linha final.csv")

rede_masc <- base.de.dados.linha.final[base.de.dados.linha.final$sexo == 'M',]
rede_fem <- base.de.dados.linha.final[base.de.dados.linha.final$sexo == 'W',]
unique_fem <- unique(c(rede_fem$player_1,rede_fem$player_2))
unique_masc <- unique(c(rede_masc$player_1,rede_masc$player_2))

nomes <- unique_fem
matriz_adj_fem <- matrix(0,length(nomes),length(nomes))
rownames(matriz_adj_fem) <- nomes
colnames(matriz_adj_fem) <- nomes
matriz_adj_fem
for(i in 1:nrow(rede_fem)){
if(rede_fem$sets_1[i]> rede_fem$sets_2[i]){
  vencedor <- which(unique_fem == rede_fem$player_1[i])
  perdedor <- which(unique_fem == rede_fem$player_2[i])
  matriz_adj_fem[perdedor,vencedor] <-  matriz_adj_fem[vencedor,perdedor]+1
} else{
  vencedor <- which(unique_fem == rede_fem$player_2[i])
  perdedor <- which(unique_fem == rede_fem$player_1[i])
  matriz_adj_fem[perdedor,vencedor] <-  matriz_adj_fem[vencedor,perdedor]+1
}
}
write.csv(matriz_adj_fem, "matriz_adj_fem.csv", row.names = TRUE)

#matriz adj masc
nomes <- unique_masc
matriz_adj_masc <- matrix(0,length(nomes),length(nomes))
rownames(matriz_adj_masc) <- nomes
colnames(matriz_adj_masc) <- nomes
matriz_adj_masc
for(i in 1:nrow(rede_masc)){
  if(rede_masc$sets_1[i]> rede_masc$sets_2[i]){
    vencedor <- which(unique_masc == rede_masc$player_1[i])
    perdedor <- which(unique_masc == rede_masc$player_2[i])
    matriz_adj_masc[perdedor,vencedor] <-  matriz_adj_masc[vencedor,perdedor]+1
  } else{
    vencedor <- which(unique_masc == rede_masc$player_2[i])
    perdedor <- which(unique_masc == rede_masc$player_1[i])
    matriz_adj_masc[perdedor,vencedor] <-  matriz_adj_masc[vencedor,perdedor]+1
  }
}
write.csv(matriz_adj_masc, "matriz_adj_masc.csv", row.names = TRUE)
install.packages('igraph')
library(igraph)
matriz_adj_masc <- read.csv("~/Documents_old/UFSCar/11o semestre/TCC/matriz_adj_masc.csv", row.names = 1)
matriz_adj_masc <- as.matrix(matriz_adj_masc)
matriz_adj_fem <- read.csv("~/Documents_old/UFSCar/11o semestre/TCC/matriz_adj_fem.csv", row.names = 1)
matriz_adj_fem <- as.matrix(matriz_adj_fem)
str(matriz_adj_fem)
g <- graph_from_adjacency_matrix(matriz_adj_fem,
                                 mode = "directed",
                                 weighted = TRUE)
plot(g,
      layout = layout_nicely(g),
          vertex.label = NA,        # remove nomes
          vertex.size = 5,         # aumenta tamanho dos nós
          vertex.color = "magenta",
          edge.arrow.size = 0.25,
          edge.width = 0.5)
#quantidade de vertices
vcount(g)
#quantidade de arestas
ecount(g)

# Calcular grau de entrada de todos os vértices
grau_entrada <- degree(g, mode = "in")
grau_saida <- degree(g, mode = "out")
# Identificar o vértice com maior grau de entrada
which.max(grau_entrada)
sort(grau_entrada, decreasing = TRUE)[1:10]
tabela_fem <- data.frame(
  nome = V(g)$name,
  arestas = as.numeric(grau_entrada),
  grau_saida = as.numeric(grau_saida)
)
# Calcular total de jogos
tabela_fem$total_jogos <- tabela_fem$arestas + tabela_fem$grau_saida

# Selecionar os 10 maiores graus de entrada
tabela_fem <- tabela_fem[
  order(-tabela_fem$arestas), 
]

# Visualizar
tabela_fem

#selecionar os 10 maiores graus de saida
tabela_fem <- tabela_fem[
  order(-tabela_fem$grau_saida), 
]
head(tabela_fem,25)

g_masc <- graph_from_adjacency_matrix(matriz_adj_masc,
                                 mode = "directed",
                                 weighted = TRUE)
#teste_transposta <- graph_from_adjacency_matrix(matriz_transposta_masc,
#                                                mode = "directed",
#                                                weighted = TRUE)
plot(g_masc,
     layout = layout_nicely(g_masc),
     vertex.label = NA,        # remove nomes
     vertex.size = 5,         # aumenta tamanho dos nós
     vertex.color = "cadetblue3",
     edge.arrow.size = 0.25,
     edge.width = 0.5)
#quantidade de vertices
vcount(g_masc)
#quantidade de arestas
ecount(g_masc)

# Calcular grau de entrada de todos os vértices
grau_entrada_masc <- degree(g_masc, mode = "in")
grau_saida_masc <- degree(g_masc, mode = "out")
# Identificar o vértice com maior grau de entrada
which.max(grau_entrada)
sort(grau_entrada_masc, decreasing = TRUE)[1:10]
tabela_masc <- data.frame(
  nome = V(g_masc)$name,
  arestas = as.numeric(grau_entrada_masc),
  grau_saida = as.numeric(grau_saida_masc)
)
# Calcular total de jogos
tabela_masc$total_jogos <- tabela_masc$arestas + tabela_masc$grau_saida

# Selecionar os 10 maiores graus de entrada
tabela_masc <- tabela_masc[
  order(-tabela_masc$arestas), 
]

# Visualizar
tabela_masc

#selecionar os 10 maiores graus de saida
tabela_masc <- tabela_masc[
  order(-tabela_masc$grau_saida), 
]
head(tabela_masc,25)





pagerank <- page_rank(g)
escala <- pagerank$vector*100
pagerank_fem_escalado  <- sort(escala,decreasing = TRUE)
pagerank_fem_final <- data.frame(
  jogador = names(pagerank_fem_escalado),
  pagerank = as.numeric(pagerank_fem_escalado)
)
write.csv(pagerank_fem_final, "pagerank_fem.csv", row.names = FALSE)

pagerank_masc <- page_rank(g_masc)
escala_masc <- pagerank_masc$vector*100 
pagerank_masc_escalado <- sort(escala_masc,decreasing = TRUE)
pagerank_masc_final <- data.frame(
  jogador = names(pagerank_masc_escalado),
  pagerank = as.numeric(pagerank_masc_escalado)
)
write.csv(pagerank_masc_final, "pagerank_masc.csv", row.names = FALSE)
which(base.de.dados.linha.final$player_2 == 'LUM NICHOLAS')



#Grafo exemplo
exemplo <- sample_gnp(n = 5, p = 0.4, directed = FALSE)

# Visualizar o grafo
plot(exemplo,
     vertex.color = 'magenta')

# Ver lista de arestas
E(exemplo)

# Ver matriz de adjacência
as_adjacency_matrix(exemplo)

g <- make_graph(edges = c(5,1, 5,3, 5,2, 5,4, 4,2), directed = FALSE)

# Atribuir pesos (exemplo)
E(g)$weight <- c(2, 3, 1, 4, 5)

# Plot com pesos
plot(g, edge.label = E(g)$weight)

coords <- matrix(c(
  2,  2,   # nó 1
  -2, -1,   # nó 2
  2, -2,   # nó 3
  -2,  1,   # nó 4
  0,  0    # nó 5 (centro)
), byrow = TRUE, ncol = 2)
g <- graph(edges = c(
  5,1,
  5,3,
  5,2,
  5,4,
  4,2
), directed = TRUE)

plot(
  g,
  layout = coords,
  vertex.color = "magenta",
  edge.arrow.size = 0.5
)

library(igraph)
g <- graph(
  edges = c(1,2,
            2,3,
            3,4),
  directed = TRUE
)

plot(g,
     layout = matrix(c(1,1,
                       2,1,
                       3,1,
                       4,1), ncol = 2, byrow = TRUE),
     vertex.size = 20,
     #vertex.color = "white",
     vertex.color = "magenta",
     edge.arrow.size = 0.5,
     main = "Rede direcionada com 4 vértices")


pr_fem= read.csv("~/Documents_old/UFSCar/11o semestre/TCC/pagerank_fem.csv")
pr_masc= read.csv("~/Documents_old/UFSCar/11o semestre/TCC/pagerank_masc.csv")
base.de.dados.atleta.fem <- read.csv("~/Documents_old/UFSCar/11o semestre/TCC/base de dados atleta fem.csv")
base.de.dados.atleta.masc <- read.csv("~/Documents_old/UFSCar/11o semestre/TCC/base de dados atleta masc.csv")

#montagem comparativo rank masculino
base_masc_var_num <- select(base.de.dados.atleta.masc,c('score_f1','score_f2','score_f3','score_f4','score_f5','score_f6','score_f7','tempo_minutos'))
media_masc <-  apply(base_masc_var_num,1,mean)
media_masc_ordenada <- order(media_masc, decreasing = TRUE)
score_ingenuo_masc <- data.frame(n_linha = media_masc_ordenada,
                            rank = c(1:nrow(base.de.dados.atleta.masc)))
base_masc_final <- base.de.dados.atleta.masc
base_masc_final$score_final <- media_masc
write.csv(base_masc_final, "base de dados atleta masc final.csv", row.names = FALSE)
teste[59]
pr_masc_rankeado <- data.frame(nome = pr_masc$jogador,
                               rank = c(1:nrow(base.de.dados.atleta.masc)),
                               score = pr_masc$pagerank)
hist(teste)
teste[ordem_score[2]]

df_comparativo_masc <-  data.frame(nome = base.de.dados.atleta.masc$nome,
                                   rank_verdadeiro = base.de.dados.atleta.masc$rank,
                                   ingenuo = c(rep(0,nrow(base.de.dados.atleta.masc))),
                                   pagerank = c(rep(0,nrow(base.de.dados.atleta.masc))))
#rank pagerank
for (i in 1:nrow(df_comparativo_masc)){
  indice <- which(pr_masc_rankeado$nome[i] == df_comparativo_masc$nome)
  df_comparativo_masc$pagerank[indice] <- pr_masc_rankeado$rank[i] 
}
#rank ingenuo
for(i in 1:nrow(df_comparativo_masc)){
  indice <- score_ingenuo_masc$n_linha[i]
  df_comparativo_masc$ingenuo[indice] <- score_ingenuo_masc$rank[i] 
}
df_comparativo_masc_ordenado_verdadeiro <- df_comparativo_masc %>%
  select(nome, rank_verdadeiro) %>%
  arrange(rank_verdadeiro)
df_comparativo_masc_ordenado_verdadeiro <- head(df_comparativo_masc_ordenado_verdadeiro,10)

df_comparativo_masc_ordenado_ingenuo<- df_comparativo_masc %>%
  select(nome, ingenuo) %>%
  arrange(ingenuo)
df_comparativo_masc_ordenado_ingenuo <- head(df_comparativo_masc_ordenado_ingenuo,10)

df_comparativo_masc_ordenado_pagerank<- df_comparativo_masc %>%
  select(nome, pagerank) %>%
  arrange(pagerank)
df_comparativo_masc_ordenado_pagerank <- head(df_comparativo_masc_ordenado_pagerank,10)

df_comparativo_masc_ordenado_verdadeiro
df_comparativo_masc_ordenado_ingenuo
df_comparativo_masc_ordenado_pagerank

corr_true_ingenuo <- cor(df_comparativo_masc$rank_verdadeiro, df_comparativo_masc$ingenuo, method = "kendall")
corr_true_pagerank <- cor(df_comparativo_masc$rank_verdadeiro, df_comparativo_masc$pagerank, method = "kendall")
corr_ingenuo_pagerank <- cor(df_comparativo_masc$ingenuo, df_comparativo_masc$pagerank, method = "kendall")
df_comparativo_masc$corr_true_ingenuo <- corr_true_ingenuo
df_comparativo_masc$corr_true_pagerank <- corr_true_pagerank
df_comparativo_masc$corr_ingenuo_pagerank <- corr_ingenuo_pagerank
df_comparativo_masc
write.csv(df_comparativo_masc, "comparativo rank masc.csv", row.names = FALSE)


#montagem comparativo rank feminino
base_fem_var_num <- select(base.de.dados.atleta.fem,c('score_f1','score_f2','score_f3','score_f4','score_f5','score_f6','score_f7','tempo_minutos'))
media_fem <-  apply(base_fem_var_num,1,mean)
media_fem_ordenada <- order(media_fem, decreasing = TRUE)
score_ingenuo_fem <- data.frame(n_linha = media_fem_ordenada,
                                 rank = c(1:nrow(base.de.dados.atleta.fem)))
teste[59]

base_fem_final <- base.de.dados.atleta.fem
base_fem_final$score_final <- media_fem
write.csv(base_fem_final, "base de dados atleta fem final.csv", row.names = FALSE)

pr_fem_rankeado <- data.frame(nome = pr_fem$jogador,
                               rank = c(1:nrow(base.de.dados.atleta.fem)),
                               score = pr_fem$pagerank)
hist(teste)
teste[ordem_score[2]]
df_comparativo_fem <-  data.frame(nome = base.de.dados.atleta.fem$nome,
                                   rank_verdadeiro = base.de.dados.atleta.fem$rank,
                                   ingenuo = c(rep(0,nrow(base.de.dados.atleta.fem))),
                                   pagerank = c(rep(0,nrow(base.de.dados.atleta.fem))))
#rank pagerank
for (i in 1:nrow(df_comparativo_fem)){
  indice <- which(pr_fem_rankeado$nome[i] == df_comparativo_fem$nome)
  df_comparativo_fem$pagerank[indice] <- pr_fem_rankeado$rank[i] 
}
#rank ingenuo
for(i in 1:nrow(df_comparativo_fem)){
  indice <- score_ingenuo_fem$n_linha[i]
  df_comparativo_fem$ingenuo[indice] <- score_ingenuo_fem$rank[i] 
}
df_comparativo_fem_ordenado_verdadeiro <- df_comparativo_fem %>%
  select(nome, rank_verdadeiro) %>%
  arrange(rank_verdadeiro)
df_comparativo_fem_ordenado_verdadeiro <- head(df_comparativo_fem_ordenado_verdadeiro,10)

df_comparativo_fem_ordenado_ingenuo<- df_comparativo_fem%>%
  select(nome, ingenuo) %>%
  arrange(ingenuo)
df_comparativo_fem_ordenado_ingenuo <- head(df_comparativo_fem_ordenado_ingenuo,10)

df_comparativo_fem_ordenado_pagerank<- df_comparativo_fem %>%
  select(nome, pagerank) %>%
  arrange(pagerank)
df_comparativo_fem_ordenado_pagerank <- head(df_comparativo_fem_ordenado_pagerank,10)

df_comparativo_fem_ordenado_verdadeiro
df_comparativo_fem_ordenado_ingenuo
df_comparativo_fem_ordenado_pagerank

corr_true_ingenuo_fem <- cor(df_comparativo_fem$rank_verdadeiro, df_comparativo_fem$ingenuo, method = "kendall")
corr_true_pagerank_fem <- cor(df_comparativo_fem$rank_verdadeiro, df_comparativo_fem$pagerank, method = "kendall")
corr_ingenuo_pagerank_fem <- cor(df_comparativo_fem$ingenuo, df_comparativo_fem$pagerank, method = "kendall")
df_comparativo_fem$corr_true_ingenuo <- corr_true_ingenuo_fem
df_comparativo_fem$corr_true_pagerank <- corr_true_pagerank_fem
df_comparativo_fem$corr_ingenuo_pagerank <- corr_ingenuo_pagerank_fem
df_comparativo_fem
write.csv(df_comparativo_fem, "comparativo rank fem.csv", row.names = FALSE)
df_comparativo_fem
n7 = which(base_fem$player_1 == 'ITO MIMA')
n8= which(base_fem$player_2 == 'ITO MIMA')
length(n8)+length(n7)







score_ingenuo_masc$n_linha[1]
df_comparativo_masc$ingenuo[59]
df_comparativo_masc$nome[59]
which(pr_masc_rankeado[1] == df_comparativo_masc$nome)

n1 = which(base_masc$player_1 == 'HARIMOTO TOMOKAZU')
n2 = which(base_masc$player_2 =='HARIMOTO TOMOKAZU')
length(n1)+length(n2)

n3 = which(base_masc$player_1 == 'WANG CHUQIN')
n4 = which(base_masc$player_2 =='WANG CHUQIN')
length(n3)+length(n4)

n5 = which(base_masc$player_1 == 'LIN SHIDONG')
n6= which(base_masc$player_2 == 'LIN SHIDONG')
length(n5)+length(n6)

comparativo_fem <- read.csv("~/Documents_old/UFSCar/11o semestre/TCC/comparativo_rank_fem_final.csv")
comparativo_masc <- read.csv("~/Documents_old/UFSCar/11o semestre/TCC/comparativo_rank_masc_final.csv")

#calculo distancias
corr_true_pagerank <- cor(df_comparativo_masc$rank_verdadeiro, df_comparativo_masc$pagerank )
corr_ingenuo_pagerank <- cor(df_comparativo_masc$ingenuo, df_comparativo_masc$pagerank, )
kendall_masc_true_ponderadopagerank <- cor(comparativo_masc$rank_verdadeiro,comparativo_masc$rank_score_normalizado,method = "kendall")
kendall_distance_pagerank_ponderadopagerank <- cor(comparativo_masc$pagerank,comparativo_masc$rank_score_normalizado, method = "kendall")
cayley_masc_true_pr <- distCayley(df_comparativo_masc$rank_verdadeiro,df_comparativo_masc$pagerank) 
cayley_masc_pr_ponderado <- distCayley(df_comparativo_masc$pagerank,df_comparativo_masc$ingenuo) 
cayley_masc_true_ponderadopagerank <- distCayley(comparativo_masc$rank_verdadeiro,comparativo_masc$rank_score_normalizado) 
cayley_masc_pagerank_ponderadopagerank <- distCayley(comparativo_masc$pagerank,comparativo_masc$rank_score_normalizado) 
spearman_masc_true_pr <- sqrt(distSpearman(df_comparativo_masc$rank_verdadeiro,df_comparativo_masc$pagerank))
spearman_masc_pr_ponderado <- sqrt(distSpearman(df_comparativo_masc$pagerank,df_comparativo_masc$ingenuo))
spearman_masc_true_ponderadopagerank <- sqrt(distSpearman(comparativo_masc$rank_verdadeiro,comparativo_masc$rank_score_normalizado)) 
spearman_masc_pagerank_ponderadopagerank <- sqrt(distSpearman(comparativo_masc$pagerank,comparativo_masc$rank_score_normalizado))
corr_true_pagerank <- cor(df_comparativo_masc$rank_verdadeiro, df_comparativo_masc$pagerank )
kendall_wtt_dp_masc <- cor(comparativo_masc$rank_verdadeiro,comparativo_masc$ingenuo, method = 'kendall')
cayley_wtt_dp_masc <- distCayley(comparativo_masc$rank_verdadeiro,comparativo_masc$ingenuo)
spearman_wtt_dp_masc <- sqrt(distSpearman(comparativo_masc$rank_verdadeiro,comparativo_masc$ingenuo))
kendall_dp_prp_masc <- cor(comparativo_masc$ingenuo,comparativo_masc$rank_score_normalizado, method = 'kendall')
cayley_dp_prp_masc <- distCayley(comparativo_masc$ingenuo,comparativo_masc$rank_score_normalizado)
spearman_dp_prp_masc <- sqrt(distSpearman(comparativo_masc$ingenuo,comparativo_masc$rank_score_normalizado))

#verdadeiro x ponderado pagerank
#ponderado pagerank x pagerank

kendall_fem_true_ponderadopagerank <- cor(comparativo_fem$rank_verdadeiro,comparativo_fem$rank_score_normalizado,method = "kendall")
kendall_fem_distance_pagerank_ponderadopagerank <- cor(comparativo_fem$pagerank,comparativo_fem$rank_score_normalizado, method = "kendall")
cayley_fem_true_pr <- distCayley(df_comparativo_fem$rank_verdadeiro,df_comparativo_fem$pagerank) 
cayley_fem_pr_ponderado <- distCayley(df_comparativo_fem$pagerank,df_comparativo_fem$ingenuo) 
cayley_fem_true_ponderadopagerank <- distCayley(comparativo_fem$rank_verdadeiro,comparativo_fem$rank_score_normalizado) 
cayley_fem_pagerank_ponderadopagerank <- distCayley(comparativo_fem$pagerank,comparativo_fem$rank_score_normalizado) 
spearman_fem_true_pr <- sqrt(distSpearman(df_comparativo_fem$rank_verdadeiro,df_comparativo_fem$pagerank))
spearman_fem_pr_ponderado <- sqrt(distSpearman(df_comparativo_fem$pagerank,df_comparativo_fem$ingenuo))
spearman_fem_true_ponderadopagerank <- sqrt(distSpearman(comparativo_fem$rank_verdadeiro,comparativo_fem$rank_score_normalizado)) 
spearman_fem_pagerank_ponderadopagerank <- sqrt(distSpearman(comparativo_fem$pagerank,comparativo_fem$rank_score_normalizado))
kendall_wtt_dp_fem <- cor(comparativo_fem$rank_verdadeiro,comparativo_fem$ingenuo, method = 'kendall')
cayley_wtt_dp_fem <- distCayley(comparativo_fem$rank_verdadeiro,comparativo_fem$ingenuo)
spearman_wtt_dp_fem <- sqrt(distSpearman(comparativo_fem$rank_verdadeiro,comparativo_fem$ingenuo))
kendall_dp_prp_fem <- cor(comparativo_fem$ingenuo,comparativo_fem$rank_score_normalizado, method = 'kendall')
cayley_dp_prp_fem<- distCayley(comparativo_fem$ingenuo,comparativo_fem$rank_score_normalizado)
spearman_dp_prp_fem <- sqrt(distSpearman(comparativo_fem$ingenuo,comparativo_fem$rank_score_normalizado))


#TG B 
bd_masc <- bd_masc %>% 
  select(nome,pais,rank,score_final)
bd_masc <- bd_masc %>% 
  mutate(score_final = as.vector(scale(score_final)))
bd_fem <- bd_fem %>% 
  select(nome,pais,rank,score_final)
bd_fem <- bd_fem %>% 
  mutate(score_final = as.vector(scale(score_final)))
write.csv(bd_masc, "base de dados atleta masc final scaled.csv", row.names = FALSE)
write.csv(bd_fem, "base de dados atleta fem final scaled.csv", row.names = FALSE)

bd_masc_scaled = read.csv("~/Documents_old/UFSCar/11o semestre/TCC/base de dados atleta masc final scaled.csv")
bd_fem_scaled = read.csv("~/Documents_old/UFSCar/11o semestre/TCC/base de dados atleta fem final scaled.csv")
base.de.dados.linha.final <- read.csv("~/Documents_old/UFSCar/11o semestre/TCC/base de dados linha final.csv")


unique_fem <- unique(c(rede_fem$player_1,rede_fem$player_2))

rede_masc <- base.de.dados.linha.final[base.de.dados.linha.final$sexo == 'M',]
rede_fem <- base.de.dados.linha.final[base.de.dados.linha.final$sexo == 'W',]
nomes <- unique_fem
matriz_adj_fem_score <- matrix(0,length(nomes),length(nomes))
rownames(matriz_adj_fem_score) <- nomes
colnames(matriz_adj_fem_score) <- nomes
matriz_adj_fem_score
matriz_aux_fem <- matrix(0,length(nomes),length(nomes))

#rede fem com scorefinal normalizado
for(i in 1:nrow(rede_fem)){
  if(rede_fem$sets_1[i]> rede_fem$sets_2[i]){
    vencedor <- which(nomes == rede_fem$player_1[i])
    perdedor <- which(nomes == rede_fem$player_2[i])
    matriz_adj_fem_score[perdedor,vencedor] <-  matriz_adj_fem_score[vencedor,perdedor]+ exp(bd_fem_scaled$score_final[vencedor]- bd_fem_scaled$score_final[perdedor])
  } else{
    vencedor <- which(nomes == rede_fem$player_2[i])
    perdedor <- which(nomes == rede_fem$player_1[i])
    matriz_adj_fem_score[perdedor,vencedor] <-  matriz_adj_fem_score[vencedor,perdedor]+ exp(bd_fem_scaled$score_final[vencedor]- bd_fem_scaled$score_final[perdedor])
    #matriz_aux_fem[perdedor,vencedor] <-  matriz_aux_fem[vencedor,perdedor] + 1
  }
}
matriz_adj_fem_score
divisao_fem <- matriz_adj_fem_score/matriz_aux_fem
divisao_fem[is.na(divisao_fem)] <- 0
write.csv(matriz_adj_fem_score, "matriz_adj_fem_score.csv", row.names = TRUE)

#rede masc com scorefinal normalizado
rede_masc <- base.de.dados.linha.final[base.de.dados.linha.final$sexo == 'M',]
rede_fem <- base.de.dados.linha.final[base.de.dados.linha.final$sexo == 'W',]
unique_masc <- unique(c(rede_masc$player_1,rede_masc$player_2))
nomes <- unique_masc
matriz_adj_masc_score <- matrix(0,length(nomes),length(nomes))
rownames(matriz_adj_masc_score) <- nomes
colnames(matriz_adj_masc_score) <- nomes
matriz_aux_masc <- matrix(0,length(nomes),length(nomes))

for(i in 1:nrow(rede_masc)){
  if(rede_masc$sets_1[i]> rede_masc$sets_2[i]){
    vencedor <- which(nomes == rede_masc$player_1[i])
    perdedor <- which(nomes == rede_masc$player_2[i])
    matriz_adj_masc_score[perdedor,vencedor] <-  matriz_adj_masc_score[vencedor,perdedor]+ exp(bd_masc_scaled$score_final[vencedor]- bd_masc_scaled$score_final[perdedor])
    matriz_aux_masc[perdedor,vencedor] <-  matriz_aux_masc[vencedor,perdedor] + 1
  } else{
    vencedor <- which(nomes == rede_masc$player_2[i])
    perdedor <- which(nomes == rede_masc$player_1[i])
    matriz_adj_masc_score[perdedor,vencedor] <-  matriz_adj_masc_score[vencedor,perdedor]+ exp(bd_masc_scaled$score_final[vencedor]- bd_masc_scaled$score_final[perdedor])
    #matriz_aux_masc[perdedor,vencedor] <-  matriz_aux_masc[vencedor,perdedor] + 1
  }
}
matriz_adj_masc_score
matriz_aux_masc
divisao_masc <- matriz_adj_masc_score/matriz_aux_masc
divisao_masc[is.na(divisao_masc)]  <- 0
write.csv(matriz_adj_masc_score, "matriz_adj_masc_score.csv", row.names = TRUE)
as.matrix(matriz_adj_fem_score)

#CONTINUAR DAQUI
matriz_adj_masc_score <- read.csv("~/Documents_old/UFSCar/11o semestre/TCC/matriz_adj_masc_score.csv", row.names = 1)
matriz_adj_masc_score <- as.matrix(matriz_adj_masc_score)
matriz_adj_fem_score <- read.csv("~/Documents_old/UFSCar/11o semestre/TCC/matriz_adj_fem_score.csv", row.names = 1)
matriz_adj_fem_score <- as.matrix(matriz_adj_fem_score)
matriz_adj_fem_score_transposta <- t(matriz_adj_fem_score)
#matriz_transposta <-  t(matriz_adj_masc_score)
g <- graph_from_adjacency_matrix(matriz_adj_fem_score,
                                 mode = "directed",
                                 weighted = TRUE)

head(E(g)$weight)

plot(g,
     layout = layout_nicely(g),
     vertex.label = NA,        # remove nomes V(g)$name
     vertex.size = 5,         # aumenta tamanho dos nós
     vertex.color = "magenta",
     edge.arrow.size = 0.25,
     edge.width = 0.5)

g_masc <- graph_from_adjacency_matrix(matriz_adj_masc_score,
                                      mode = "directed",
                                      weighted = TRUE)
#teste_transposta <- graph_from_adjacency_matrix(matriz_transposta_masc,
#                                                mode = "directed",
#                                                weighted = TRUE)
plot(g_masc,
     layout = layout_nicely(g_masc),
     vertex.label = NA,        # remove nomes
     vertex.size = 5,         # aumenta tamanho dos nós
     vertex.color = "cadetblue3",
     edge.arrow.size = 0.25,
     edge.width = 0.5)
#Teste pra ver pesos
pagerank <- page_rank(g,
                      directed = TRUE,
                      damping = 0.85,
                      weights = E(g)$weight)$vector
escala <- pagerank*100
pagerank <- page_rank(g)
escala <- pagerank$vector*100
pagerank_fem_escalado  <- sort(escala,decreasing = TRUE)
pagerank_fem_final <- data.frame(
  jogador = names(pagerank_fem_escalado),
  pagerank = as.numeric(pagerank_fem_escalado)
)
pagerank_fem_final
write.csv(pagerank_fem_final, "pagerank_fem_score_normalizado.csv", row.names = FALSE)

pagerank_masc <- page_rank(g_masc)
escala_masc <- pagerank_masc$vector*100 
pagerank_masc_escalado <- sort(escala_masc,decreasing = TRUE)
pagerank_masc_final <- data.frame(
  jogador = names(pagerank_masc_escalado),
  pagerank = as.numeric(pagerank_masc_escalado)
)
pagerank_masc_final
write.csv(pagerank_masc_final, "pagerank_masc_score_normalizado.csv", row.names = FALSE)








pagerank_masc_ponderado = read.csv("~/Documents_old/UFSCar/11o semestre/TCC/pagerank_masc_score_normalizado.csv")
pagerank_fem_ponderado = read.csv("~/Documents_old/UFSCar/11o semestre/TCC/pagerank_fem_score_normalizado.csv")
for (i in 1:nrow(pagerank_masc_ponderado)){
  pagerank_masc_ponderado$rank[i] <- i 
}
pagerank_masc_ponderado

for (i in 1:nrow(pagerank_fem_ponderado)){
  pagerank_fem_ponderado$rank[i] <- i 
}
pagerank_fem_ponderado

write.csv(pagerank_masc_ponderado, "pagerank_masc_score_normalizado.csv", row.names = FALSE)
write.csv(pagerank_fem_ponderado, "pagerank_fem_score_normalizado.csv", row.names = FALSE)



#Adicionando score ponderado normalizado masculino
comparativo_masc <- read.csv("~/Documents_old/UFSCar/11o semestre/TCC/comparativo rank masc.csv")

score_normalizado <- read.csv(
  "pagerank_masc_score_normalizado.csv")

# Adicionar somente o ranking do score normalizado
comparativo_masc <- comparativo_masc %>%
  left_join(
    score_normalizado %>%
      select(jogador, rank) %>%
      rename(rank_score_normalizado = rank),
    by = c("nome" = "jogador")
  )
comparativo_masc <- comparativo_masc %>%
  select(
    nome,
    rank_verdadeiro,
    ingenuo,
    pagerank,
    rank_score_normalizado,
    everything()
  )
view(comparativo_masc)
# Salvar novo CSV


comparativo_fem <- read.csv("~/Documents_old/UFSCar/11o semestre/TCC/comparativo rank fem.csv")

score_normalizado <- read.csv(
  "pagerank_fem_score_normalizado.csv")

# Adicionar somente o ranking do score normalizado
comparativo_fem <- comparativo_fem %>%
  left_join(
    score_normalizado %>%
      select(jogador, rank) %>%
      rename(rank_score_normalizado = rank),
    by = c("nome" = "jogador")
  )
comparativo_fem <- comparativo_fem %>%
  select(
    nome,
    rank_verdadeiro,
    ingenuo,
    pagerank,
    rank_score_normalizado,
    everything()
  )
view(comparativo_fem)



