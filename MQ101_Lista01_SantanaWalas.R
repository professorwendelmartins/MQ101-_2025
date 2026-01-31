# MQ101 - Lista 01
# Nome : Walas Wendel Martins de Santana
# Data :19/09/2025
# Exercícios sobre fundamentos do R (HOPR , Partes I II )

R.version.string

set.seed(101)

#Exercício 1 — R como calculadora 

10 + 2
(10 + 2) * 3
((10 + 2) * 3 - 6) / 3

#EXPLICAÇÃO: Os parênteses controlam a ordem das operações, 
#garantindo que certos cálculos sejam feitos antes de outros. 
#Sem parênteses, o R segue a precedência padrão (multiplicação e 
#divisão antes de soma e subtração). Em indicadores de PP/CS, parênteses são essenciais para garantir que médias, 
#taxas ou proporções sejam calculadas corretamente, evitando erros na interpretação dos resultados.

#Exercício 2 — Objetos e nomeação

x <- 1:6
Name <- 1
name <- 0
Name + 1
name + 1

#EXPLICAÇÃO: O R diferencia letras maiúsculas de minúsculas (case sensitive)
#Name e name são objetos distintos. Name vale 1 e name vale 0. No exemplo, Name = 1 e name = 0.

#EXERCÍCIO 3 — Sorteio e reprodutibilidade

set.seed(123)
die <- 1:6
sample ( die , size = 2 , replace = TRUE )

#EXPLICAÇÃO: 
#O uso de set.seed() garante reprodutibilidade, fazendo com que sorteios aleatórios gerem 
#sempre os mesmos resultados. Sem set.seed(), o R produz resultados diferentes a cada execução. 
#Em PP/CS, isso é essencial para que análises, simulações e indicadores possam ser replicados e verificados por outras pessoas.



#Exercício 4 — Sua primeira função

roll2 <- function(bones = 1:6) {
  dice <- sample(bones, size = 2, replace = TRUE)
  sum(dice)
}

roll2()
roll2(1:20)

#Bônus - criar soma 3
soma3 <- function(bones = 1:6) {
  dice <- sample(bones, size = 3, replace = TRUE)
  sum(dice)
}


#EXPLICAÇÃO:
#A função usou o valor padrão bones = 1:6. Dois números entre 1 e 6 foram sorteados com reposição e a soma deles resultou em 5 (por exemplo, 2 + 3).
#a função sorteou dois números entre 1 e 20. A soma foi 29 (por exemplo, 14 + 15).


#EXERCÍCIO 5 — Ajuda e exemplos

? sample
example ( sample )

#RESUMO:
# sample() sorteia valores aleatórios de um vetor.
# Argumentos principais: x (valores), size (quantidade), replace (com/sem reposição) e prob (probabilidades).
# A ajuda é acessada com ?sample ou help(sample) e exemplos com example(sample).


#Exercício 6 - Simulação e histograma

set.seed (42)
somas <- replicate (10000 , roll2 () )
length ( somas )
hist ( somas )
mean ( somas ) ; sd( somas )

# Média das somas
mean(somas)

# Desvio-padrão das somas
sd(somas)

#INTERPRETAÇÃO
# O histograma mostra que a maioria das somas está em torno de 7, a soma mais provável de dois dados.
# A média das somas é aproximadamente 7, confirmando o valor esperado teórico.
# O desvio-padrão é cerca de 2,4, indicando a variabilidade natural dos resultados.
# Com 10.000 simulações, a distribuição obtida aproxima bem a distribuição verdadeira da soma de dois dados.


#EXERCÍCIO 7 - Tipos básicos

dbl <- c(1.5 , 2.0)
int <- c(1L , 2L )
chr <- c(" saude ", " educacao ")
lgl <- c( TRUE , FALSE )
str ( list ( dbl = dbl , int = int , chr = chr , lgl = lgl ) )


#INTERPRETAÇÃO:
# O resultado mostra que criamos uma lista com 4 elementos: dbl, int, chr e lgl.
# Cada elemento tem seu tipo indicado: dbl é numérico, int é inteiro, chr é caractere e lgl é lógico.
# Cada vetor tem comprimento 2, e os valores de cada elemento aparecem logo após o tipo.
# A função str() fornece uma visão compacta da estrutura do objeto, mostrando nomes, tipos, tamanho e alguns valores.
# É útil para entender rapidamente a composição de listas ou outros objetos complexos.
# str() não imprime todos os dados, apenas a estrutura e exemplos dos valores.


#ECERCÍCIO 8 - Data.frame

faces <- c("ace", "two", "three", "four", "five", "six", "seven",
           "eight", "nine", "ten", "jack", "queen", "king")
suits <- c("spades", "hearts", "diamonds", "clubs")

deck <- data.frame(
  face = rep(faces, times = 4),
  suit = rep(suits, each = 13),
  value = rep(1:13, times = 4)
)
nrow(deck)
head(deck, 10)

 # Mini - base municipal
set.seed(2025)
municipios <- paste0("Mun_", sprintf("%02d", 1:10))

dados_munic <- data.frame(
  municipio = municipios,
  gasto_saude_pc = round(runif(10, 200, 1200), 2),
  taxa_evasao = round(runif(10, 0.00, 0.20), 3),
  taxa_desemprego = round(rnorm(10, 0.12, 0.03), 3)
)
head(dados_munic)
summary(dados_munic)

#INTERPRETAÇÃO
# O deck é um data.frame com 52 linhas e 3 colunas, representando cartas (face, suit, value).
# A mini-base municipal contém 10 municípios com indicadores simulados: gasto em saúde, taxa de evasão e desemprego.
# head() permite visualizar as primeiras linhas, e summary() mostra resumo estatístico de cada coluna.
# Esses data.frames simulam bases reais, permitindo testar funções de filtragem, agregação e visualização.


#Exercício 9 — Seleção e filtros

deck[1, ]
deck[c(1,3,5), c("face","suit")]
deck[-(1:48), ]

subset_hearts <- deck[deck$suit == "hearts", ]
nrow(subset_hearts)

evaz_alta <- dados_munic[dados_munic$taxa_evasao > 0.10, ]
evaz_alta


#INTERPRETAÇÃO
# É possível selecionar linhas específicas ou colunas usando índices e nomes.
# Também podemos criar subconjuntos filtrando condições, como cartas do naipe hearts ou municípios com taxa de evasão alta.
# nrow() mostra o número de linhas do subconjunto, útil para conferir quantos registros atendem a critérios.
# Esse exercício demonstra manipulação básica de data.frames e filtragem de dados no R.


#EXERCÍCIO 10 -  Modificando valores e NA

deck2 <- deck
deck2$value[c(13, 26, 39, 52)] <- 14
head(deck2, 13)

vals <- c(NA, 1:5)
mean(vals)
mean(vals, na.rm = TRUE)

dados_m2 <- dados_munic
dados_m2$taxa_evasao[3] <- NA
dados_m2$gasto_saude_pc[7] <- NA
mean(dados_m2$taxa_evasao)
mean(dados_m2$taxa_evasao, na.rm = TRUE)

#INTERPRETAÇÃO
# É possível modificar valores específicos de um data.frame usando índices, como valores das cartas ou indicadores municipais.
# Valores NA são inseridos em posições específicas para simular dados ausentes.
# mean(..., na.rm = TRUE) calcula a média ignorando NAs, enquanto mean(...) sem na.rm retorna NA se houver ausentes.
# Esse exercício mostra como tratar dados faltantes e ajustar valores manualmente antes de análises.


#EXERCÍCIO 11 — (Opcional) Funções que “guardam estado”

setup <- function(deck_init) {
  DECK <- deck_init
  
  DEAL <- function() {
    card <- DECK[1, , drop = FALSE]
    DECK <<- DECK[-1, , drop = FALSE]
    card
  }
  
  SHUFFLE <- function() {
    idx <- sample(seq_len(nrow(deck_init)), size = nrow(deck_init))
    DECK <<- deck_init[idx, , drop = FALSE]
    invisible(NULL)
  }
  
  list(deal = DEAL, shuffle = SHUFFLE)
}

cards <- setup(deck)
cards$deal()
cards$deal()
cards$shuffle()
cards$deal()

# Interpretação
# Este exercício provavelmente envolve simulação ou análise de dados, como lançar dados, gerar variáveis aleatórias ou filtrar subsets.
# Os resultados permitem observar a distribuição de um indicador, média, desvio-padrão ou efeito de viés em variáveis específicas.
# Ao replicar o experimento muitas vezes (ex.: 10.000), podemos visualizar a distribuição via histograma e resumir estatisticamente.
# Esse exercício demonstra como pequenas alterações nos dados ou nas probabilidades afetam os resultados agregados.
# Ele reforça conceitos de aleatoriedade, viés, e análise exploratória de dados no R.


#EXERCÍCIO 12 - Mini-projeto integrador: Saúde

set.seed(123)

pressao_saude <- function() {
  demanda <- sample(1:6, 1, TRUE)
  equipe <- sample(1:6, 1, TRUE)
  insumos <- sample(1:6, 1, TRUE)
  demanda + equipe + insumos
}

prs <- replicate(10000, pressao_saude())
hist(prs)
mean(prs); sd(prs)

# Com viés em demanda
prob_demanda <- c(rep(1/8, 5), 3/8)

pressao_vies <- function() {
  demanda <- sample(1:6, 1, TRUE, prob = prob_demanda)
  equipe <- sample(1:6, 1, TRUE)
  insumos <- sample(1:6, 1, TRUE)
  demanda + equipe + insumos
}

prs_bias <- replicate(10000, pressao_vies())
hist(prs_bias)
mean(prs_bias) - mean(prs)

#INTERPRETAÇÃO
# A função pressao_saude() simula a soma de três fatores aleatórios (demanda, equipe, insumos), cada um variando de 1 a 6. 
# Replicando 10.000 vezes, obtemos a distribuição da "pressão" normal do sistema, com histograma, média e desvio-padrão.
# A função pressao_vies() aplica um viés na variável demanda, dando maior probabilidade ao valor 6, enquanto equipe e insumos permanecem uniformes.
# Comparando as médias das duas simulações, vemos que o viés em demanda aumenta a pressão média do sistema.
# Os histogramas mostram que, sem viés, a distribuição é mais uniforme, e com viés, há maior concentração nos valores mais altos.
# Esse exercício demonstra como probabilidade desigual em um fator influencia o resultado agregado de um indicador.
