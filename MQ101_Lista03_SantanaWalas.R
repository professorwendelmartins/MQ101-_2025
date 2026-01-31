# MQ101 - Lista 03
# Nome : Walas Wendel Martins de Santana
# Data :09/10/2025
# Exercícios - Gráficos e Visualização de Dados(ggplot2)



set.seed(101)
library(tidyverse)
library(ggplot2)
library(readr)
library(scales)
library(viridis)



#1. Aquecimento – Tabela vs. Gráfico

# Objetivo: comparar leitura em tabela e gráfico # Passos: carregar base cars, mostrar primeiras linhas, fazer gráfico de dispersão


install.packages(c("tidyverse","readr","ggplot2","scales","viridis","
electionsBR"))
set.seed(101)
library(tidyverse)
install.packages(c("tidyverse", "readr", "ggplot2", "scales", "viridis", "electionsBR"))


# Pacotes
library(tidyverse)

# Base interna
data(cars)

# Mostrar primeiras linhas
head(cars, 10)

# Gráfico de dispersão
ggplot(cars, aes(x = speed, y = dist)) +
  geom_point(color = "blue") +
  labs(title = "Dispersão: velocidade vs distância",
       x = "Velocidade (mph)",
       y = "Distância de frenagem (ft)")


#Interpretação: o gra´fico mostra que a distância da frenangem aumenta conforme cresce a veloicidade, 
#mas com grande dispersão. Significs que outros fatores podem aumentar a dispersão, como tipo de freio ou condições de pista.

sessionInfo()


#2.Distribuições univariadas e grupos

data(mtcars)

mtcars <- mtcars %>%
  mutate(cyl = as.factor(cyl))

# Histograma por grupo
ggplot(mtcars, aes(x = mpg, fill = cyl)) +
  geom_histogram(alpha = 0.6, position = "identity", bins = 10) +
  labs(title = "Distribuição de mpg por número de cilindros",
       x = "Milhas por galão",
       y = "Frequência")



#INTERPRETAÇÃO:carros com 4 cilindros tem mais eficiência de combustível.
#Já os de 6 e 8 cilindros apresentam distribuições deslocadas para baixo.



#3 - Série temporal simples

library(tidyverse)

# Série temporal AirPassengers
ap <- tibble(
  date = seq(as.Date("1949-01-01"), by = "month", length.out = length(AirPassengers)),
  n = as.numeric(AirPassengers),
  year = format(date, "%Y"),
  month = format(date, "%m")
)

ggplot(ap, aes(x = date, y = n)) +
  geom_line(color = "darkred") +
  labs(title = "Passageiros de avião ao longo do tempo",
       x = "Ano",
       y = "Número de passageiros")


#INTERPRETAÇÃO: A série mostra tendência clara de crescimento no número de 
#passageiros ao longo dos anos, ascompanhada de forte sazonalidade mensal.
#Isso significa mudanças econômicas e sociais do período e expansão contínua da aviação.



#4 - Relações bivariadas e transformações

ggplot(mtcars, aes(x = wt, y = mpg)) +
  geom_point() +
  geom_smooth(method = "lm", se = FALSE, color = "blue") +
  labs(title = "Consumo vs Peso do carro",
       x = "Peso (1000 lbs)",
       y = "Milhas por galão")


#INTERPRETAÇÃO: O gráfico de dispersão entre peso e consumo mostra relação negativa:
#carros mais pesados tendem a consumir mais combustível.

#5 - Facetas (comparar subgrupos)

mtcars <- mtcars |>
  mutate(am = factor(am, labels = c("Automtico","Manual")))



#6 - Simulação I – Correlação controlada


set.seed(101)
n <- 1000; rhos <- c(0.2, 0.6, 0.9)

sim <- purrr::map_dfr(rhos, \(rho) {
  x <- rnorm(n); e <- rnorm(n)
  y <- rho*x + sqrt(1 - rho^2)*e
  tibble(rho = rho, x = x, y = y)
})

ggplot(sim, aes(x = x, y = y)) +
  geom_point(alpha = 0.3) +
  facet_wrap(~rho) +
  labs(title = "Níveis de correlação simulados",
       x = "X",
       y = "Y")


#INTERPRETAÇÃO: Conforme o coeficiente de correlação aumenta, os pontos se alinham mais fortemente em torno de uma reta
#Com correlação baixa, há dispersão ampla; com correlação alta, a nuvem fica "apertada".


#7 - Simulação II – Diferenças entre grupos


library(tidyverse)

# Simulação
set.seed(101)
n <- 1000
df_grupos <- tibble(
  grupo = rep(c("A","B"), each = n),
  valor = c(rnorm(n, mean = 0, sd = 1),   # Grupo A: média 0, sd 1
            rnorm(n, mean = 1, sd = 1.8)) # Grupo B: média 1, sd 1.8
)

# Histogramas
ggplot(df_grupos, aes(x = valor, fill = grupo)) +
  geom_histogram(alpha = 0.6, position = "identity", bins = 30) +
  labs(title = "Distribuições simuladas: Grupo A vs Grupo B")

#INTERPRETAÇÃO:
#O Grupo A apresenta distribuição centrada em torno de zero, com menor dispersão.
#O Grupo B tem média deslocada para 1 e maior variabilidade, refletindo o desvio padrão maior.
#Isso aparece nos histogramas e boxplots, onde o Grupo B é mais espalhado. # A simulação mostra como diferenças em média e SD alteram o formato das distribuições.


#Densidades
ggplot(df_grupos, aes(x = valor, color = grupo)) +
  geom_density(size = 1.2) +
  labs(title = "Densidade das distribuições")

# Boxplot
ggplot(df_grupos, aes(x = grupo, y = valor, fill = grupo)) +
  geom_boxplot(alpha = 0.7) +
  labs(title = "Boxplot dos grupos")

# Violin plot
ggplot(df_grupos, aes(x = grupo, y = valor, fill = grupo)) +
  geom_violin(alpha = 0.7) +
  labs(title = "Violin plot dos grupos")


# Interpretação: 
# Os boxplots e violin plots reforçam que o Grupo B tem maior amplitude de valores. 
# A densidade mostra que o Grupo B é mais espalhado, enquanto o Grupo A é mais concentrado. 
# Essa comparação evidencia como parâmetros estatísticos diferentes geram distribuições distintas.


#EXERCÍCIO 8 - educ_saude.csv – exploração e gráficos


#Objetivo: Relacionar uma variável de educação com uma variável de saúde, explorando os dados e criando gráficos.
#Investigar se existe relação entre:(anos_estudo × pressao_sistolica)

#Passos:

#1 - Carregar arquivos

library(readr)
library(dplyr)
library(ggplot2)


# Explorar estrutura
glimpse(educ_saude)

# Ver nomes das colunas
names(educ_saude)

# Ver primeiras linhas
head(educ_saude)


#Histograma — anos de estudo (Educação)
ggplot(educ_saude, aes(x = anos_estudo)) +
  geom_histogram(bins = 15) +
  labs(
    title = "Distribuição dos anos de estudo",
    x = "Anos de estudo",
    y = "Frequência"
  )

#INTERPRETAÇÃO:maioria entre 8 e 12 anos; 
#poucos casos com escolaridade muito baixa ou muito alta


#Histograma — pressão sistólica (Saúde)
ggplot(educ_saude, aes(x = pressao_sistolica)) +
  geom_histogram(bins = 15) +
  labs(
    title = "Distribuição da pressão sistólica",
    x = "Pressão sistólica",
    y = "Frequência"
  )

#INTERPRETAÇÃO: A pressão sistólica está concentrada em valores próximos de:110 a 140 mmHg


#Densidade — pressão sistólica

ggplot(educ_saude, aes(x = pressao_sistolica)) +
  geom_density(alpha = 0.4) +
  labs(
    title = "Densidade da pressão sistólica",
    x = "Pressão sistólica",
    y = "Densidade"
  )

#Interpretação: Mostra a forma da distribuição:pico central → maioria com pressão moderada
#cauda à direita → alguns casos com pressão alta


#Boxplot — pressão sistólica
ggplot(educ_saude, aes(y = pressao_sistolica)) +
  geom_boxplot() +
  labs(
    title = "Boxplot da pressão sistólica",
    y = "Pressão sistólica"
  )


#Dispersão — Educação × Saúde
  
  ggplot(educ_saude, aes(x = anos_estudo, y = pressao_sistolica)) +
  geom_point(alpha = 0.6) +
  geom_smooth(method = "lm", se = FALSE) +
  labs(
    title = "Relação entre anos de estudo e pressão sistólica",
    x = "Anos de estudo",
    y = "Pressão sistólica"
  )
  

#INTERPRETAÇÃO:O gráfico de dispersão entre anos de estudo e pressão sistólica
#não mostra uma relação forte entre educação e saúde cardiovascular. A linha de tendência permanece quase horizontal, 
#indicando que o aumento da escolaridade não está associado a uma redução significativa da pressão sistólica. 
#Além disso, observa-se grande variabilidade nos níveis de pressão em todos os grupos educacionais, 
#sugerindo que outros fatores, como idade e condições clínicas, influenciam mais diretamente esse indicador de saúde.

  
#Facetas — relação por sexo
  
  ggplot(educ_saude, aes(x = anos_estudo, y = pressao_sistolica)) +
    geom_point(alpha = 0.6) +
    facet_wrap(~ sexo) +
    labs(
      title = "Educação e pressão sistólica por sexo",
      x = "Anos de estudo",
      y = "Pressão sistólica"
    )
  
  
#INTERPRETAÇÃO:  
# O gráfico apresenta a relação entre anos de estudo e pressão sistólica separada por sexo (F e M).
# Em ambos os grupos, observa-se grande dispersão dos pontos, indicando ausência de relação forte
# entre escolaridade e pressão arterial. A tendência é praticamente horizontal, sugerindo associação fraca.
# Nota-se que homens e mulheres possuem padrões semelhantes, com pressão variando amplamente em todos os níveis educacionais.
# Valores elevados de pressão aparecem em ambos os sexos, mostrando que outros fatores além da educação influenciam mais esse indicador.

#Correlação numérica
  cor(educ_saude$anos_estudo, educ_saude$pressao_sistolica, use = "complete.obs")


#INTERPRETAÇÃO:A correlação entre anos de estudo e pressão sistólica foi de -0.0006, 
#valor praticamente nulo. Isso indica ausência de associação linear entre escolaridade 
#e pressão arterial no conjunto de dados analisado, sugerindo que outros fatores têm maior 
#influência sobre esse indicador de saúde.
  

  
#EXERCÍCIO 9 educ_saude.csv – figura final

#Objetivo. Contar uma história em um gráfico (título, eixos, legenda, caption, escala adequada).


#História do gráfico: Os anos de estudo não apresentam associação forte com a pressão sistólica, 
#e esse padrão é semelhante entre homens e mulhereS,
  
  library(ggplot2)
  
  ggplot(educ_saude, aes(x = anos_estudo,
                         y = pressao_sistolica,
                         color = sexo)) +
    geom_point(alpha = 0.5) +
    geom_smooth(method = "lm", se = FALSE) +
    
    labs(
      title = "Educação e Saúde: anos de estudo e pressão sistólica",
      subtitle = "A escolaridade não mostra associação linear forte com a pressão arterial",
      x = "Anos de estudo (nível educacional)",
      y = "Pressão sistólica (mmHg)",
      color = "Sexo",
      caption = "Fonte: Base educ_saude.csv | Relação fraca (correlação ≈ 0)"
    ) +
    
    theme_minimal() +
    theme(
      plot.title = element_text(face = "bold", size = 14),
      plot.subtitle = element_text(size = 11)
    )
  
# Figura final: observa-se grande dispersão dos pontos e uma linha de tendência quase horizontal,
# indicando ausência de relação linear significativa entre anos de estudo e pressão sistólica.
# O padrão é semelhante entre homens e mulheres, sugerindo que outros fatores explicam melhor a variação da pressão arterial.


  sessionInfo()
  