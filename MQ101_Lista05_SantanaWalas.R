
# MQ101 - Lista 05
# Nome : Walas Wendel Martins de Santana
# Data :17/12/2025
# Exercícios: Teste de Hipótese e Regressão


#-----------------------------------


#Preparação do ambiente:

install.packages(c("tidyverse","readr","ggplot2","scales","viridis","
electionsBR"))

set.seed(101)
library(tidyverse)

#**********

knitr::opts_chunk$set(
  echo = TRUE,
  message = FALSE,
  warning = FALSE,
  dpi = 96
)

library(tidyverse)
library(broom)

set.seed(123)


#----------------------------------------

#Geração de base de dados fictícia


n <- 400

dados <- tibble(
  id = 1:n,
  
  idade = round(
    rnorm(n, mean = 40, sd = 12)
  ),
  
  sexo = sample(
    c("F", "M"),
    n,
    replace = TRUE,
    prob = c(0.55, 0.45)
  ),
  
  renda = round(
    rlnorm(n, meanlog = log(2500), sdlog = 0.5),
    0
  ),
  
  escolarid = sample(
    c("fundamental", "medio", "superior"),
    n,
    replace = TRUE,
    prob = c(0.30, 0.40, 0.30)
  ),
  
  ideologia = round(
    runif(n, 0, 10),
    0
  ), # 0 = esquerda, 10 = direita
  
  apoio_gov = rbinom(
    n,
    1,
    plogis(
      -1 +
        0.015 * (idade - 40) +
        0.4 * (sexo == "F") +
        0.5 * (renda > 3000)
    )
  ),
  
  satisf_gov = pmin(
    pmax(
      round(
        3 +
          2 * apoio_gov +
          0.001 * (renda - 2500) +
          rnorm(n, 0, 2),
        0
      ),
      0
    ),
    10
  ),
  
  # 0 = não participou, 1 = participou de protestos
  protesto = rbinom(
    n,
    1,
    plogis(
      -2 +
        0.3 * (ideologia <= 4) -
        0.2 * apoio_gov
    )
  )
)

glimpse(dados)


#----------------------------------------

#EXERCÍCIO 1 - Exploração Descritiva e Gráficos Básicos

#Objetivo:revisar estatística descritiva, gráficos e manipulação básica de dados.


#Estatísticas Descritivas:

#a) Média, mediana, desvio-padrão e quartis de: (idade, renda e satisf_gov)

dados %>%
  summarise(
    # Idade
    idade_media   = mean(idade),
    idade_mediana = median(idade),
    idade_dp      = sd(idade),
    idade_q1      = quantile(idade, 0.25),
    idade_q3      = quantile(idade, 0.75),
    
    # Renda
    renda_media   = mean(renda),
    renda_mediana = median(renda),
    renda_dp      = sd(renda),
    renda_q1      = quantile(renda, 0.25),
    renda_q3      = quantile(renda, 0.75),
    
    # Satisfação com o governo
    satisf_media   = mean(satisf_gov),
    satisf_mediana = median(satisf_gov),
    satisf_dp      = sd(satisf_gov),
    satisf_q1      = quantile(satisf_gov, 0.25),
    satisf_q3      = quantile(satisf_gov, 0.75)
  )

#INTERPRETAÇÃO:
#
# Idade: A média e mediana em torno de 40 anos sugerem que a amostra reflete uma população adulta
# madura, provavelmente ativa economicamente e politicamente, com diversidade suficiente para
# capturar diferentes perspectivas de experiência de vida.
#
# Renda: A média acima da mediana indica que alguns indivíduos possuem rendas elevadas, o que
# evidencia desigualdade econômica na amostra. Isso pode influenciar atitudes políticas e
# satisfação com políticas públicas, criando distâncias perceptíveis entre grupos de renda.
#
# Satisfação com o governo: A variabilidade nas respostas mostra que não há consenso, refletindo
# divisões de opinião possivelmente ligadas a idade, sexo, renda ou ideologia. Alguns indivíduos
# estão satisfeitos, enquanto outros demonstram insatisfação, revelando um cenário político
# heterogêneo.


#---------------------------------------

#Exercício 1.2 — Gráficos

#a) Histograma da renda (com pelo menos 20 quebras):

library(ggplot2)

ggplot(dados, aes(x = renda)) +
  geom_histogram(
    bins = 20,           # pelo menos 20 quebras
    fill = "steelblue",
    color = "coral"
  ) +
  labs(
    title = "Distribuição da Renda",
    x = "Renda",
    y = "Frequência"
  ) +
  theme_minimal()



#b) Histograma ou gráfico de barras da distribuição de satisf_gov:


ggplot(dados, aes(x = satisf_gov)) +
geom_histogram(
  binwidth = 1,        # cada barra corresponde a um ponto da escala 0–10
  fill = "darkgreen",
  color = "lightgoldenrod1"
) +
  labs(
    title = "Distribuição da Satisfação com o Governo",
    x = "Satisfação com o governo",
    y = "Frequência"
  ) +
  theme_minimal()


#Gráfico de barras da distribuição de escolaride
ggplot(dados, aes(x = escolarid)) +
  geom_bar(
    fill = "mediumturquoise",
    color = "lightgray"     # contorno discreto
  ) +
  labs(title = "Distribuição da Escolaridade",
       x = "Escolaridade",
       y = "Frequência") +
  theme_minimal()

#----------------------------------------------

# – COMENTÁRIOS:
#
# A distribuição de renda é assimétrica à direita, com maior concentração em faixas
# mais baixas e poucos indivíduos com rendas elevadas.
#
# A satisfação com o governo concentra-se em valores médios a baixos, indicando
# predominância de insatisfação moderada na amostra.
#
# Em relação ao perfil dos respondentes, há maior proporção de mulheres e a
# escolaridade concentra-se principalmente no ensino médio, seguida por
# ensino fundamental e ensino superior.


#-----------------------------------------------

#Exercício 2 – Escolha de testes estatísticos

#Objetivo: praticar a escolha do teste adequado a partir dos tipos de X e Y.

# Casos:
#
# a) sexo (F/M) e apoio_gov (0/1)
#
# b) escolarid (3 categorias) e apoio_gov (0/1)
#
# c) satisf_gov (0–10) e apoio_gov (0/1)
#
# d) satisf_gov (0–10) e renda (contínua)
#
# e) satisf_gov (0–10) e ideologia (0–10)

# Respostas:

# a) sexo (F/M) e apoio_gov (0/1)
# Tipo de X (sexo): categórica nominal (dicotômica)
# Tipo de Y (apoio_gov): categórica binária
# Teste bivariado sugerido: análise tabular com teste qui-quadrado de independência

# b) escolarid (3 categorias) e apoio_gov (0/1)
# Tipo de X (escolarid): categórica nominal (policategórica)
# Tipo de Y (apoio_gov): categórica binária
# Teste bivariado sugerido: análise tabular com teste qui-quadrado de independência

# c) satisf_gov (0–10) e apoio_gov (0/1)
# Tipo de X (apoio_gov): categórica binária
# Tipo de Y (satisf_gov): contínua (ou ordinal tratada como contínua)
# Teste bivariado sugerido: diferença de médias (teste t de Student)

# d) satisf_gov (0–10) e renda (contínua)
# Tipo de X (renda): contínua
# Tipo de Y (satisf_gov): contínua
# Teste bivariado sugerido: correlação (Pearson) ou regressão linear simples

# e) satisf_gov (0–10) e ideologia (0–10)
# Tipo de X (ideologia): contínua
# Tipo de Y (satisf_gov): contínua
# Teste bivariado sugerido: correlação (Pearson) ou regressão linear simples


#---------------------------------------

# Exercício 3 – Teste qui-quadrado: sexo e apoio ao governo

# Objetivo: 
# Aplicar análise tabular e teste de independência (qui-quadrado).


# 3.1 - Tabela de contingência e proporções:

# Tabela de contingência
tab_sexo_apoio <- table(dados$sexo, dados$apoio_gov)
tab_sexo_apoio

# Proporções por coluna
prop.table(tab_sexo_apoio, margin = 2)

# 3.2 - Hipóteses:

# H0: não há associação entre sexo e apoio ao governo na população.
# H1: há associação entre sexo e apoio ao governo na população.


# 3.3 - Teste qui-quadrado

chisq.test(tab_sexo_apoio)


# 3.4 - Interpretação do teste qui-quadrado

# Valor do qui-quadrado: 0.68956
# Graus de liberdade (df): 1
# Valor-p: 0.4063

# Como o valor-p (0.4063) é maior que 0.05, não rejeitamos a hipótese nula (H0).
# Em termos substantivos, isso significa que não há evidência estatística suficiente
# para afirmar que o apoio ao governo difere entre homens e mulheres na amostra.
# Ou seja, o sexo não está associado ao apoio ao governo; parecem independentes.



# 3.5 - Gráfico de barras (proporções dentro de cada sexo)


library(ggplot2)
library(scales)

ggplot(dados, aes(x = sexo, fill = factor(apoio_gov))) +
  geom_bar(position = "fill") +
  scale_y_continuous(labels = percent) +
  scale_fill_manual(
    values = c("0" = "#1f78b4",  # azul para 'não apoia'
               "1" = "#33a02c")  # verde para 'apoia'
  ) +
  labs(
    x = "Sexo",
    y = "Proporção",
    fill = "Apoio ao governo",
    title = "Distribuição do apoio ao governo por sexo"
  ) +
  theme_minimal()



# COMENTÁRIO SOBRE O PADRÃO VISUAL

# O gráfico mostra que a proporção de apoio ao governo é muito similar entre homens e mulheres.
# A barra azul (não apoia) e a barra verde (apoia) têm alturas parecidas para F e M.
# Esse padrão visual é coerente com o resultado do teste qui-quadrado,
# que indicou p-value = 0.4063, ou seja, não há evidência estatística de associação
# entre sexo e apoio ao governo.


#-----------------------------------------


#Exercício 4 – Diferença de médias: renda entre apoiadores e não apoiadores


# 4.1 - Resumo numérico de renda por apoio_gov

library(dplyr)

dados %>%
  group_by(apoio_gov) %>%
  summarise(
    media_renda = mean(renda),
    sd_renda    = sd(renda),
    n           = n()
  )


# 4.2 - Hipóteses:

# H0: média da renda dos que apoiam = média da renda dos que não apoiam
# H1: média da renda dos que apoiam ≠ média da renda dos que não apoiam


# 4.3 - Teste t para diferença de médias (variâncias desiguais:

t.test(renda ~ apoio_gov, data = dados)


# 4.4 - Interpretação do teste t para diferença de médias de renda:

# Estimativa da diferença de médias:
# Média dos que apoiam (apoio_gov = 1): 3025.48
# Média dos que não apoiam (apoio_gov = 0): 2772.36
# Diferença estimada: 3025.48 - 2772.36 ≈ 253.12

# Intervalo de confiança de 95% para a diferença: -576.66 a 70.41
# Observação: o intervalo inclui zero, indicando que a diferença pode não ser real na população

# Valor-p: 0.1247

# Conclusão a 5%:
# Como p-value > 0.05, não rejeitamos H0.
# Não há evidência suficiente para afirmar que
# a renda média de apoiadores é diferente da renda média de não apoiadores.
# Embora a média dos apoiadores seja um pouco maior na amostra, essa diferença
# não é estatisticamente significativa.


# 4.5 - Boxplot de renda por apoio_gov

library(ggplot2)

ggplot(dados, aes(x = factor(apoio_gov), y = renda, fill = factor(apoio_gov))) +
  geom_boxplot() +
  scale_fill_manual(values = c("0" = "#1f77b4", "1" = "#ff7f0e")) +
  labs(
    x = "Apoio ao governo",
    y = "Renda",
    fill = "Apoio ao governo",
    title = "Boxplot de renda por apoio ao governo"
  ) +
  theme_minimal()


# ANÁLISE DO BOXPLOT:

# O boxplot mostra que a renda tende a ser maior entre apoiadores do governo.
# No entanto, o teste t indica que essa diferença não é estatisticamente significativa (valor-p= 0.1247 e 
# o intervalo de confiança inclui zero).
# O gráfico evidencia a dispersão, mediana e possíveis outliers.


#------------------------------------------


#Exercício 5 – Correlação: renda, ideologia e satisfação com o governo

#Objetivo:trabalhar correlação, gráfico de dispersão e interpretação conjunta.


# 5.1 - Matriz de correlação de Pearson:


dados %>%
  select(renda, ideologia, satisf_gov) %>%
  cor(use = "complete.obs")



# 5.2 - Interpretação qualitativa das correlações:


# renda x satisf_gov: positiva, relativamente forte (r ≈ 0.59)
# Pessoas com maior renda tendem a mostrar mais satisfação com o governo.

# renda x ideologia: positiva, fraca (r ≈ 0.02)
# Quase nenhuma relação entre renda e posição ideológica.

# ideologia x satisf_gov: negativa, fraca (r ≈ -0.08)
# Indivíduos mais à direita apresentam ligeira tendência a menor satisfação, mas associação muito fraca.


# 5.3 -  Gráfico de dispersão com linha de tendência:


library(ggplot2)

ggplot(dados, aes(x = renda, y = satisf_gov)) +
  geom_point(alpha = 0.4, color = "#d62728") +
  geom_smooth(method = "lm", se = TRUE, color = "#7f7f7f") +
  labs(
    x = "Renda",
    y = "Satisfação com o governo",
    title = "Relação entre renda e satisfação com o governo"
  ) +
  theme_minimal()



# 5.4 - ANÁLISE GRÁFICA + RESULTADOS DA CORRELAÇÃO:

# O gráfico mostra uma tendência clara de aumento da satisfação com o governo conforme a renda cresce.
# A linha de regressão reforça essa relação positiva, que é relativamente forte (r ≈ 0.59).
# Há alguma dispersão entre os pontos, mas o padrão geral confirma que pessoas com renda maior tendem a estar mais satisfeitas.
# O intervalo de confiança da linha sugere que essa associação é consistente.



#------------------------------------

# Exercício 6 – Regressão linear simples:satisfação e renda


# 6.1 - Estimar modelo de regressão linear simples:

# Modelo: satisf_gov_i = β0 + β1 * renda_i + ε_i
mod1 <- lm(satisf_gov ~ renda, data = dados)

# Visualizar resumo do modelo
summary(mod1)


# 6.2 - INTERPRETAÇÃO:


# 6.2 - Interpretação do modelo de regressão satisf_gov ~ renda

# Intercepto (β0 = 1.346):
# Este é o valor previsto de satisfação com o governo quando a renda é zero.
# Na prática, essa interpretação literal não faz muito sentido, pois ninguém tem renda exatamente zero na amostra.

# Coeficiente da renda (β1 = 0.001017):
# Indica que, para cada aumento de R$ 1 na renda, a satisfação com o governo aumenta em aproximadamente 0.001 pontos.
# Reescalando: um aumento de R$ 1.000 na renda está associado a um aumento esperado de ~1 ponto na satisfação.
# O sinal é positivo, mostrando que maior renda tende a se associar a maior satisfação.

# Valor-p associado à renda (< 2e-16):
# Extremamente baixo, indicando evidência estatística forte de que a renda está associada à satisfação.
# Portanto, rejeitamos H0 de coeficiente igual a zero a 5% de significância.



#------------------------------------------


# 6.3 - Usando broom para tabela organizada:

library(broom)
tidy(mod1)


# 6.4 - Gráfico de dispersão com linha de regressão:

library(ggplot2)
ggplot(dados, aes(x = renda, y = satisf_gov)) +
  geom_point(alpha = 0.4) +
  geom_smooth(method = "lm", se = TRUE, color = "blue") +
  labs(x = "Renda", y = "Satisfação com o governo")


# Análise do output do modelo lm(satisf_gov ~ renda):

# Estimativas (Estimate):
# Intercepto = 1.35: valor base previsto de satisf_gov quando renda = 0
# Renda = 0.00102: cada R$1 a mais na renda aumenta a satisfação em 0.001 ponto
# (aproximadamente +1 ponto para cada R$1000 de aumento)

# Erros-padrão (Std. Error):
# Intercepto = 0.227: indica boa precisão da estimativa do intercepto
# Renda = 0.0000692: estimativa muito precisa do coeficiente da renda

# Estatísticas t (t value):
# Intercepto = 5.94: coeficiente significativamente diferente de zero
# Renda = 14.7: coeficiente da renda altamente significativo

# Valores-p (Pr(>|t|)):
# Intercepto = 6.3e-09: muito menor que 0.05, rejeita H0 de intercepto = 0
# Renda =  < 2e-16 - muito menor que 0.05, rejeita H0 de coeficiente da renda = 0

# O coeficiente da renda é positivo e altamente significativo, com baixo erro-padrão e alto t.
# Isso confirma que existe uma associação linear positiva e estatisticamente confiável
# entre renda e satisfação com o governo.


# 6.4 - Gráfico de dispersão com reta de regressão:


ggplot(dados, aes(x = renda, y = satisf_gov)) +
  geom_point(alpha = 0.4, color = "#1f78b4") +
  geom_smooth(method = "lm", se = TRUE, color = "#33a02c") +
  labs(
    x = "Renda",
    y = "Satisfação com o governo",
    title = "Relação entre renda e satisfação com o governo"
  ) +
  theme_minimal()


# O gráfico de dispersão mostra que a satisfação com o governo tende a aumentar conforme a renda cresce.
# A reta de regressão inclinada para cima confirma o sinal positivo de β̂1.
# O coeficiente estimado (β̂1 = 0,00102) indica que um aumento de R$ 1.000 na renda
# está associado, em média, a cerca de +1 ponto na satisfação.
# O p-valor muito baixo (2,08e-39) mostra que essa relação é estatisticamente significativa
# e dificilmente ocorre por acaso.


#----------------------------------------


# Exercício 7 – Diagnóstico simples do modelo

# Objetivo: 
# introduzir diagnóstico básico de regressão de forma visual.Usando o modelo do Exercício 6 (mod1
):

  
# 7.1 - Extração de resíduos e valores ajustados do modelo
  
  library(broom)

dados_diag <- augment(mod1)

# Visualizar a estrutura do objeto com diagnósticos
glimpse(dados_diag)


# 7.2 - Gráfico de resíduos vs valores ajustados: 


ggplot(dados_diag, aes(x = .fitted, y = .resid)) +
  geom_point(alpha = 0.4, color = "#1f78b4") +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  labs(
    x = "Valores ajustados",
    y = "Resíduos",
    title = "Resíduos vs Valores ajustados"
  ) +
  theme_minimal()



#QQ-plot dos resíduos:

ggplot(dados_diag, aes(sample = .resid)) +stat_qq() +stat_qq_line()



# 7.3 - Diagnóstico dos resíduos

# Resíduos vs valores ajustados:
# Há um leve aumento da dispersão dos resíduos conforme os valores ajustados aumentam.
# Isso sugere um indício moderado de heterocedasticidade.
# O padrão não é muito forte, mas merece atenção.

# QQ-plot dos resíduos:
# Os pontos seguem, em geral, a linha teórica.
# Indica que os resíduos estão aproximadamente distribuídos de forma normal.
# Pequenos desvios aparecem nas extremidades, o que é comum.


# 7.4 - Importância dos gráficos de diagnóstico:

# O gráfico de resíduos ajuda a detectar problemas como heterocedasticidade e não linearidade.
# O QQ-plot permite avaliar se o pressuposto de normalidade dos erros é razoável.
# Esses diagnósticos são importantes para a validade de testes e intervalos de confiança.




#---------------------------------------------


#Exercício 8 – Regressão com variável dummy e diferença de médias

# Objetivo:
# Conectar o teste \(t\)de diferença de médias com regressão que
# inclui uma variável dummy.


# 8.1 - Regressão linear simples: satisfação ~ apoio_gov

# Apoio_gov é indicadora: 0 = não apoia, 1 = apoia

mod2 <- lm(satisf_gov ~ apoio_gov, data = dados)
summary(mod2)



# 8.2 - Calcular médias de satisf_gov por grupo de apoio_gov:

dados %>%
  group_by(apoio_gov) %>%
  summarise(
    media_satisf = mean(satisf_gov),
    sd_satisf    = sd(satisf_gov),
    n            = n()
  )


# A média do grupo apoio_gov = 0 corresponde ao intercepto (β0)
# A diferença entre as médias dos grupos (apoio_gov=1 - apoio_gov=0) corresponde ao coeficiente β1


# 8.3 - Comparação com os coeficientes do modelo mod2:

summary(mod2)


# β0 = média de satisf_gov para quem não apoia (apoio_gov = 0)
# β1 = acréscimo médio em satisf_gov para quem apoia (apoio_gov = 1), ou seja, diferença entre as médias

# 8.4 - Teste t para diferença de médias entre os dois grupos:

t.test(satisf_gov ~ apoio_gov, data = dados)


# Comparação de p-valores entre regressão e t-test

# No summary(mod2), o p-valor do coeficiente "apoio_gov" é < 2e-16.
# No t.test(satisf_gov ~ apoio_gov), o p-valor também é < 2.2e-16.
# Ambos os testes mostram que a diferença na satisfação com o governo entre quem apoia e quem não apoia é altamente significativa.
# Ou seja, os dois métodos confirmam a mesma conclusão: há uma diferença clara entre os grupos.
# A regressão linear com variável indicadora e o teste t de duas amostras são matematicamente equivalentes neste caso.


#-----------------------------------------------


# EXERCÍCIO 9 - Desafio Final:

#estudar a relação entre ideologia e satisfação com o governo,considerando que:
#pessoas com renda mais alta podem avaliar o governo de forma diferente;
#apoiadores do governo tendem, em média, a ser mais satisfeitos.

# 9.1 - Exploração inicial com gráficos

# Gráfico de dispersão de ideologia (x) por satisfacao com governo (y)
# Diferenciando os grupos por apoio_gov e adicionando linha de tendência para cada grupo


library(ggplot2)

ggplot(dados, aes(x = ideologia, y = satisf_gov, color = factor(apoio_gov))) +
  geom_point(alpha = 0.5) +
  geom_smooth(method = "lm", se = TRUE) +
  labs(
    x = "Ideologia (0 = esquerda, 10 = direita)",
    y = "Satisfação com o governo",
    color = "Apoio ao governo"
  ) +
  theme_minimal()


# O gráfico mostra dois padrões conforme o apoio ao governo:
# Apoiadores (linha azul): satisfação geralmente mais alta, caindo levemente com ideologia mais à direita.
# Não apoiadores (linha vermelha): satisfação mais baixa, aumentando levemente com ideologia mais à direita.
# Assim, apoiar o governo parece influenciar mais a satisfação do que a ideologia isoladamente.


#-------------------------------------------


# 9.2 - Modelos de regressão

# Modelo A: regressão simples de satisf_gov em função de ideologia
modA <- lm(satisf_gov ~ ideologia, data = dados)
summary(modA)

# Modelo B: regressão ajustando também para renda e apoio_gov
modB <- lm(satisf_gov ~ ideologia + renda + apoio_gov, data = dados)
summary(modB)


#ANÁLISE:

# Modelo A (satisf_gov ~ ideologia)
# Coeficiente de ideologia: -0.0747
# Cada ponto a mais à direita na ideologia está associado a uma leve queda (~0,075 ponto) na satisfação média com o governo.
# Valor-p: 0.112 = não há evidência estatística significativa de associação.
# Isoladamente, a ideologia tem efeito fraco e não significativo sobre a satisfação.

# Modelo B (satisf_gov ~ ideologia + renda + apoio_gov)
# Coeficiente de ideologia: -0.0499
# Efeito ainda negativo, mas menor; cada ponto a mais à direita na ideologia 
# reduz em ~0,05 ponto a satisfação, controlando renda e apoio ao governo.
# Valor-p: 0.143 → continua não significativo.

# Comparação com o Modelo A: incluir renda e apoio ao governo diminui levemente o efeito de ideologia e mantém a falta de significância.
# Conclui-se que: ideologia isoladamente tem pouco impacto; renda e apoio ao governo são muito mais relevantes para explicar satisfação.


#------------------------------------


# 9.3 Diagnóstico básico do Modelo B

library(ggplot2)
library(broom)

# Extrair resíduos e valores ajustados
dados_diagB <- augment(modB)

# 1) Gráfico de resíduos vs valores ajustados
ggplot(dados_diagB, aes(x = .fitted, y = .resid)) +
  geom_point(alpha = 0.5) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  labs(x = "Valores ajustados", y = "Resíduos", 
       title = "Resíduos vs Valores Ajustados - Modelo B")


# 2) QQ-plot dos resíduos
ggplot(dados_diagB, aes(sample = .resid)) +
  stat_qq() +
  stat_qq_line(color = "blue") +
  labs(title = "QQ-Plot dos Resíduos - Modelo B")


# 3) Gráfico de valores observados vs previstos por ideologia, fixando apoio_gov
# Exemplo: apoio_gov = 0
ggplot(dados_diagB[dados_diagB$apoio_gov == 0, ], aes(x = ideologia, y = satisf_gov)) +
  geom_point(alpha = 0.5) +
  geom_line(aes(y = .fitted), color = "blue") +
  labs(title = "Satisfação observada vs prevista (apoio_gov = 0)",
       x = "Ideologia", y = "Satisfação com o governo")



# Análise dos diagnósticos do Modelo B

# Com base nos gráficos:

# O gráfico de resíduos vs valores ajustados não mostra padrões claros, 
# apenas alguma variação na dispersão, sugerindo leve heterocedasticidade.

# O QQ-plot indica que os resíduos seguem razoavelmente a normalidade, 
# com pequenas discrepâncias nas extremidades.

# O gráfico de valores observados vs previstos por ideologia (com apoio_gov fixo) 
# mostra que o modelo acompanha bem a tendência dos dados, sem desvios sistemáticos.

# Dessa forma:
# Os diagnósticos visuais sugerem que o Modelo B não apresenta problemas graves 
# de especificação ou ajuste, e as suposições básicas do modelo linear estão, em geral, atendidas.


#-----------------------------------------------

# Síntese da análise sobre ideologia e satisfação com o governo

# A análise indica que, isoladamente (Modelo A), a ideologia tem efeito negativo sobre a satisfação com o governo, 
# ou seja, pessoas mais à direita tendem a relatar uma satisfação ligeiramente menor, mas esse efeito não é estatisticamente significativo (p ≈ 0,11). 
# Quando incluímos renda e apoio ao governo no Modelo B, o coeficiente de ideologia se mantém negativo, mas diminui de magnitude e continua não significativo (p ≈ 0,14). 
# Isso sugere que o apoio ao governo e a renda são fatores muito mais determinantes para a satisfação do que a posição ideológica isolada. 

# Os gráficos mostram padrões consistentes: apoiadores do governo têm, em geral, satisfação mais alta, independentemente da ideologia, 
# e a variação da satisfação com a ideologia é relativamente pequena. 
# Os diagnósticos de resíduos indicam que os pressupostos do modelo linear são razoavelmente atendidos, 
# sem sinais claros de problemas graves de especificação ou ajuste.

# Quanto à interpretação causal, os modelos fornecem associações, mas não permitem afirmar que a ideologia causa mudanças na satisfação. 
# Limitações incluem ausência de controle para variáveis adicionais, potencial viés de confusão e natureza observacional dos dados. 
# Em resumo, a ideologia tem efeito pequeno e não significativo, enquanto apoio ao governo e renda são fatores mais relevantes, 
# e a análise é descritiva, adequada para entender padrões, mas não para estabelecer causalidade.
