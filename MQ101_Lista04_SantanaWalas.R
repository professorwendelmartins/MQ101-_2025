# MQ101 - Lista 04
# Nome : Walas Wendel Martins de Santana
# Data :23/11/2025
# Exercícios - Probabilidade e Inferência Estatística

#--------------------------------------
#Exercício 1 — Moeda viesada (p = 0,3)

set.seed(123)

set.seed(101)

# Probabilidade teórica de cara
p_cara <- 0.3

# Tamanhos de amostra
n_vec <- c(1, 10, 100, 1000, 10000)

# Data frame para armazenar os resultados
result <- data.frame(
  n      = n_vec,
  p_cara = NA_real_
)

# Loop para simular os lançamentos
for (i in seq_along(n_vec)) {
  
  # Simula n lançamentos (1 = cara, 0 = coroa)
  x <- rbinom(n = n_vec[i], size = 1, prob = p_cara)
  
  # Proporção observada de caras
  result$p_cara[i] <- mean(x)
}

# Inspecionar resultados
print(result)

# Gráfico de linha: proporção observada vs número de lançamentos
plot(result$n, result$p_cara,
     type = "b",
     log = "x",
     xlab = "Número de lançamentos (escala log)",
     ylab = "Proporção observada de caras",
     main = "Frequência relativa vs Probabilidade teórica")

# Linha horizontal da probabilidade teórica
abline(h = p_cara, lty = 2, col = "red")

# Legenda
legend("topright",
       legend = c("Proporção observada", "Probabilidade teórica (0,3)"),
       lty = c(1, 2),
       col = c("black", "red"))


#INTERPRETAÇÃO: Observa-se que, para amostras pequenas (n = 1 ou 10),
# a proporção de caras pode variar bastante.
# À medida que o número de lançamentos aumenta,
# a frequência relativa observada se aproxima da probabilidade teórica 0,3.
# Isso ilustra a Lei dos Grandes Números: no longo prazo,
# a frequência observada tende à probabilidade verdadeira.


#Exercício 2 — Bernoulli e Binomial (Satisfação na UBS)

set.seed(123)

# Parâmetros
p <- 0.65   # probabilidade verdadeira de satisfação
n <- 20     # tamanho da amostra

# (1) Simulação de uma amostra Bernoulli (1 = satisfeito, 0 = não satisfeito)
y <- rbinom(n, size = 1, prob = p)

# (2) Contar o número de satisfeitos na amostra
num_satisfeitos <- sum(y)

# Mostrar resultado da simulação
cat("Número de satisfeitos na amostra simulada:", num_satisfeitos, "\n")

# (3a) Probabilidade de observar exatamente 12 satisfeitos em 20 entrevistas
prob_12 <- dbinom(12, size = n, prob = p)

cat("P(S = 12) =", prob_12, "\n")

# (3b) Probabilidade de observar pelo menos 12 satisfeitos (S >= 12)
prob_12_ou_mais <- 1 - pbinom(11, size = n, prob = p)

cat("P(S >= 12) =", prob_12_ou_mais, "\n")


#INTERPRETAÇÃO:

# Resultado da amostra:
# Em uma simulação de 20 entrevistas, 12 pessoas disseram estar satisfeitas com o atendimento.
# Isso significa que pouco mais da metade dos entrevistados relatou satisfação.

# Probabilidade de exatamente 12 satisfeitos:
# A chance de encontrar exatamente 12 satisfeitos em 20 entrevistas é de cerca de 16%.
# Em termos substantivos: se repetíssemos muitas vezes esse levantamento,
# em aproximadamente 1 a cada 6 ocasiões observaríamos esse mesmo resultado.

# Probabilidade de pelo menos 12 satisfeitos:
# A chance de encontrar 12 ou mais satisfeitos é de cerca de 76%.
# Em termos substantivos: é bastante provável que, em uma amostra de 20 pessoas,
# a maioria esteja satisfeita.
# Esse resultado reforça que o nível de satisfação da população (estimado em 65%)
# se manifesta de forma consistente nas entrevistas.


#Exercício 3 — Probabilidade condicional e independência (Base Saúde)

set.seed(123)

N <- 5000

# (1) Gerar base sintética de saúde
dados_saude <- data.frame(
  sexo       = sample(c("F", "M"), size = N, replace = TRUE, prob = c(0.55, 0.45)),
  fumante    = rbinom(N, 1, 0.22),
  hipertenso = rbinom(N, 1, 0.30)
)

# (2) Estimar probabilidades

# Probabilidade marginal de ser fumante
P_fumante <- mean(dados_saude$fumante == 1)

# Probabilidade condicional de ser fumante dado sexo feminino
P_fumante_F <- mean(dados_saude$fumante[dados_saude$sexo == "F"] == 1)

# Probabilidade condicional de ser fumante dado sexo masculino
P_fumante_M <- mean(dados_saude$fumante[dados_saude$sexo == "M"] == 1)

# Mostrar resultados
cat("P(fumante = 1) =", P_fumante, "\n")
cat("P(fumante = 1 | sexo = F) =", P_fumante_F, "\n")
cat("P(fumante = 1 | sexo = M) =", P_fumante_M, "\n")


#Gráfico de barras — Proporção de fumantes por sexo

library(dplyr)
library(ggplot2)

tab_fumo <- dados_saude |>
  group_by(sexo) |>
  summarise(prop_fumante = mean(fumante))

ggplot(tab_fumo, aes(x = sexo, y = prop_fumante)) +
  geom_col() +
  labs(
    title = "Proporção de fumantes por sexo",
    x = "Sexo",
    y = "Proporção de fumantes"
  ) +
  theme_minimal()

# Interpretação dos resultados observados:

# 1. Probabilidade marginal de ser fumante:
# P(fumante = 1) = 0.2112 → Aproximadamente 21% da população simulada é fumante.
# Isso significa que, em cada 100 pessoas, cerca de 21 relataram hábito de fumar.

# 2. Probabilidade condicional de ser fumante dado sexo feminino:
# P(fumante = 1 | sexo = F) = 0.2179 → Entre as mulheres, cerca de 22% são fumantes.
# Ou seja, a proporção de fumantes é ligeiramente maior no grupo feminino.

# 3. Probabilidade condicional de ser fumante dado sexo masculino:
# P(fumante = 1 | sexo = M) = 0.2031 → Entre os homens, cerca de 20% são fumantes.
# Isso mostra que a proporção de fumantes é um pouco menor no grupo masculino.

# 4. Comparação entre sexos:
# As diferenças entre mulheres (21,8%) e homens (20,3%) são pequenas.
# Isso sugere que, na base simulada, o hábito de fumar é relativamente semelhante
# entre os dois sexos, sem grandes disparidades.

# 5. Interpretação geral:
# A probabilidade marginal (21%) reflete a prevalência global de fumantes na população.
# As probabilidades condicionais mostram que o sexo exerce pouca influência
# sobre o hábito de fumar nesta base sintética.
# Em termos práticos: tanto homens quanto mulheres apresentam taxas de tabagismo
# próximas, indicando quase independência entre as variáveis "sexo" e "fumante".

# 6. Gráfico de barras:
# O gráfico confirma visualmente essa proximidade: as colunas de proporção de fumantes
# para homens e mulheres têm alturas semelhantes, reforçando a interpretação.

# Para políticas públicas, a visualização ajuda gestores a comunicar de forma clara 
# que o tabagismo é um desafio transversal, atingindo homens e mulheres de forma similar, 
# e que as ações devem ser abrangentes e integradas.

# Exercício 4 — Probabilidade conjunta e regra do produto

# (1) Probabilidades marginais e conjunta

# P(hipertenso = 1)
P_hipertenso <- mean(dados_saude$hipertenso == 1)

# P(fumante = 1)
P_fumante <- mean(dados_saude$fumante == 1)

# P(hipertenso = 1 & fumante = 1)
P_hip_e_fum <- mean(dados_saude$hipertenso == 1 & dados_saude$fumante == 1)

# Mostrar resultados
cat("P(hipertenso = 1) =", P_hipertenso, "\n")
cat("P(fumante = 1) =", P_fumante, "\n")
cat("P(hipertenso = 1 & fumante = 1) =", P_hip_e_fum, "\n")


# (2) Probabilidade condicional: P(hipertenso = 1 | fumante = 1)

P_hip_dado_fum <- mean(dados_saude$hipertenso[dados_saude$fumante == 1] == 1)

cat("P(hipertenso = 1 | fumante = 1) =", P_hip_dado_fum, "\n")


# (3) Regra do produto: P(H ∩ F) = P(H | F) * P(F)

P_produto <- P_hip_dado_fum * P_fumante

cat("Produto P(H|F)*P(F) =", P_produto, "\n")


# (4) Comparação entre probabilidade conjunta empírica e produto

cat("\nComparação:\n")
cat("Probabilidade conjunta empírica =", P_hip_e_fum, "\n")
cat("Probabilidade pelo produto      =", P_produto, "\n")


# Interpretação dos resultados observados:

# 1. Probabilidade marginal de hipertensão:
# P(hipertenso = 1) = 0.3014 → Aproximadamente 30% da população simulada apresenta hipertensão.

# 2. Probabilidade marginal de tabagismo:
# P(fumante = 1) = 0.2112 → Cerca de 21% da população simulada é fumante.

# 3. Probabilidade conjunta de hipertensão e tabagismo:
# P(hipertenso = 1 & fumante = 1) = 0.0658 → Aproximadamente 6,6% da população
# apresenta simultaneamente as duas condições (fumante e hipertenso).

# 4. Probabilidade condicional:
# P(hipertenso = 1 | fumante = 1) = 0.3116 → Entre os fumantes, cerca de 31% são hipertensos.
# Isso mostra que a prevalência de hipertensão é um pouco maior dentro do grupo de fumantes
# do que na população geral (30%).

# 5. Regra do produto:
# P(H ∩ F) = P(H | F) * P(F) = 0.0658
# O resultado pelo produto coincide exatamente com a probabilidade conjunta empírica.
# Isso confirma a consistência da regra do produto na base simulada.

# 6. Interpretação geral:
# - Aproximadamente 1 em cada 3 fumantes é hipertenso.
# - No total da população, 6 a cada 100 pessoas apresentam simultaneamente hipertensão e tabagismo.
# - A igualdade entre a probabilidade conjunta empírica e o produto mostra que os cálculos
# estão corretos e que a relação entre as variáveis foi bem representada.

#Do ponto de vista de políticas públicas, isso significa que os dados simulados
#podem ser usados para planejar ações de saúde preventiva, pois refletem de forma
#consistente a interação entre fatores de risco relevantes para a população.


#-------------------------------------------------------

#Exercício 5 — Bayes “de bolso” em triagem de benefícios

set.seed(123)

# Probabilidades do problema
P_F         <- 0.02   # prevalência de fraude
P_T_dado_F  <- 0.9    # sensibilidade: P(Alerta | Fraude)
P_T_dado_Fc <- 0.05   # falso positivo: P(Alerta | Não fraude)
P_Fc        <- 1 - P_F

# ------------------------------------------------------------
# (1) Cálculo analítico usando a fórmula de Bayes
# P(F | Alerta) = [P(Alerta|F)*P(F)] / [P(Alerta|F)*P(F) + P(Alerta|Fc)*P(Fc)]

P_F_dado_T <- (P_T_dado_F * P_F) /
  (P_T_dado_F * P_F + P_T_dado_Fc * P_Fc)

cat("Valor analítico P(Fraude | Alerta) =", P_F_dado_T, "\n")


# ------------------------------------------------------------
# (2) Simulação com N = 100.000 beneficiários

N <- 100000

# Sorteia quem é fraudador (1 = fraude, 0 = não fraude)
fraude <- rbinom(N, 1, P_F)

# Gera alertas conforme sensibilidade e falso positivo
alerta <- ifelse(
  fraude == 1,
  rbinom(N, 1, P_T_dado_F),   # se é fraude
  rbinom(N, 1, P_T_dado_Fc)   # se não é fraude
)

# ------------------------------------------------------------
# (3) Estimativa empírica de P(F | Alerta)

P_empirico <- mean(fraude[alerta == 1] == 1)

cat("Valor empírico P(Fraude | Alerta) =", P_empirico, "\n")


# ------------------------------------------------------------
# Comparação final

cat("\nComparação:\n")
cat("Bayes analítico =", P_F_dado_T, "\n")
cat("Simulação       =", P_empirico, "\n")


# Interpretação dos resultados observados:

# 1. Resultado analítico:
# O cálculo pela fórmula de Bayes mostrou que, quando o sistema gera um alerta,
# a probabilidade de realmente ser fraude é de aproximadamente 26,9%.
# Isso significa que pouco mais de 1 em cada 4 alertas corresponde a um caso verdadeiro.

# 2. Resultado empírico (simulação):
# Na simulação com 100.000 beneficiários, a estimativa foi de cerca de 26,4%.
# Esse valor é muito próximo do cálculo analítico, confirmando a consistência dos resultados.

# 3. Interpretação:
# A maioria dos alertas (cerca de 73%) não corresponde a fraudes reais,
#ou seja, são falsos positivos.
#Isso acontece porque a prevalência de fraude é baixa (apenas 2% da população).
#Mesmo com um algoritmo sensível (90%) e específico (95%), o número de não-fraudadores
#é muito maior, gerando muitos alertas incorretos.

# Para políticas públicas, isso significa que o uso de algoritmos deve ser visto 
# como uma ferramenta de triagem inicial, que ajuda a priorizar casos para análise, 
# mas precisa ser complementada por investigações detalhadas para evitar injustiças 
# e garantir eficiência na gestão dos programas sociais.

#-------------------------------------------------

#Exercício 6 — Teorema Central do Limite com renda

par(mfrow = c(2, 1))
par(mar = c(4, 4, 2, 1))

hist(medias_n30,
     breaks = 40,
     main = "Médias amostrais (n = 30)",
     xlab = "Média da renda")

hist(medias_n200,
     breaks = 40,
     main = "Médias amostrais (n = 200)",
     xlab = "Média da renda")

par(mfrow = c(1, 1))

set.seed(123)

# ------------------------------------------------------------
# (1) Gerar população assimétrica de renda

N <- 100000

# Distribuição Gamma (assimétrica à direita)
renda_pop <- rgamma(N, shape = 2, rate = 1/2500)

# Visualizar a distribuição da população (opcional)
hist(renda_pop,
     main = "Distribuição da renda na população (assimétrica)",
     xlab = "Renda",
     breaks = 50)

# ------------------------------------------------------------
# (2) Função auxiliar para simular médias amostrais

simular_medias <- function(n, n_rep = 5000) {
  
  medias <- numeric(n_rep)
  
  for (i in seq_len(n_rep)) {
    
    # Sorteia uma amostra com reposição
    amostra <- sample(renda_pop, n, replace = TRUE)
    
    # Calcula a média da amostra
    medias[i] <- mean(amostra)
  }
  
  return(medias)
}

# ------------------------------------------------------------
# (3) Simular médias para n = 30 e n = 200

medias_n30  <- simular_medias(30)
medias_n200 <- simular_medias(200)

# ------------------------------------------------------------
# (4) Histogramas das distribuições das médias amostrais

par(mfrow = c(2, 1))

hist(medias_n30,
     breaks = 40,
     main = "Distribuição das médias amostrais (n = 30)",
     xlab = "Média da renda")

hist(medias_n200,
     breaks = 40,
     main = "Distribuição das médias amostrais (n = 200)",
     xlab = "Média da renda")

par(mfrow = c(1, 1))


# Interpretação dos resultados observados:

# 1. População de renda:
# A distribuição da renda simulada segue uma distribuição Gamma,
# que é assimétrica à direita (a maioria das pessoas tem rendas mais baixas,
# mas existem algumas rendas muito altas que puxam a média para cima).
# Isso reflete bem a desigualdade típica em distribuições de renda.

# 2. Médias amostrais com n = 30:
# Quando sorteamos amostras pequenas (30 pessoas), as médias variam bastante.
# O histograma das médias ainda mostra alguma assimetria,
# mas já começa a se aproximar de uma forma mais simétrica.
# Isso ilustra o início da aplicação do Teorema Central do Limite (TCL).

# 3. Médias amostrais com n = 200:
# Com amostras maiores (200 pessoas), a distribuição das médias se torna
# muito mais concentrada e assume uma forma aproximadamente normal (em "sino").
# A variabilidade das médias diminui, e os valores ficam mais próximos da média populacional.
# Esse resultado confirma o TCL: mesmo que a população seja assimétrica,
# a distribuição das médias amostrais tende à normalidade conforme o tamanho da amostra cresce.

# 4. Interpretação:
#A renda individual é bastante desigual e assimétrica.
#Porém, quando analisamos médias de grupos, a distribuição dessas médias
#se torna cada vez mais regular e próxima da normal.
#Isso significa que, para estudos de políticas públicas ou análises econômicas,
#trabalhar com médias de amostras grandes fornece resultados mais estáveis e previsíveis.
#O Teorema Central do Limite garante que, mesmo em populações muito desiguais,
#as médias amostrais podem ser tratadas com ferramentas da estatística normal.
#Esse comportamento estatístico é fundamental para gestores públicos, 
#pois permite usar amostras representativas para planejar políticas sociais e econômicas.



#Exercício 7 — Intervalo de confiança para proporção (hipertensão)


set.seed(123)

# ------------------------------------------------------------
# base dados_saude

N <- 5000

dados_saude <- data.frame(
  sexo       = sample(c("F", "M"), size = N, replace = TRUE, prob = c(0.55, 0.45)),
  fumante    = rbinom(N, 1, 0.22),
  hipertenso = rbinom(N, 1, 0.30)
)

# ------------------------------------------------------------
# (1) Sorteio de uma amostra aleatória simples (n = 400)

n <- 400

amostra_saude <- dados_saude[sample(1:nrow(dados_saude), n), ]

# ------------------------------------------------------------
# (2) Proporção amostral de hipertensos

p_hat <- mean(amostra_saude$hipertenso)

# Erro-padrão aproximado
SE_p <- sqrt(p_hat * (1 - p_hat) / n)

# Intervalo de confiança de 95%
IC_95 <- c(
  inferior = p_hat - 1.96 * SE_p,
  superior = p_hat + 1.96 * SE_p
)

# ------------------------------------------------------------
# (3) Proporção verdadeira na população completa

p_verdadeiro <- mean(dados_saude$hipertenso)

# ------------------------------------------------------------
# (4) Resultados

p_hat
IC_95
p_verdadeiro


#INTERPRETAÇÃO DOS RESULTADOS:

#Na amostra de 400 pessoas, 33% são hipertensos, ou seja, 1 em cada 3 pessoas apresentou hipertensão.
#Intervalo de confiança de 95% = [28,4% ; 37,6%].
#Na base completa de 5.000 pessoas, a proporação de hipertensos está dentro do IC obtido.
#Em termos práticos, podemos afirmar com 95% de confiança que a proporção de hipertensos # na população está entre 28% e 38%.
#Esses resultados evidenciam a elevada carga da hipertensão na população, reforçando a necessidade de investimentos contínuos 
#em ações de prevenção, diagnóstico precoce e acompanhamento na atenção primária à saúde.


#Exercício 8 — Correlação, regressão simples e inferência (educação)


set.seed(123)

# ------------------------------------------------------------
# (1) Simular base de educação com 2000 escolas

N <- 2000

# Gasto anual por aluno (em reais)
gasto_aluno <- rnorm(N, mean = 8000, sd = 1500)

# IDEB com correlação positiva leve com gasto
ideb <- 5 + 0.00015 * gasto_aluno + rnorm(N, mean = 0, sd = 0.6)

dados_educacao <- data.frame(
  ideb = ideb,
  gasto_aluno = gasto_aluno
)

# ------------------------------------------------------------
# (2) Correlação de Pearson

correlacao <- cor(dados_educacao$ideb, dados_educacao$gasto_aluno)

correlacao

# ------------------------------------------------------------
# (3) Ajustar regressão: ideb ~ gasto_aluno

modelo <- lm(ideb ~ gasto_aluno, data = dados_educacao)

summary(modelo)


# ------------------------------------------------------------
#Intervalo de confiança do coeficiente angular

# (4) Intervalo de confiança de 95%

confint(modelo)

#INTERPRETAÇÃO:

# O coeficiente angular da regressão (1,449e-04) é positivo, indicando que
# maiores gastos por aluno estão associados a maiores valores de IDEB.
# Em magnitude, isso significa que um aumento de R$ 1.000 no gasto anual
# está relacionado a um aumento médio de cerca de 0,145 ponto no IDEB.

# O valor-p associado ao coeficiente é menor que 2e-16, mostrando evidência
# estatística muito forte de que o efeito do gasto é diferente de zero.

# O intervalo de confiança de 95% para o coeficiente angular vai de
# 0,000128 até 0,000162, e como não inclui zero, reforça a associação positiva.

# Do ponto de vista inferencial, obter um coeficiente diferente de zero
# significa que é improvável que a relação observada seja apenas resultado
# do acaso amostral: existe evidência de uma associação real entre gasto
# educacional e desempenho médio das escolas na população.

#os resultados sugerem que o aumento do investimento por aluno pode 
#contribuir para melhorias mensuráveis no desempenho educacional, 
#justificando a priorização de recursos na educação básica.

#----------------------------------------------

#Exercício 9 — Margem de erro e tamanho amostral (pesquisa eleitoral)

set.seed(123)

# ------------------------------------------------------------
# (1) Simular população de municípios

N <- 5000

dados_tse <- data.frame(
  id_mun       = 1:N,
  prop_partido = rbeta(N, shape1 = 10, shape2 = 15)
)

# ------------------------------------------------------------
# (2) Parâmetros da pesquisa

n_amostra <- 600
n_rep     <- 1000

# vetor para guardar as proporções amostrais
p_hat_vec <- numeric(n_rep)

# ------------------------------------------------------------
# (3) Simulação de 1000 pesquisas eleitorais

for (r in 1:n_rep) {
  
  # Sortear um município ao acaso
  id_escolhido <- sample(dados_tse$id_mun, 1)
  
  # Proporção verdadeira do município sorteado
  p_mun <- dados_tse$prop_partido[dados_tse$id_mun == id_escolhido]
  
  # Sortear 600 eleitores (Bernoulli)
  votos <- rbinom(n_amostra, size = 1, prob = p_mun)
  
  # Proporção amostral observada
  p_hat_vec[r] <- mean(votos)
}

# ------------------------------------------------------------
# (4) Margem de erro padrão (pior caso)

ME <- 1.96 * sqrt(0.25 / n_amostra)

ME

#-------------------------------------------------------------
#Histograma das proporções simuladas

hist(p_hat_vec,
     breaks = 30,
     main = "Distribuição das proporções amostrais (p_hat)",
     xlab = "Proporção estimada de votos no partido X")

abline(v = mean(p_hat_vec), lty = 2)


#INTERPRETAÇÃO
# O histograma de p_hat_vec mostra que as proporções amostrais variam em torno
# de um valor médio, formando uma distribuição aproximadamente normal.

# A margem de erro (ME ≈ ±4%) representa apenas o erro amostral de entrevistar
# 600 eleitores em vez de toda a população.

# Porém, como os municípios sorteados têm proporções verdadeiras diferentes,
# a variabilidade total observada pode ser maior que a margem de erro.

# Isso implica que a margem divulgada não captura toda a incerteza, e pesquisas
# eleitorais devem ser interpretadas com cautela, especialmente quando diferenças
# entre candidatos são pequenas.


#----------------------------------

#Exercício 10 — Regressão e distribuição amostral do coeficiente

set.seed(123)

# ------------------------------------------------------------
# (1) Criar base de municípios

N <- 5000

dados_tse <- data.frame(
  id_mun      = 1:N,
  renda_media = rnorm(N, mean = 2500, sd = 600)
)

# Proporção verdadeira de votos depende levemente da renda
dados_tse$prop_partido <- plogis(
  -1 + 0.0006 * dados_tse$renda_media + rnorm(N, 0, 0.3)
)

# ------------------------------------------------------------
# (2) Parâmetros da pesquisa

n_mun_amostra <- 300
n_eleitores   <- 400
n_rep         <- 500

coef_angular <- numeric(n_rep)

# ------------------------------------------------------------
# (3) Simulação repetida

for (r in 1:n_rep) {
  
  # Sortear 300 municípios
  mun_sorteados <- sample(dados_tse$id_mun, n_mun_amostra)
  
  base_pesq <- dados_tse[dados_tse$id_mun %in% mun_sorteados, ]
  
  # Simular votos e calcular p_hat em cada município
  p_hat <- numeric(n_mun_amostra)
  
  for (i in seq_len(n_mun_amostra)) {
    
    p_true <- base_pesq$prop_partido[i]
    
    votos <- rbinom(n_eleitores, size = 1, prob = p_true)
    
    p_hat[i] <- mean(votos)
  }
  
  base_pesq$p_hat <- p_hat
  
  # Ajustar regressão simples
  modelo <- lm(p_hat ~ renda_media, data = base_pesq)
  
  # Guardar coeficiente angular
  coef_angular[r] <- coef(modelo)[2]
}

# ------------------------------------------------------------
# (4) Histograma da distribuição dos coeficientes

hist(coef_angular,
     breaks = 30,
     main = "Distribuição amostral do coeficiente angular",
     xlab = "Coeficiente estimado (renda_media → p_hat)")


#-------------------------------------------------------------

#INTERPRETAÇÃO:

# O histograma dos coeficientes mostra como o efeito da renda média
# sobre os votos no partido X varia de amostra para amostra. 
# Essa variação é esperada porque cada simulação sorteia municípios e eleitores diferentes,
# e por isso o coeficiente não é fixo, mas sim uma distribuição que reflete a incerteza.
#
# O fato de os valores se concentrarem em torno de um número positivo indica que,
# em média, municípios com maior renda tendem a apoiar mais o partido X.
# Já a largura do histograma mostra o grau de incerteza: quanto mais disperso,
# maior o erro-padrão e mais amplo o intervalo de confiança.
#
# Do ponto de vista de políticas públicas, isso reforça que análises estatísticas
# não dão respostas absolutas, mas sim estimativas com margem de erro.
# Assim, decisões baseadas em dados — como direcionar políticas sociais ou avaliar
# o impacto econômico em diferentes regiões — precisam considerar essa variabilidade
# e trabalhar com intervalos de confiança, em vez de assumir que um único número
# representa a realidade de forma definitiva.


sessionInfo()