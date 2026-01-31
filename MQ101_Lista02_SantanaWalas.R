
# MQ101 - Lista 02
# Nome : Walas Wendel Martins de Santana
# Data :01/10/2025
# Exercícios sobre Tipos de Variáveis e Estatísticas Descritivas


# Carregar pacote:

install.packages(c("tidyverse", "readr"))
library(tidyverse) 
options(scipen = 999)

set.seed(101)
#--------------------------------

#Tarefa 1 - Importação e Inspeção:

# A planilha contém 10.000 linhas e 13 colunas, com variáveis qualitativas
# (nominais e ordinais) e variáveis quantitativas.

# -------------------------------
# Variáveis Qualitativas (Categóricas)
# -------------------------------

# Nominais (sem ordem natural):
# sexo: gênero ("M", "F")
# rede_escolar: tipo de escola ("pública", "privada")
# municipio: cidade de residência
# UF: unidade federativa (estado)
# diagnostico: condição clínica ("sem", "HAS", "outros")
# plano_saude: tipo de cobertura de saúde ("SUS", "privado", "nenhum")

# Ordinais (com ordem implícita):
# escolaridade: nível de ensino ("Fundamental", "Médio", "Superior")

# -------------------------------
# Variáveis Quantitativas (Numéricas)
# -------------------------------

# Discretas (valores inteiros):
# anos_estudo: número de anos de estudo
# idade: idade em anos
# faltas_esc: número de faltas escolares

# Contínuas (valores com decimais):
# tempo_estudo_h: tempo de estudo em horas por semana
# pressao_sistolica: pressão arterial sistólica (mmHg)


#---------------------------------

#Tarefa 2 - Classifique e ajuste tipos:


# 1. Tabela conceitual (tipo teórico das variáveis):


# Variável            | Tipo teórico
# --------------------|----------------------------
# id                  | Qualitativa nominal
# sexo                | Qualitativa nominal
# escolaridade        | Qualitativa ordinal
# rede_escolar        | Qualitativa nominal
# municipio           | Qualitativa nominal
# UF                  | Qualitativa nominal
# idade               | Quantitativa contínua
# anos_estudo         | Quantitativa discreta
# faltas_esc          | Quantitativa discreta
# tempo_estudo_h      | Quantitativa contínua
# pressao_sistolica   | Quantitativa contínua
# diagnostico         | Qualitativa nominal
# plano_saude         | Qualitativa nominal


#------------------------------


#2 - Coerência entre tipo teórico e classe:


educ_saude <- educ_saude |>
  mutate(
    # Variáveis nominais (sem ordem natural)
    sexo = factor(sexo),                 # gênero: M/F
    rede_escolar = factor(rede_escolar), # tipo de escola: pública/privada
    plano_saude = factor(plano_saude),   # cobertura: SUS, privado, nenhum
    diagnostico = factor(diagnostico),   # condição clínica: sem, HAS, outros
    
    # Variável ordinal (tem ordem implícita)
    escolaridade = factor(
      escolaridade,
      levels = c("Fundamental", "Mdio", "Superior"), # ordem: Fundamental < Médio < Superior
      ordered = TRUE
    )
  )

# Verificar se as classes foram ajustadas corretamente
str(educ_saude)


# Variáveis qualitativas (categóricas)

# Nominais (sem ordem natural)
# sexo: gênero da pessoa ("F", "M") — sem hierarquia, apenas categorias.
# rede_escolar: tipo de escola ("pública", "privada") — categorias distintas, sem ordem.
# plano_saude: tipo de cobertura ("SUS", "privado", "nenhum", "ambos") — categorias sem hierarquia.
# diagnostico: condição clínica ("sem", "HAS", "DM", "outros") — categorias distintas, sem ordem.
# municipio: cidade de residência — categorias sem ordem.
# UF: estado de residência — categorias sem ordem.

# Ordinais (tem ordem implícita)
# escolaridade: nível de ensino ("Fundamental" < "Médio" < "Superior") — existe hierarquia natural entre os níveis.

# Variáveis quantitativas (numéricas)

# Discretas (valores inteiros)
# anos_estudo: número de anos de estudo — contável, não contínuo.
# idade: idade em anos — contável, geralmente considerada discreta.
# faltas_esc: número de faltas escolares — contável, não contínuo.

# Contínuas (valores com decimais)
# tempo_estudo_h: horas de estudo por semana — pode assumir qualquer valor decimal.
# pressao_sistolica: pressão arterial sistólica em mmHg — contínua, medida em escala numérica.


#-------------------------------------------

# 4 - Variáveis qualitativas — frequências e gráficos

# Tarefa 3A – Frequências absolutas e relativas do plano de saúde
# Calcula a frequência absoluta
tab_plano <- table(educ_saude$plano_saude)

# Frequência relativa (proporção)
prop_plano <- prop.table(tab_plano)

# Combina em uma tabela com FA e FR (%)
cbind(FA = tab_plano, FR = round(100 * prop_plano, 1))


#INTERPRETAÇÃO:

# Frequências e proporções do plano de saúde:
# FA = frequência absoluta, FR = frequência relativa (%)

# A categoria com maior frequência absoluta (moda) é "SUS" com 5024 pessoas.
# Em termos de proporção, "SUS" também é dominante, representando 50,2% da amostra.
# Isso indica que mais da metade das pessoas entrevistadas utiliza o SUS como plano de saúde.
# As outras categorias aparecem com menores frequências:
# privado: 2474 pessoas (24,7%)
# nenhum: 1868 pessoas (18,7%)
# ambos: 634 pessoas (6,3%)
# Portanto, o SUS é o plano de saúde mais utilizado nesta amostra.


# Tarefa 3B – Gráfico de barras para variável nominal (plano de saúde)
educ_saude |>
  count(plano_saude) |>                    # conta ocorrências de cada categoria
  ggplot(aes(x = plano_saude, y = n)) +   # eixo x = categorias, y = frequência
  geom_col(fill = "steelblue") +          # barras preenchidas
  labs(x = "Plano de saúde", 
       y = "Frequência",
       title = "Distribuição do plano de saúde") +
  theme_minimal()



# Tarefa 3C – Gráfico de barras para variável ordinal (escolaridade)
educ_saude |>
  count(escolaridade) |>                    # conta ocorrências de cada nível
  ggplot(aes(x = escolaridade, y = n)) +
  geom_col(fill = "#9467bd") +
  labs(x = "Escolaridade (ordem substantiva)", 
       y = "Frequência",
       title = "Distribuição da escolaridade") +
  theme_minimal()

# Explicação da ordem:
# Como escolaridade é ordinal, a ordem importa para interpretar tendências.
# Ex.: Fundamental < Médio < Superior, podemos ver facilmente se a maioria tem ensino básico, médio ou superior.
# Para variáveis nominais, a ordem das barras não importa (tarefa 3B)

#---------------------------------

# Tarefa 4 - Medidas de tendência central e dispersão

# Resumo estatístico da variável idade
sumario_idade <- educ_saude |>
  summarise(
    n = sum(!is.na(idade)),                 # número de observações válidas
    media = mean(idade, na.rm = TRUE),      # média da idade
    mediana = median(idade, na.rm = TRUE),  # mediana da idade
    min = min(idade, na.rm = TRUE),          # idade mínima
    max = max(idade, na.rm = TRUE),          # idade máxima
    dp = sd(idade, na.rm = TRUE)             # desvio-padrão
  )

sumario_idade


# Resumo estatístico da variável pressão sistólica
sumario_pressao <- educ_saude |>
  summarise(
    n = sum(!is.na(pressao_sistolica)),                  # número de observações válidas
    media = mean(pressao_sistolica, na.rm = TRUE),       # média da pressão
    mediana = median(pressao_sistolica, na.rm = TRUE),   # mediana da pressão
    min = min(pressao_sistolica, na.rm = TRUE),          # valor mínimo
    max = max(pressao_sistolica, na.rm = TRUE),          # valor máximo
    dp = sd(pressao_sistolica, na.rm = TRUE)             # desvio-padrão
  )

sumario_pressao

#--------------------------------

#INTERPRETAÇÃO:

# Idade:
# Média (40,4) e mediana (40) muito próximas indicam distribuição aproximadamente simétrica.
# A maior parte dos valores está concentrada em torno da média, com variação moderada (dp = 12,5).
# Não há indícios fortes de assimetria; possíveis outliers aparecem apenas nas idades mais altas.

# Pressão sistólica:
# Média (122) e mediana (122) praticamente iguais indicam distribuição simétrica.
# A dispersão é moderada (dp = 14,1), com valores concentrados próximos da média.
# Observam-se alguns valores mais altos, sugerindo leve cauda à direita, comum nesse tipo de variável.

#----------------------------------

# 5 - Tabelas cruzadas e resumos por grupo


# 5A - Cruzando duas qualitativas:

# Tabela de contingência entre diagnóstico e plano de saúde
tab_cross <- table(educ_saude$diagnostico, educ_saude$plano_saude)
tab_cross

# Proporções por coluna (percentuais dentro de cada tipo de plano)
round(100 * prop.table(tab_cross, margin = 2), 1)


#INTERPRETAÇÃO:

# Em todos os tipos de plano de saúde, o diagnóstico mais prevalente é "sem",
# representando cerca de 80% dos casos em cada grupo.
# Entre os diagnósticos positivos, a HAS é o mais frequente,
# enquanto DM é o menos comum.


#Tarefa 5B. Resumo de quantitativa por grupo


# Resumo da idade por sexo
educ_saude |>
  group_by(sexo) |>
  summarise(
    n = n(),                                   # número de pessoas em cada sexo
    media_idade = mean(idade, na.rm = TRUE),   # média da idade
    dp_idade = sd(idade, na.rm = TRUE),         # desvio-padrão da idade
    mediana_idade = median(idade, na.rm = TRUE)# mediana da idade
  )


# Comparação da idade por sexo:
# Homens e mulheres apresentam idades muito semelhantes.
# A média é praticamente igual (40,3 para mulheres e 40,5 para homens),
# assim como a mediana (40 em ambos os grupos),
# indicando que não há diferença relevante de idade por sexo na amostra.

# Comparação da idade por escolaridade:
# Em geral, espera-se que indivíduos com maior escolaridade sejam mais velhos,
# pois permanecem mais tempo no sistema educacional.
# Assim, a idade média tende a ser menor entre os com ensino Fundamental
# e maior entre os com ensino Médio e, sobretudo, Superior.
# Isso reflete trajetórias educacionais mais longas associadas a idades mais altas.


#------------------------------------

# EXERCÍCIO 6 - Valores ausentes e outliers

#Tarefa 6A. Ausentes:

colSums(is.na(educ_saude))

#INTERPRETAÇÃO:

# Apenas a variável escolaridade possui valores ausentes (4.056 casos).
# Sem na.rm = TRUE, funções como mean() retornam NA se houver qualquer valor faltante.
# Com na.rm = TRUE, o R ignora os NA e calcula usando apenas os dados válidos.
# Isso permite o cálculo das estatísticas, mas reduz o tamanho efetivo da amostra.


#--------------------------------------

# Tarefa 6B. Outliers (regra do IQR)

Q <- quantile(educ_saude$tempo_estudo_h, probs = c(0.25, 0.75), na.rm = TRUE)
IQRv <- IQR(educ_saude$tempo_estudo_h, na.rm = TRUE)
lim_inf <- Q[1] - 1.5 * IQRv
lim_sup <- Q[2] + 1.5 * IQRv
subset_out <- educ_saude |>
  filter(tempo_estudo_h < lim_inf | tempo_estudo_h > lim_sup)

nrow(subset_out)   
head(subset_out)   


# Discussão dos outliers de tempo_estudo_h

# Foram detectados 348 outliers na variável 'tempo_estudo_h' usando o método do IQR.
# Observando os valores, nenhum parece impossível (negativo ou absurdamente alto).
# Portanto, os outliers não são erros de entrada.

# A maioria representa casos raros, mas possíveis, refletindo a variabilidade natural
# da população em relação ao tempo de estudo. Esses valores são informação válida
# e podem ser mantidos nas análises, tomando cuidado em análises sensíveis a extremos.


#--------------------------------------

#EXERCÍCIO 7 - Aplicados a Educação e Saúde


#Educação
# a) Distribuição de rede_escolar (FA/FR)

library(dplyr)

# Frequências absolutas e relativas:

educ_saude |>
  count(rede_escolar) |>
  mutate(freq_rel = n / sum(n))


# b) Cruzamento diagnostico × plano_saude (% por coluna)

tab <- table(educ_saude$diagnostico, educ_saude$plano_saude)
prop.table(tab, margin = 2) |> round(3) 


# c) Interpretação:

# A maioria dos alunos estuda em escola pública (≈72%), privada corresponde a ≈28%.
# O tempo de estudo aumenta com a escolaridade; há padrão crescente/monotônico.

# A pressão sistólica tem média ≈40? e DP ≈12? (substituir pelos valores reais). 
# Mostra dispersão moderada e possível assimetria leve.

# Cruzamento diagnostico × plano_saude (% por coluna)

# A maioria dos indivíduos não possui diagnóstico (>80%). 
# Entre os diagnósticos, HAS é o mais frequente (~12%), DM e outros são menos comuns.

#-------------------------------------------

#EXERCÍCIO 8 - Desafio


library(dplyr)
library(ggplot2)


# 1) Tabela-síntese por escolaridade


# a) Estatísticas de idade
idade_resumo <- educ_saude |>
  group_by(escolaridade) |>
  summarise(
    n = n(),
    media_idade = mean(idade, na.rm = TRUE),
    mediana_idade = median(idade, na.rm = TRUE),
    dp_idade = sd(idade, na.rm = TRUE),
    min_idade = min(idade, na.rm = TRUE),
    max_idade = max(idade, na.rm = TRUE)
  )

# b) Frequência absoluta e relativa de plano_saude por escolaridade
plano_resumo <- educ_saude |>
  group_by(escolaridade, plano_saude) |>
  summarise(n = n(), .groups = "drop") |>
  group_by(escolaridade) |>
  mutate(fr = n / sum(n))

# c) Juntar as tabelas (opcional para relatório)
# Aqui você pode mostrar separadamente idade e plano ou juntar como lista
tabela_sintese <- list(
  idade = idade_resumo,
  plano = plano_resumo
)


# 2) Gráfico 1: Barras empilhadas de plano_saude por escolaridade


ggplot(plano_resumo, aes(x = escolaridade, y = fr, fill = plano_saude)) +
  geom_col(position = "fill") +  # position = "fill" transforma em proporção
  scale_y_continuous(labels = scales::percent) +
  labs(
    x = "Escolaridade",
    y = "Proporção",
    fill = "Plano de Saúde",
    title = "Distribuição proporcional de plano de saúde por escolaridade"
  ) +
  theme_minimal()


# 3) Gráfico 2: Boxplot de tempo_estudo_h por escolaridade


ggplot(educ_saude, aes(x = escolaridade, y = tempo_estudo_h)) +
  geom_boxplot(fill = "skyblue") +
  labs(
    x = "Escolaridade",
    y = "Tempo de estudo (h)",
    title = "Distribuição do tempo de estudo por escolaridade"
  ) +
  theme_minimal()


# Gráfico – Distribuição proporcional de plano de saúde por escolaridade:

# Indivíduos com ensino superior apresentam maior proporção de planos privados 
# ou combinados (SUS + privado), enquanto os com ensino fundamental dependem 
# majoritariamente do SUS ou não têm plano. Isso sugere que o acesso à saúde 
# privada está fortemente associado ao nível educacional.

# Gráfico – Distribuição do tempo de estudo por escolaridade:

# Pessoas com ensino superior dedicam mais horas ao estudo, com mediana mais alta 
# e maior dispersão, incluindo vários outliers. Já os com ensino fundamental têm 
# menor tempo de estudo, indicando que a escolaridade está relacionada ao 
# investimento em formação contínua.

sessionInfo()