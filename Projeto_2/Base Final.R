library(dplyr)
library(tidyr)
library(stringr)

install.packages("microdatasus")

library(microdatasus)

dados_brutos <- fetch_datasus(
  year_start = 2000,
  year_end = 2024,
  uf = "all",
  vars = c(
    "DTOBITO",
    "IDADE",
    "SEXO",
    "CODMUNRES",
    "CAUSABAS"
  ),
  information_system = "SIM-DO",
  stop_on_error = TRUE
)

sim <- process_sim(dados_brutos)

sufocacoes <- sim %>%
  filter(
    str_sub(CAUSABAS, 1, 3) %in%
      c(
        "W75", "W76", "W77", "W78", "W79",
        "W80", "W81", "W83", "W84"
      )
  )


#Criar as faixas etárias
sufocacoes <- sufocacoes %>%
  mutate(
    IDADEanos_num = as.numeric(IDADEanos),
    
    Faixa_etaria = case_when(
      
      # Menores de 1 ano
      !is.na(IDADEminutos) |
        !is.na(IDADEhoras) |
        !is.na(IDADEdias) |
        !is.na(IDADEmeses) ~ "<5 anos",
      
      # De 1 a 4 anos
      !is.na(IDADEanos_num) & IDADEanos_num < 5 ~ "<5 anos",
      
      # Faixas quinquenais
      IDADEanos_num >= 5  & IDADEanos_num <= 9  ~ "5 a 9 anos",
      IDADEanos_num >= 10 & IDADEanos_num <= 14 ~ "10 a 14 anos",
      IDADEanos_num >= 15 & IDADEanos_num <= 19 ~ "15 a 19 anos",
      IDADEanos_num >= 20 & IDADEanos_num <= 24 ~ "20 a 24 anos",
      IDADEanos_num >= 25 & IDADEanos_num <= 29 ~ "25 a 29 anos",
      IDADEanos_num >= 30 & IDADEanos_num <= 34 ~ "30 a 34 anos",
      IDADEanos_num >= 35 & IDADEanos_num <= 39 ~ "35 a 39 anos",
      IDADEanos_num >= 40 & IDADEanos_num <= 44 ~ "40 a 44 anos",
      IDADEanos_num >= 45 & IDADEanos_num <= 49 ~ "45 a 49 anos",
      IDADEanos_num >= 50 & IDADEanos_num <= 54 ~ "50 a 54 anos",
      IDADEanos_num >= 55 & IDADEanos_num <= 59 ~ "55 a 59 anos",
      IDADEanos_num >= 60 & IDADEanos_num <= 64 ~ "60 a 64 anos",
      IDADEanos_num >= 65 & IDADEanos_num <= 69 ~ "65 a 69 anos",
      IDADEanos_num >= 70 & IDADEanos_num <= 74 ~ "70 a 74 anos",
      IDADEanos_num >= 75 & IDADEanos_num <= 79 ~ "75 a 79 anos",
      IDADEanos_num >= 80 ~ "80 anos ou mais",
      
      TRUE ~ NA_character_
    )
  )

table(sufocacoes$Faixa_etaria, useNA = "ifany")

#Criar a variável Ano
sufocacoes <- sufocacoes %>%
  mutate(
    Ano = as.integer(format(as.Date(DTOBITO), "%Y"))
  )

table(sufocacoes$Ano, useNA = "ifany")


#Criar versões organizadas das variáveis de sexo e faixa etária
sufocacoes <- sufocacoes %>%
  mutate(
    Sexo_agg = if_else(
      is.na(SEXO),
      "Não informado",
      as.character(SEXO)
    ),
    Faixa_etaria_agg = if_else(
      is.na(Faixa_etaria),
      "Não informado",
      as.character(Faixa_etaria)
    )
  )


table(sufocacoes$Sexo_agg, useNA = "ifany")

table(sufocacoes$Faixa_etaria_agg, useNA = "ifany")


#Criar a região
sufocacoes <- sufocacoes %>%
  mutate(
    Regiao = case_when(
      munResUf %in% c("Rondônia", "Acre", "Amazonas",
                      "Roraima", "Pará", "Amapá", "Tocantins") ~ "Norte",
      
      munResUf %in% c("Maranhão", "Piauí", "Ceará",
                      "Rio Grande do Norte", "Paraíba",
                      "Pernambuco", "Alagoas", "Sergipe",
                      "Bahia") ~ "Nordeste",
      
      munResUf %in% c("Minas Gerais", "Espírito Santo",
                      "Rio de Janeiro", "São Paulo") ~ "Sudeste",
      
      munResUf %in% c("Paraná", "Santa Catarina",
                      "Rio Grande do Sul") ~ "Sul",
      
      munResUf %in% c("Mato Grosso", "Mato Grosso do Sul",
                      "Goiás", "Distrito Federal") ~ "Centro-Oeste"
    )
  )


table(sufocacoes$munResUf, useNA = "ifany")

table(is.na(sufocacoes$munResNome))

table(sufocacoes$Regiao, useNA = "ifany")

sufocacoes %>%
  distinct(Regiao, munResUf) %>%
  arrange(Regiao, munResUf)




sufocacoes %>%
  filter(munResUf == "Rio de Janeiro") %>%
  summarise(
    total_municipios = n_distinct(munResNome)
  )

sufocacoes %>%
  filter(munResUf == "Rio de Janeiro") %>%
  distinct(munResNome) %>%
  arrange(munResNome)

sufocacoes %>%
  filter(munResUf == "Rio de Janeiro") %>%
  distinct(munResNome, munResTipo, munResStatus) %>%
  arrange(munResNome) %>%
  print(n = 100)

sufocacoes %>%
  filter(
    munResUf == "Rio de Janeiro",
    munResTipo == "IGNOR"
  ) %>%
  count(munResNome)

municipios_rj <- sufocacoes %>%
  filter(
    munResUf == "Rio de Janeiro",
    munResTipo == "MUNIC",
    munResStatus == "ATIVO"
  )

n_distinct(municipios_rj$munResNome)
nrow(municipios_rj)

dados_geo <- bind_rows(
  
 # Brasil
  sufocacoes %>%
    mutate(
      Nivel = "Brasil",
      Localidade = "Brasil"
    ),
  
 # Regiões
  sufocacoes %>%
    mutate(
      Nivel = "Região",
      Localidade = Regiao
    ),
  
  # Unidades da Federação
  sufocacoes %>%
    mutate(
      Nivel = "UF",
      Localidade = munResUf
    ),
  
  # Municípios do RJ
  municipios_rj %>%
    mutate(
      Nivel = "Município",
      Localidade = munResNome
    )
)

dados_geo %>%
  count(Nivel)

dados_geo %>%
  distinct(Nivel, Localidade) %>%
  count(Nivel)

#Tratar aquele único registro sem data de óbito (Ano = NA).
dados_geo %>%
  filter(Nivel == "Brasil") %>%
  group_by(Ano) %>%
  summarise(
    Total_obitos = n(),
    .groups = "drop"
  ) %>%
  arrange(Ano)

sum(is.na(sufocacoes$Ano))

#Conferir os totais anuais sem o registro desconhecido
dados_geo %>%
  filter(Nivel == "Brasil", !is.na(Ano)) %>%
  group_by(Ano) %>%
  summarise(
    Total_obitos = n(),
    .groups = "drop"
  ) %>%
  arrange(Ano)

dados_geo %>%
  filter(Nivel == "Brasil", !is.na(Ano)) %>%
  nrow()


###Criar as contagens por sexo e faixa etária
#Feminino e Masculino: contam somente os registros com sexo identificado.
#Total de sexo: inclui também os 12 registros com sexo não informado.
#Faixas etárias: contam somente as idades identificadas.
#Total de idade: inclui também os 231 registros com idade não informada.
#Total geral: inclui todos os registros.

# Base com os registros que possuem ano identificado
base_anual <- dados_geo %>%
  filter(!is.na(Ano))
names(base_anual)
# 1. Contagens por sexo e faixa etária identificados (Sexo + faixa etária)
tab1 <- base_anual %>%
  filter(
    Nivel != "Município",
    Sexo_agg %in% c("Feminino", "Masculino"),
    Faixa_etaria_agg != "Não informado"
  ) %>%
  count(
    Nivel, Localidade, Ano,
    Sexo = Sexo_agg,
    Faixa_etaria = Faixa_etaria_agg,
    name = "Obitos"
  )

# 2. Total de sexo por faixa etária (Total de sexos + faixa etária)
tab2 <- base_anual %>%
  filter(
    Nivel != "Município",
    Faixa_etaria_agg != "Não informado"
  ) %>%
  count(
    Nivel, Localidade, Ano,
    Faixa_etaria = Faixa_etaria_agg,
    name = "Obitos"
  ) %>%
  mutate(Sexo = "Total")

# 3. Total de faixas etárias por sexo (Sexo + total de faixas etárias)
tab3 <- base_anual %>%
  filter(
    Sexo_agg %in% c("Feminino", "Masculino")
  ) %>%
  count(
    Nivel, Localidade, Ano,
    Sexo = Sexo_agg,
    name = "Obitos"
  ) %>%
  mutate(Faixa_etaria = "Total")

# 4. Total geral por localidade e ano (Total geral)
tab4 <- base_anual %>%
  count(
    Nivel, Localidade, Ano,
    name = "Obitos"
  ) %>%
  mutate(
    Sexo = "Total",
    Faixa_etaria = "Total"
  )

# Juntar todas as contagens 
tabela_obitos <- bind_rows(tab1, tab2, tab3, tab4)

tabela_obitos %>%
  filter(
    Nivel == "Brasil",
    Sexo == "Total",
    Faixa_etaria == "Total"
  ) %>%
  arrange(Ano)

nrow(tabela_obitos)


tabela_obitos %>%
  count(Nivel)

tabela_obitos %>%
  filter(Nivel == "Município") %>%
  count(Sexo, Faixa_etaria)



#Preencher os municípios sem óbitos
municipios_completos <- tabela_obitos %>%
  filter(Nivel == "Município") %>%
  complete(
    Localidade,
    Ano = 2000:2024,
    Sexo = c("Feminino", "Masculino", "Total"),
    fill = list(Obitos = 0)
  ) %>%
  mutate(
    Nivel = "Município",
    Faixa_etaria = "Total"
  )

nrow(municipios_completos)

municipios_completos %>%
  summarise(
    Total_obitos = sum(Obitos),
    Com_zero = sum(Obitos == 0),
    Com_obitos = sum(Obitos > 0)
  )


##completar Brasil, regiões e UFs
# Separar os demais níveis
# Atualizar os demais níveis
demais_completos <- tabela_obitos %>%
  filter(Nivel != "Município") %>%
  complete(
    nesting(Nivel, Localidade),
    Ano = 2000:2024,
    Sexo,
    Faixa_etaria,
    fill = list(Obitos = 0)
  )

# Reconstruir a tabela final
obitos_completos <- bind_rows(
  municipios_completos,
  demais_completos
) %>%
  arrange(Nivel, Localidade, Ano, Sexo, Faixa_etaria)

obitos_completos %>%
  count(Nivel)

obitos_completos %>%
  count(Nivel, Localidade, Ano, Sexo, Faixa_etaria) %>%
  filter(n > 1)


demais_completos %>%
  count(Nivel)

demais_completos %>%
  summarise(
    Total_obitos = sum(Obitos),
    Com_zero = sum(Obitos == 0),
    Com_obitos = sum(Obitos > 0)
  )

demais_completos %>%
  filter(
    Sexo == "Total",
    Faixa_etaria == "Total"
  ) %>%
  group_by(Nivel) %>%
  summarise(
    Total_obitos = sum(Obitos),
    .groups = "drop"
  )

tabela_final <- bind_rows(
  demais_completos,
  municipios_completos
) %>%
  arrange(Nivel, Localidade, Ano, Sexo, Faixa_etaria)

tabela_final %>%
  count(Nivel)

tabela_final %>%
  filter(
    Sexo == "Total",
    Faixa_etaria == "Total"
  ) %>%
  group_by(Nivel) %>%
  summarise(
    Total_obitos = sum(Obitos),
    .groups = "drop"
  )



tabela_final %>%
  count(Nivel)

tabela_final %>%
  filter(
    Sexo == "Total",
    Faixa_etaria == "Total"
  ) %>%
  group_by(Nivel) %>%
  summarise(
    Total_obitos = sum(Obitos),
    .groups = "drop"
  )

tabela_final %>%
  group_by(Nivel) %>%
  summarise(
    Total_linhas = n(),
    Com_zero = sum(Obitos == 0),
    Com_obitos = sum(Obitos > 0),
    .groups = "drop"
  )


#####ETAPA 2 — OBTENÇÃO DA POPULAÇÃO COM O PACOTE
install.packages("brpop")

library(brpop)

pop <- mun_sex_pop(
  source = "datasus2024"
)

# Ver as primeiras linhas
head(pop)

# Ver os nomes das colunas
names(pop)

# Ver a estrutura e os tipos das variáveis
glimpse(pop)

# Ver o período disponível
range(pop$year)

# Ver as categorias de sexo e faixa etária
unique(pop$sex)
unique(pop$age_group)

# Verificar as variáveis da base
names(pop)

# Verificar as faixas etárias
unique(pop$age_group)

# Verificar os sexos
unique(pop$sex)

# Verificar os anos
sort(unique(pop$year))


pop_faixas <- pop %>%
  filter(age_group != "Total")


# Verificar a estrutura do código municipal
head(pop$code_muni)

pop %>%
  mutate(
    codigo = as.character(code_muni),
    codigo_regiao = substr(codigo, 1, 1),
    codigo_uf = substr(codigo, 1, 2)
  ) %>%
  distinct(codigo_regiao, codigo_uf) %>%
  arrange(codigo_uf)

#Padronizar as categorias
# Padronizar as categorias e criar a variável Ano
pop <- pop %>%
  mutate(
    Ano = as.integer(year),
    
    Faixa_etaria = recode(
      age_group,
      "From 0 to 4 years" = "<5 anos",
      "From 5 to 9 years" = "5 a 9 anos",
      "From 10 to 14 years" = "10 a 14 anos",
      "From 15 to 19 years" = "15 a 19 anos",
      "From 20 to 24 years" = "20 a 24 anos",
      "From 25 to 29 years" = "25 a 29 anos",
      "From 30 to 34 years" = "30 a 34 anos",
      "From 35 to 39 years" = "35 a 39 anos",
      "From 40 to 44 years" = "40 a 44 anos",
      "From 45 to 49 years" = "45 a 49 anos",
      "From 50 to 54 years" = "50 a 54 anos",
      "From 55 to 59 years" = "55 a 59 anos",
      "From 60 to 64 years" = "60 a 64 anos",
      "From 65 to 69 years" = "65 a 69 anos",
      "From 70 to 74 years" = "70 a 74 anos",
      "From 75 to 79 years" = "75 a 79 anos",
      "From 80 years or more" = "80 anos ou mais",
      "Total" = "Total"
    ),
    
    Sexo = recode(
      sex,
      "Male" = "Masculino",
      "Female" = "Feminino"
    )
  )

unique(pop$Faixa_etaria)
unique(pop$Sexo)

#Retirar o último dígito para permitir o cruzamento entre as bases:
pop <- pop %>%
  mutate(
    CODMUNRES = substr(as.character(code_muni), 1, 6)
  )

pop %>%
  select(code_muni, CODMUNRES) %>%
  distinct() %>%
  head(10)


pop_faixas <- pop %>%
  filter(age_group != "Total")


pop_faixas %>%
  count(CODMUNRES, Ano, Sexo, Faixa_etaria) %>%
  filter(n > 1)


pop_faixas <- pop %>%
  filter(age_group != "Total") %>%
  mutate(
    Ano = as.integer(year),
    Populacao = as.numeric(pop)
  ) %>%
  select(
    CODMUNRES,
    Ano,
    Sexo,
    Faixa_etaria,
    Populacao
  )

names(pop_faixas)
head(pop_faixas %>%
       select(CODMUNRES, Ano, Sexo, Faixa_etaria, Populacao))


#Criar a população com o Sexo Total
##Vamos somar a população masculina e feminina de cada faixa etária, mantendo o município e o ano.
pop_sexo_total <- pop_faixas %>%
  group_by(CODMUNRES, Ano, Faixa_etaria) %>%
  summarise(
    Populacao = sum(Populacao),
    .groups = "drop"
  ) %>%
  mutate(Sexo = "Total") %>%
  select(CODMUNRES, Ano, Sexo, Faixa_etaria, Populacao)


pop_sexo_total %>%
  filter(CODMUNRES == "110001", Ano == 2000)


#Criar a população com a faixa etária Total
pop_faixa_total <- pop_faixas %>%
  group_by(CODMUNRES, Ano, Sexo) %>%
  summarise(
    Populacao = sum(Populacao),
    .groups = "drop"
  ) %>%
  mutate(Faixa_etaria = "Total") %>%
  select(CODMUNRES, Ano, Sexo, Faixa_etaria, Populacao)


pop_faixa_total %>%
  filter(CODMUNRES == "110001", Ano == 2000)


#Criar a população com o Sexo Total e a faixa etária Total
pop_total_geral <- pop_sexo_total %>%
  group_by(CODMUNRES, Ano) %>%
  summarise(
    Populacao = sum(Populacao),
    .groups = "drop"
  ) %>%
  mutate(
    Sexo = "Total",
    Faixa_etaria = "Total"
  ) %>%
  select(CODMUNRES, Ano, Sexo, Faixa_etaria, Populacao)


pop_total_geral %>%
  filter(CODMUNRES == "110001", Ano == 2000)


#Juntar as quatro tabelas
populacao_completa <- bind_rows(
  pop_faixas,
  pop_sexo_total,
  pop_faixa_total,
  pop_total_geral
)

populacao_completa %>%
  count(CODMUNRES, Ano, Sexo, Faixa_etaria) %>%
  filter(n > 1)

populacao_completa %>%
  count(Sexo)

populacao_completa %>%
  distinct(Sexo, Faixa_etaria) %>%
  arrange(Sexo, Faixa_etaria)


#Agregar a população por nível geográfico
obitos_completos %>%
  filter(Nivel %in% c("Brasil", "Região", "UF")) %>%
  distinct(Nivel, Localidade) %>%
  arrange(Nivel, Localidade)


#cria uma tabela de correspondência entre os códigos das UFs e suas regiões
mapa_uf <- tibble::tribble(
  ~Codigo_UF, ~Localidade,       ~Regiao,
  "11",       "Rondônia",        "Norte",
  "12",       "Acre",            "Norte",
  "13",       "Amazonas",        "Norte",
  "14",       "Roraima",         "Norte",
  "15",       "Pará",            "Norte",
  "16",       "Amapá",           "Norte",
  "17",       "Tocantins",       "Norte",
  "21",       "Maranhão",        "Nordeste",
  "22",       "Piauí",           "Nordeste",
  "23",       "Ceará",           "Nordeste",
  "24",       "Rio Grande do Norte", "Nordeste",
  "25",       "Paraíba",         "Nordeste",
  "26",       "Pernambuco",      "Nordeste",
  "27",       "Alagoas",         "Nordeste",
  "28",       "Sergipe",         "Nordeste",
  "29",       "Bahia",           "Nordeste",
  "31",       "Minas Gerais",    "Sudeste",
  "32",       "Espírito Santo",  "Sudeste",
  "33",       "Rio de Janeiro",  "Sudeste",
  "35",       "São Paulo",       "Sudeste",
  "41",       "Paraná",          "Sul",
  "42",       "Santa Catarina",  "Sul",
  "43",       "Rio Grande do Sul", "Sul",
  "50",       "Mato Grosso do Sul", "Centro-Oeste",
  "51",       "Mato Grosso",     "Centro-Oeste",
  "52",       "Goiás",           "Centro-Oeste",
  "53",       "Distrito Federal", "Centro-Oeste"
)

mapa_uf %>%
  count(Regiao)

nrow(mapa_uf)


#Construir a população por UF
pop_uf <- populacao_completa %>%
  mutate(
    Codigo_UF = substr(CODMUNRES, 1, 2)
  ) %>%
  group_by(Codigo_UF, Ano, Sexo, Faixa_etaria) %>%
  summarise(
    Populacao = sum(Populacao),
    .groups = "drop"
  ) %>%
  left_join(mapa_uf, by = "Codigo_UF") %>%
  mutate(Nivel = "UF") %>%
  select(
    Nivel, Localidade, Ano, Sexo, Faixa_etaria, Populacao
  )


pop_uf %>%
  summarise(
    Total_UFs = n_distinct(Localidade),
    Localidades_sem_nome = sum(is.na(Localidade)),
    Total_linhas = n()
  )

pop_uf %>%
  filter(Localidade == "Rio de Janeiro", Ano == 2000)


#População por região
pop_regiao <- pop_uf %>%
  left_join(
    mapa_uf %>% select(Localidade, Regiao),
    by = "Localidade"
  ) %>%
  group_by(Regiao, Ano, Sexo, Faixa_etaria) %>%
  summarise(
    Populacao = sum(Populacao),
    .groups = "drop"
  ) %>%
  mutate(
    Nivel = "Região",
    Localidade = Regiao
  ) %>%
  select(
    Nivel, Localidade, Ano, Sexo, Faixa_etaria, Populacao
  )

pop_regiao %>%
  count(Nivel, Localidade)


#População do Brasil
pop_brasil <- pop_uf %>%
  group_by(Ano, Sexo, Faixa_etaria) %>%
  summarise(
    Populacao = sum(Populacao),
    .groups = "drop"
  ) %>%
  mutate(
    Nivel = "Brasil",
    Localidade = "Brasil"
  ) %>%
  select(
    Nivel, Localidade, Ano, Sexo, Faixa_etaria, Populacao
  )

pop_brasil %>%
  summarise(Total_linhas = n())


#Separar os municípios do RJ
codigos_rj <- municipios_rj %>%
  distinct(CODMUNRES)


#Criar a população dos municípios
pop_municipios_rj <- populacao_completa %>%
  semi_join(codigos_rj, by = "CODMUNRES") %>%
  filter(Faixa_etaria == "Total") %>%
  left_join(
    municipios_rj %>%
      distinct(CODMUNRES, munResNome) %>%
      rename(Localidade = munResNome),
    by = "CODMUNRES"
  ) %>%
  mutate(Nivel = "Município") %>%
  select(
    Nivel, Localidade, Ano, Sexo, Faixa_etaria, Populacao
  )

pop_municipios_rj %>%
  summarise(
    Total_municipios = n_distinct(Localidade),
    Localidades_sem_nome = sum(is.na(Localidade)),
    Total_linhas = n()
  )


#Juntar as quatro tabelas
populacao_geo <- bind_rows(
  pop_brasil,
  pop_regiao,
  pop_uf,
  pop_municipios_rj
)


populacao_geo %>%
  count(Nivel)



#Verificar combinações existentes nos óbitos e ausentes na população
anti_join(
  obitos_completos,
  populacao_geo,
  by = c("Nivel", "Localidade", "Ano", "Sexo", "Faixa_etaria")
)

anti_join(
  populacao_geo,
  obitos_completos,
  by = c("Nivel", "Localidade", "Ano", "Sexo", "Faixa_etaria")
)


#Juntar óbitos e população
dados_completos <- obitos_completos %>%
  left_join(
    populacao_geo,
    by = c("Nivel", "Localidade", "Ano", "Sexo", "Faixa_etaria")
  )

dados_completos %>%
  summarise(
    Total_linhas = n(),
    Populacao_ausente = sum(is.na(Populacao)),
    Obitos_ausentes = sum(is.na(Obitos))
  )


#Calcular a taxa de mortalidade
dados_completos <- dados_completos %>%
  mutate(
    Taxa_mortalidade = (Obitos / Populacao) * 100000
  )



#Criar a tabela de códigos geográficos
codigos_geograficos <- bind_rows(
  
  # Brasil
  tibble(
    Nivel = "Brasil",
    Localidade = "Brasil",
    Codigo_local = "0"
  ),
  
  # Regiões
  tibble(
    Nivel = "Região",
    Localidade = c(
      "Norte", "Nordeste", "Sudeste",
      "Sul", "Centro-Oeste"
    ),
    Codigo_local = as.character(1:5)
  ),
  
  # Unidades da Federação
  mapa_uf %>%
    transmute(
      Nivel = "UF",
      Localidade = Localidade,
      Codigo_local = Codigo_UF
    ),
  
  # Municípios do RJ
  municipios_rj %>%
    distinct(CODMUNRES, munResNome) %>%
    transmute(
      Nivel = "Município",
      Localidade = munResNome,
      Codigo_local = CODMUNRES
    )
)

codigos_geograficos %>%
  count(Nivel)

codigos_geograficos %>%
  count(Nivel, Localidade) %>%
  filter(n > 1)


#Inserir os códigos na base de óbitos e população
obitos_codificados <- obitos_completos %>%
  left_join(
    codigos_geograficos,
    by = c("Nivel", "Localidade")
  )

obitos_codificados %>%
  summarise(
    Total_linhas = n(),
    Codigos_ausentes = sum(is.na(Codigo_local))
  )


#Inserir os códigos na população
populacao_codificada <- populacao_geo %>%
  left_join(
    codigos_geograficos,
    by = c("Nivel", "Localidade")
  )

populacao_codificada %>%
  summarise(
    Total_linhas = n(),
    Codigos_ausentes = sum(is.na(Codigo_local))
  )


#Juntar óbitos e população
base_consolidada <- obitos_codificados %>%
  left_join(
    populacao_codificada %>%
      select(
        Nivel, Localidade, Codigo_local,
        Ano, Sexo, Faixa_etaria, Populacao
      ),
    by = c(
      "Nivel",
      "Localidade",
      "Codigo_local",
      "Ano",
      "Sexo",
      "Faixa_etaria"
    )
  )

base_consolidada %>%
  summarise(
    Total_linhas = n(),
    Obitos_ausentes = sum(is.na(Obitos)),
    Populacao_ausente = sum(is.na(Populacao))
  )


#Calcular a taxa de mortalidade
base_consolidada <- base_consolidada %>%
  mutate(
    Taxa_mortalidade = (Obitos / Populacao) * 100000
  )

#Organizar as oito colunas
base_final <- base_consolidada %>%
transmute(
  Ano = Ano,
  Codigo_local = Codigo_local,
  Nome_local = Localidade,
  Sexo = Sexo,
  Faixa_etaria = Faixa_etaria,
  Obitos = Obitos,
  Populacao = Populacao,
  Taxa = Taxa_mortalidade
)

names(base_final)
dim(base_final)


#Verificar se os anos e os níveis geográficos
base_consolidada %>%
  group_by(Nivel) %>%
  summarise(
    Ano_inicial = min(Ano),
    Ano_final = max(Ano),
    Quantidade_anos = n_distinct(Ano),
    .groups = "drop"
  )


#Verificar se existem combinações duplicadas 
base_consolidada %>%
  count(Nivel, Localidade, Ano, Sexo, Faixa_etaria) %>%
  filter(n > 1)


#Verificar se existem combinações com zero óbitos
base_consolidada %>%
  summarise(
    Total_combinacoes = n(),
    Com_zero_obitos = sum(Obitos == 0, na.rm = TRUE),
    Com_obitos = sum(Obitos > 0, na.rm = TRUE),
    Obitos_ausentes = sum(is.na(Obitos))
  )


#Verificar se não existem populações ausentes ou iguais a zero
#(pois elas são os denominadores das taxas)
base_consolidada %>%
  summarise(
    Populacao_ausente = sum(is.na(Populacao)),
    Populacao_zero = sum(Populacao == 0, na.rm = TRUE),
    Populacao_negativa = sum(Populacao < 0, na.rm = TRUE)
  )


#Verificar se as taxas foram calculadas corretamente
base_consolidada %>%
  summarise(
    Taxas_ausentes = sum(is.na(Taxa_mortalidade)),
    Taxas_infinitas = sum(is.infinite(Taxa_mortalidade)),
    Taxas_negativas = sum(Taxa_mortalidade < 0, na.rm = TRUE)
  )


#Verificar se se os valores apresentados correspondem à fórmula de mortalidade 
#por 100 mil habitantes
base_consolidada %>%
  select(Nivel, Localidade, Ano, Sexo, Faixa_etaria,
         Obitos, Populacao, Taxa_mortalidade) %>%
  slice_head(n = 10)


#Verificar a consistência dos totais geográficos
#para verificar se os totais estaduais estão consistentes com o total nacional
base_consolidada %>%
  filter(Nivel %in% c("Brasil", "UF")) %>%
  group_by(Ano, Sexo, Faixa_etaria) %>%
  summarise(
    Total_UFs = sum(Obitos[Nivel == "UF"]),
    Total_Brasil = sum(Obitos[Nivel == "Brasil"]),
    Diferenca = Total_UFs - Total_Brasil,
    .groups = "drop"
  ) %>%
  filter(Diferenca != 0)


#Verificar as regiões
base_consolidada %>%
  filter(Nivel %in% c("Brasil", "Região")) %>%
  group_by(Ano, Sexo, Faixa_etaria) %>%
  summarise(
    Total_Regioes = sum(Obitos[Nivel == "Região"]),
    Total_Brasil = sum(Obitos[Nivel == "Brasil"]),
    Diferenca = Total_Regioes - Total_Brasil,
    .groups = "drop"
  ) %>%
  filter(Diferenca != 0)


#Verificar a população
base_consolidada %>%
  filter(Nivel %in% c("Brasil", "UF")) %>%
  group_by(Ano, Sexo, Faixa_etaria) %>%
  summarise(
    Total_UFs = sum(Populacao[Nivel == "UF"]),
    Total_Brasil = sum(Populacao[Nivel == "Brasil"]),
    Diferenca = Total_UFs - Total_Brasil,
    .groups = "drop"
  ) %>%
  filter(abs(Diferenca) > 0.01)


#Verificar a população das cinco regiões em relação ao Brasil.
base_consolidada %>%
  filter(Nivel %in% c("Brasil", "Região")) %>%
  group_by(Ano, Sexo, Faixa_etaria) %>%
  summarise(
    Total_Regioes = sum(Populacao[Nivel == "Região"]),
    Total_Brasil = sum(Populacao[Nivel == "Brasil"]),
    Diferenca = Total_Regioes - Total_Brasil,
    .groups = "drop"
  ) %>%
  filter(abs(Diferenca) > 0.01)



base_consolidada %>%
  filter(
    (Nivel == "Município") |
      (Nivel == "UF" & Localidade == "Rio de Janeiro")
  ) %>%
  group_by(Ano, Sexo) %>%
  summarise(
    Total_Municipios = sum(Obitos[Nivel == "Município"]),
    Total_RJ = sum(Obitos[Nivel == "UF"]),
    Diferenca = Total_Municipios - Total_RJ,
    .groups = "drop"
  ) %>%
  filter(Diferenca != 0)


base_consolidada %>%
  filter(
    Faixa_etaria == "Total",
    (Nivel == "Município") |
      (Nivel == "UF" & Localidade == "Rio de Janeiro")
  ) %>%
  group_by(Ano, Sexo) %>%
  summarise(
    Total_Municipios = sum(Obitos[Nivel == "Município"]),
    Total_RJ = sum(Obitos[Nivel == "UF"]),
    Diferenca = Total_Municipios - Total_RJ,
    .groups = "drop"
  ) %>%
  filter(Diferenca != 0)

sufocacoes %>%
  filter(munResNome == "Município ignorado - RJ") %>%
  count(Ano, munResNome)

sufocacoes %>%
  filter(munResNome == "Município ignorado - RJ") %>%
  group_by(Ano) %>%
  summarise(
    Feminino = sum(Sexo_agg == "Feminino"),
    Masculino = sum(Sexo_agg == "Masculino"),
    Total = n(),
    .groups = "drop"
  )

sufocacoes %>%
  filter(munResNome == "Município ignorado - RJ") %>%
  group_by(Ano) %>%
  summarise(
    Feminino = sum(Sexo_agg == "Feminino"),
    Masculino = sum(Sexo_agg == "Masculino"),
    Nao_informado = sum(Sexo_agg == "Não informado"),
    Total = n(),
    Conferencia = Feminino + Masculino + Nao_informado,
    .groups = "drop"
  )

##
base_consolidada %>%
  filter(
    Faixa_etaria == "Total",
    (Nivel == "Município") |
      (Nivel == "UF" & Localidade == "Rio de Janeiro")
  ) %>%
  group_by(Ano, Sexo) %>%
  summarise(
    Total_Municipios = sum(Populacao[Nivel == "Município"]),
    Total_RJ = sum(Populacao[Nivel == "UF"]),
    Diferenca = Total_Municipios - Total_RJ,
    .groups = "drop"
  ) %>%
  filter(abs(Diferenca) > 0.01)


#Verificar os códigos geográficos
base_final %>%
  summarise(
    Codigos_ausentes = sum(is.na(Codigo_local)),
    Nomes_ausentes = sum(is.na(Nome_local))
  )


#verificar se a base_final continua com exatamente as oito colunas exigidas
base_final %>%
  summarise(
    Total_linhas = n(),
    Total_colunas = ncol(base_final),
    Anos = n_distinct(Ano),
    Localidades = n_distinct(Codigo_local),
    Niveis = n_distinct(base_consolidada$Nivel)
  )

names(base_final)

#Verificar a quantidade de localidades em cada níve
base_consolidada %>%
  distinct(Nivel, Localidade) %>%
  count(Nivel, name = "Quantidade_localidades")


#Salvar
install.packages("arrow")
library(arrow)

write_parquet(
  base_final,
  "projeto_II.parquet"
)


write.csv2(
  base_final,
  "base_final.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)
df |>
  filter(
    local == "Brasil",
    ano %in% c(2000, 2024),
    faixa == "todas as idades",
    sexo == "Ambos"
  ) |>
  count(ano)
install.packages("writexl")
writexl::write_xlsx(
  base_final,
  "base_final.xlsx"
)
getwd()

unique(pop$sex)

unique(pop$age_group)

range(pop$year)




ggplot(base_final) +
  scale_fill_brewer(name = "Óbitos por 100\nmil habitantes",
                    palette = "Reds",
                    na.value = "gray") +
  theme_bw() +
  theme(
    axis.text = element_blank(),
    axis.ticks = element_blank(),
    axis.title = element_blank()
  )



#Calculo da populacao total do RJ no ano de 2024
unique(pop_municipios_rj$Sexo)

unique(pop_municipios_rj$Faixa_etaria)

populacao_2024 <- pop_municipios_rj %>%
  filter(
    Ano == 2024,
    Sexo == "Total",
    Faixa_etaria == "Total"
  ) %>%
  summarise(
    Populacao_Total = sum(Populacao, na.rm = TRUE)
  )

print(populacao_2024)

