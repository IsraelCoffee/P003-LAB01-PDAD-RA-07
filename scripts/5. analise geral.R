## FUNÇÕES AUXILIADORAS --------------------------------------------------------

# Resumo dos dados ----

resumir <- function(dados, ...) {
  
  library(dplyr)
  library(srvyr)
  
  dados |>
    group_by(...) |>
    summarise(
      n     = unweighted(n()),
      total = survey_total(vartype = "cv"),
      prop  = survey_prop(vartype = c("cv", "ci"))
    )
}

# formatar ----

formatar <- function(tab, cv_limite){
  
  library(dplyr)
  library(srvyr)
  
  tab |>
    mutate(
      # O sinal é calculado antes do arredondamento; CV ausente também sinaliza
      cv_alto = is.na(total_cv) | is.na(prop_cv) |
        total_cv > cv_limite | prop_cv > cv_limite,
      total    = round(total),
      total_cv = round(total_cv * 100, digits = 2),
      prop     = round(prop * 100, digits = 2),
      prop_cv  = round(prop_cv * 100, digits = 2),
      prop_low = round(prop_low * 100, digits = 1),
      prop_upp = round(prop_upp * 100, digits = 1)
    )
}


## PARAMETRO -------------------------------------------------------------------

limite <- 0.25

## PERFIL DEMOGRÁFICO ----------------------------------------------------------
# sexo ----
amostra_paranoa_mor |> 
  resumir(localidade, sexo) |> 
  formatar(cv_limite = limite)

# idade ----
amostra_paranoa_mor |> 
  resumir(localidade, faixa_etaria) |> 
  formatar(cv_limite = limite)

# Cor / raça ----
amostra_paranoa_mor |> 
  resumir(localidade, cor.raca)

## COMPOSIÇÃO DOMICILIAR -------------------------------------------------------

# Quantidade de pessoas no domicílio ----
amostra_paranoa_dom |> 
  resumir(localidade, A01npessoas) |> 
  formatar(cv_limite = limite)

# Composição domiciliar ----
amostra_paranoa_dom |> 
  resumir(localidade, arranjos) |> 
  formatar(cv_limite = limite)

# Moradores de 0 a 12 anos ----
amostra_paranoa_dom |> 
  resumir(localidade, A01ncriancas) |> 
  formatar(cv_limite = limite)

## ESCOLARIDADE ----------------------------------------------------------------

# Nível de instrução ----
amostra_paranoa_mor |> 
  resumir(localidade, nivel_instrucao) |> 
  formatar(cv_limite = limite)

# Frequenta instituição de ensino ----
amostra_paranoa_mor |> 
  resumir(localidade, freq_ensino) |> 
  formatar(cv_limite = limite)

# Tipo de escola que frequenta ----
amostra_paranoa_mor |> 
  filter(H02 == 1) |> 
  resumir(localidade, tipo_escola) |> 
  formatar(cv_limite = limite)

## MERCADO DE TRABALHO ---------------------------------------------------------

# Trabalhou nos últimos 30 dias? ----
amostra_paranoa_mor |> 
  resumir(localidade, trabalhou_30d) |> 
  formatar(cv_limite = limite)

# Regime de trabalho ----
amostra_paranoa_mor |> 
  filter(I04 == 1) |> # Filtra os que trabalham
  resumir(localidade, regime_trabalho) |> 
  formatar(cv_limite = limite)

# Posição na ocupação ----
amostra_paranoa_mor |> 
  filter(I04 == 1) |> 
  resumir(localidade, posicao_ocupacao) |> 
  formatar(cv_limite = limite)

# Possui CTPS assinada ----
amostra_paranoa_mor |> 
  filter(I04 == 1) |> 
  resumir(localidade, ctps)

## RENDIMENTO ------------------------------------------------------------------


## CONDIÇÕES HABITACIONAIS -----------------------------------------------------













