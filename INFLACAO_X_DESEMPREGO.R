
# Pacotes -----------------------------------------------------------------

#CRIAR SEÇÃO > CTRL SHIF R





library(sidrar)
library(dplyr)
library(lubridate)
library(ggplot2)


# Coleta de dados ---------------------------------------------------------

#IPCA ATÉ DEZEMBRO DE 2025
dados_brutos <- sidrar::get_sidra(api = "/t/1737/n1/all/v/2265/p/all/d/v2265%202")


dados_brutos_desemprego <- sidrar::get_sidra(api = "/t/6381/n1/all/v/4099/p/all/d/v4099%201")


# Tratamento de dados -----------------------------------------------------

#dplyr::glimpse(dados_brutos) verifica as classes dos dados

dados_tratados <- dados_brutos |> 
  dplyr::mutate(  
    data = lubridate::ym(`Mês (Código)`),
    ipca = Valor,
    .keep = "none"
  ) |> 
  dplyr::filter(data >= "2004-01-01") |> 
  dplyr::as_tibble()

#dplyr::mutate > mudar dados da tabela
#data é a coluna que recebe a transformação dos dados / lubridate converte para o formato YYYMMDD
#.keep = "none" mantem so as duas
# dplyr::filter(data >= "2004-01-01") > filtra
# melhora a visualização da tabela


dados_tratados_desemprego <- dados_brutos_desemprego |> 
  dplyr::mutate(
    data = lubridate::ym(`Trimestre Móvel (Código)`),
    desemprego = Valor,
    .keep = "none"
  ) |> 
  dplyr::as_tibble()

dados_cruzados <- dplyr::inner_join(
  x = dados_tratados,
  y = dados_tratados_desemprego,
  by = "data"
)

  


# Análise de dados --------------------------------------------------------


# Como a inflação se comportou no Brasil?
ggplot2::ggplot(dados_tratados) +
  ggplot2::aes(x = data, y = ipca) +
  ggplot2::geom_line()


# Qual o período com menores e maiores taxas de inflação?
dados_tratados |> 
  dplyr::arrange(ipca) |> 
  dplyr::slice(c(1, nrow(dados_tratados)))

# Qual o valor médio da inflação do Brasil e como é a distribuição de seus valores?
summary(dados_tratados$ipca)

ggplot2::ggplot(dados_tratados) +
  ggplot2::aes(x = ipca) +
  ggplot2::geom_histogram()

# O que afeta a inflação? Com qual variável ela se relaciona?
ggplot2::ggplot(dados_cruzados) +
  ggplot2::aes(x = desemprego, y = ipca) +
  ggplot2::geom_point()

modelo <- lm(ipca ~ desemprego, data = dados_cruzados)
summary(modelo)


ggplot2::ggplot(dados_cruzados) +
  ggplot2::aes(x = desemprego, y = ipca) +
  ggplot2::geom_point() +
  ggplot2::geom_smooth(method = "lm")



