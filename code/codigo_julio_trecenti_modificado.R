tibble::tibble()
tribunais <- forosCNJ::da_tribunal |>
  dplyr::filter(id_justica == 8) |>
  dplyr::pull(sigla) |>
  tolower()

tribunais

endpoints <- glue::glue(
  "https://api-publica.datajud.cnj.jus.br/api_publica_{tribunais}/_search"
)

codigos_assuntos_inadimplentes <- c(
  "6226"
)

codigos_retificacao_de_nome = "7835"
codigos_retificacao_de_sexo = "7925"

Dano ao Erário = '10012'
Enriquecimento ilícito = '10013'
Improbidade Administrativa = '10011'

codigo_eleicao = '4909'
codigo_eleicao2 = '4902'
propaganda_partidaria  = '11536'

codigo_mp = '10194'

header <- c(
  "Authorization" = "ApiKey cDZHYzlZa0JadVREZDJCendQbXY6SkJlTzNjLV9TRENyQk1RdnFKZGRQdw==",
  "Content-Type" = "application/json"
)

# base64enc::base64decode("cDZHYzlZa0JadVREZDJCendQbXY6SkJlTzNjLV9TRENyQk1RdnFKZGRQdw==") |>
#   rawToChar()

body <- list(
  query = list(
    bool = list(
      must = list(
        match = list(
          "assuntos.codigo" = propaganda_partidaria
        )
      )
    )
  ),
  size = 10000,
  sort = list(
    list(
      "@timestamp" = list(
        order = "asc"
      )
    )
  )
)

pesquisar_tribunal <- function(tribunal, body, max_pag = 10) {
  
  usethis::ui_info("Pesquisando tribunal {tribunal}...")
  
  endpoint <- glue::glue(
    "https://api-publica.datajud.cnj.jus.br/api_publica_{tribunal}/_search"
  )
  
  pag <- 1
  usethis::ui_info("Pesquisando página {pag}...")
  
  r <- httr::POST(
    endpoint,
    body = body,
    encode = "json",
    httr::add_headers(header)
  )
  r_list <- httr::content(r)$hits$hits
  
  len_list <- length(r_list)
  usethis::ui_info("Foram encontrados {len_list} registros.")
  
  while (len_list == 10000 && pag < max_pag) {
    pag <- pag + 1
    usethis::ui_info("Pesquisando página {pag}...")
    last_sort <- r_list |>
      dplyr::last() |>
      purrr::pluck("sort") |>
      unlist()
    body$search_after <- list(last_sort)
    r <- httr::POST(
      endpoint,
      body = body,
      encode = "json",
      httr::add_headers(header)
    )
    r_pag <- httr::content(r)$hits$hits
    r_list <- c(r_list, r_pag)
    
    len_list <- length(r_pag)
    usethis::ui_info("Foram encontrados {len_list} registros.")
  }
  
  r_list
}

res <- pesquisar_tribunal("tjrj", body, 100)


readr::write_rds(res, "tjrj/data-raw/rds/eleicoes2.rds")



