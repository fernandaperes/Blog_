# ---- Newsletter: baixar inscritos (Netlify Forms) e enviar com blastula ----
# Rode a partir da RAIZ do Blog_ (a pasta envio-newsletter/ fica ao lado de content/ e static/).
# Antes (uma vez): no ~/.Renviron (usethis::edit_r_environ()):
#   NETLIFY_TOKEN=...   NETLIFY_SITE_ID=...

library(httr2); library(dplyr); library(readr); library(blastula); library(purrr)
library(lubridate); library(stringr)

SITE   <- "https://fernandafperes.com.br"
REMET  <- c("Fernanda Peres" = "contato@fernandafperes.com.br")
CREDS  <- "/Users/fernandafperes/Documents/Curso ADP/E-mails para alunos e interessados/gmail_creds"  # ajuste se quiser outro
PASTA  <- "envio-newsletter"
f_insc <- file.path(PASTA, "inscritos.csv")   # email, nome, data, origem, boas_vindas_em
f_canc <- file.path(PASTA, "cancelados.csv")  # email, data, motivo, comentario
f_log  <- file.path(PASTA, "envios.csv")      # email, edicao, enviado_em

# ---- Netlify ---------------------------------------------------------------
netlify <- function(caminho, ...) {
  request(paste0("https://api.netlify.com/api/v1", caminho)) |>
    req_auth_bearer_token(Sys.getenv("NETLIFY_TOKEN")) |>
    req_url_query(...) |> req_perform() |> resp_body_json()
}

campo <- function(d, nome) { x <- d[[nome]]; if (is.null(x) || !nzchar(x)) NA_character_ else as.character(x) }

baixar_form <- function(nome_form) {
  forms <- netlify(paste0("/sites/", Sys.getenv("NETLIFY_SITE_ID"), "/forms"))
  achado <- keep(forms, ~ .x$name == nome_form)
  if (length(achado) == 0) return(tibble(email = character()))
  id <- achado[[1]]$id
  pg <- 1; saida <- list()
  repeat {
    r <- netlify(paste0("/forms/", id, "/submissions"), per_page = 100, page = pg)
    if (length(r) == 0) break
    saida <- c(saida, map(r, function(s) tibble(
      email      = tolower(trimws(campo(s$data, "email"))),
      nome       = campo(s$data, "nome"),
      data       = s$created_at,
      origem     = campo(s$data, "origem"),
      motivo     = campo(s$data, "motivo"),
      comentario = campo(s$data, "comentario"))))
    pg <- pg + 1
  }
  bind_rows(saida) |> filter(!is.na(email))
}

# ---- Listas ----------------------------------------------------------------
# Regra: vale a ação mais recente. Cancelou e se inscreveu de novo depois = ativo.
# Datas são texto ISO em UTC (ex.: 2026-12-23T21:15:31Z), então comparar com > funciona.
agora_iso <- function() format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")

ler <- function(arquivo, colunas) {
  if (file.exists(arquivo)) read_csv(arquivo, show_col_types = FALSE, col_types = cols(.default = "c"))
  else as_tibble(setNames(rep(list(character()), length(colunas)), colunas))
}

atualizar_listas <- function() {
  novos   <- baixar_form("newsletter") |> select(email, nome, data, origem)
  antigos <- ler(f_insc, c("email", "nome", "data", "origem", "boas_vindas_em"))

  # cancelamentos: um por e-mail (o mais recente)
  canc <- baixar_form("cancelar") |> select(email, data, motivo, comentario) |>
    arrange(desc(data)) |> distinct(email, .keep_all = TRUE)
  write_csv(canc, f_canc)

  # inscrições: uma por e-mail (a mais recente); mantém o histórico das boas-vindas
  insc <- bind_rows(select(antigos, email, nome, data, origem), novos) |>
    arrange(desc(data)) |> group_by(email) |>
    summarise(nome = first(nome[!is.na(nome)], default = NA_character_),
              data = first(data), origem = first(origem), .groups = "drop") |>
    left_join(select(antigos, email, boas_vindas_em), by = "email") |>
    left_join(select(canc, email, data_canc = data), by = "email") |>
    # quem cancelou e voltou depois recebe as boas-vindas de novo
    mutate(boas_vindas_em = if_else(!is.na(data_canc) & data > data_canc &
                                      !is.na(boas_vindas_em) & boas_vindas_em < data_canc,
                                    NA_character_, boas_vindas_em)) |>
    select(-data_canc)
  write_csv(insc, f_insc)
  invisible(list(inscritos = nrow(insc), cancelados = nrow(canc)))
}

ativos <- function() {
  insc <- ler(f_insc, c("email", "nome", "data", "origem", "boas_vindas_em"))
  canc <- ler(f_canc, c("email", "data", "motivo", "comentario")) |> select(email, data_canc = data)
  insc |> left_join(canc, by = "email") |>
    filter(is.na(data_canc) | data > data_canc) |> select(-data_canc) |>
    mutate(nome = if_else(is.na(nome), NA_character_, str_to_sentence(sub(" .*$", "", trimws(nome)))))
}

# ---- Envio -----------------------------------------------------------------
# Mesma função que você já usa nos e-mails dos alunos.
estreitar <- function(email, fora = 8, dentro = 4) {
  css <- paste0("<style>@media only screen and (max-width: 600px) {",
                ".borda-fora { padding: 24px ", fora, "px !important; } ",
                ".borda-dentro { padding: 12px ", dentro, "px !important; } }</style></head>")
  for (campo in c("html_str", "html_html")) {
    x <- as.character(email[[campo]])
    x <- sub('style="padding:24px;"', 'class="borda-fora" style="padding:24px;"', x, fixed = TRUE)
    x <- sub('style="padding:12px;"', 'class="borda-dentro" style="padding:12px;"', x, fixed = TRUE)
    x <- sub("</head>", css, x, fixed = TRUE)
    email[[campo]] <- if (campo == "html_html") htmltools::HTML(x) else x
  }
  email
}

link_cancelar <- function(email) paste0(SITE, "/newsletter/cancelar/?e=", URLencode(email, reserved = TRUE))

enviar_um <- function(rmd, assunto, para, nome, edicao) {
  render_email(rmd, render_options = list(params = list(nome = nome, link_cancelar = link_cancelar(para)))) |>
    estreitar() |>
    smtp_send(to = para, from = REMET, subject = assunto, credentials = CREDS)
  write_csv(tibble(email = para, edicao = edicao, enviado_em = format(now(tzone = "America/Sao_Paulo"))),
            f_log, append = file.exists(f_log))
}

# 1) Sempre teste antes: manda só para você.
testar <- function(rmd, assunto, nome = "Fernanda")
  enviar_um(rmd, paste("[TESTE]", assunto), "fperes.fernanda@gmail.com", nome, "teste")

# 2) Envio real: atualiza as listas, pula cancelados e quem já recebeu esta edição.
enviar_edicao <- function(rmd, assunto, edicao = tools::file_path_sans_ext(basename(rmd)), pausa = 1) {
  atualizar_listas()
  ja <- if (file.exists(f_log)) read_csv(f_log, show_col_types = FALSE) |> filter(edicao == !!edicao) |> pull(email) else character()
  alvo <- ativos() |> filter(!email %in% ja)
  message(nrow(alvo), " destinatários.")
  pwalk(alvo[, c("email", "nome")], function(email, nome) {
    tryCatch({ enviar_um(rmd, assunto, email, nome, edicao); Sys.sleep(pausa) },
             error = function(err) message("Falhou: ", email, " — ", conditionMessage(err)))
  })
}

# 3) Boas-vindas: só para quem ainda não recebeu (marca em inscritos.csv).
enviar_boas_vindas <- function(rmd = file.path(PASTA, "boas-vindas.Rmd"), assunto) {
  atualizar_listas()
  alvo <- ativos() |> filter(is.na(boas_vindas_em))
  message(nrow(alvo), " novos inscritos.")
  pwalk(alvo[, c("email", "nome")], function(email, nome) {
    tryCatch({
      enviar_um(rmd, assunto, email, nome, "boas-vindas"); Sys.sleep(1)
      insc <- read_csv(f_insc, show_col_types = FALSE, col_types = cols(.default = "c"))
      insc$boas_vindas_em[insc$email == email] <- agora_iso()
      write_csv(insc, f_insc)
    }, error = function(err) message("Falhou: ", email, " — ", conditionMessage(err)))
  })
}
