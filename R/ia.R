#' Consulta al model de IA de l'IDISBA
#' @author Unitat de Bioinformàtica IdISBa
#' @description
#' Envia una consulta al model de IA i mostra la resposta per consola.
#' La resposta també es retorna de forma invisible per poder-la capturar.
#'
#' @param prompt Text de la consulta (obligatori)
#' @param model Model a usar: "haiku", "sonnet" (defecte), "opus", o un ID complet
#' @param max_tokens Màxim de tokens de resposta (per defecte 1000)
#' @param system_prompt Context addicional per al model (opcional)
#'
#' @return Text de la resposta (invisible)
#' @export

#' @examples
#' \dontrun{
#' ia("Quina és la funció del gen TP53?")
#' ia("Resumeix aquest abstract", model = "haiku")
#' ia("Analitza aquest codi R en detall", model = "opus", max_tokens = 2000)
#' }
ia <- function(prompt, model = "sonnet", max_tokens = 1000L, system_prompt = NULL,
               data = NULL, fitxers = NULL, carpeta = NULL) {
  prompt_log <- prompt
  if (!is.null(data)) {
    prompt <- paste0(prompt, "\n\nDades:\n```\n", .ia_serialitzar_dades(data), "\n```")
  }

  if (!is.null(carpeta)) {
    fitxers_carpeta <- ia_carpeta(carpeta)
    fitxers <- c(fitxers_carpeta, if (!is.null(fitxers)) fitxers else list())
  }

  sp  <- .ia_resolre_prompt(system_prompt)
  cos <- list(
    max_tokens = as.integer(max_tokens),
    model      = .ia_model(model)
  )
  if (!is.null(sp$text)) cos$system_prompt <- sp$text

  # Amb fitxers: enviar com a messages amb contingut multi-bloc
  if (!is.null(fitxers) && length(fitxers) > 0) {
    if (!is.list(fitxers) || !is.null(names(fitxers))) fitxers <- list(fitxers)
    cos$fitxers <- fitxers
    cos$prompt  <- prompt
  } else {
    cos$prompt <- prompt
  }

  resp <- httr2::request(.ia_url()) |>
    httr2::req_url_path_append("invoke") |>
    httr2::req_headers(`X-API-KEY` = .ia_clau()) |>
    httr2::req_body_json(cos) |>
    httr2::req_error(body = function(r) {
      err <- tryCatch(httr2::resp_body_json(r)$error, error = function(e) NULL)
      if (is.null(err)) return(NULL)
      paste(as.character(err), collapse = " ")
    }) |>
    httr2::req_perform() |>
    httr2::resp_body_json()

  text <- paste(unlist(resp$resposta), collapse = "")
  tok_in  <- as.integer(resp$tokens_input  %||% 0L)
  tok_out <- as.integer(resp$tokens_output %||% 0L)
  .ia_sessio$tokens_input  <- tok_in
  .ia_sessio$tokens_output <- tok_out
  .ia_log_consulta(.ia_model(model), sp$nom, prompt_log, text, tok_in, tok_out)
  cat(text)
  invisible(text)
}

#' Consum de tokens del mes actual
#'
#' Mostra el consum de tokens de sortida de l'usuari autenticat
#' per al mes en curs, el límit assignat i el percentatge usat.
#'
#' @return Llista amb els camps usuari, mes, usat, limit i percentatge (invisible)
#' @export
#'
#' @examples
#' \dontrun{
#' ia_consum()
#' }
ia_consum <- function() {
  r <- httr2::request(.ia_url()) |>
    httr2::req_url_path_append("consum") |>
    httr2::req_headers(`X-API-KEY` = .ia_clau()) |>
    httr2::req_perform() |>
    httr2::resp_body_json()

  cat(sprintf(
    "Usuari : %s\nTokens : %s / %s (%.1f%%)\nMes    : %s\n",
    r$usuari,
    formatC(r$usat,  format = "d", big.mark = "."),
    formatC(r$limit, format = "d", big.mark = "."),
    r$percentatge,
    r$mes
  ))
  invisible(r)
}

#' Configura la clau d'accés a la IA
#'
#' Desa la clau API al fitxer \code{~/.Renviron} de l'usuari.
#' Cal reiniciar R perquè el canvi tingui efecte.
#'
#' @param clau Clau API personal proporcionada per l'administrador
#'
#' @export
#'
#' @examples
#' \dontrun{
#' ia_configurar("sk-idisba-XXXXXXXXXXXX")
#' }
ia_configurar <- function(clau) {
  renviron <- file.path(Sys.getenv("HOME"), ".Renviron")
  lines    <- if (file.exists(renviron)) readLines(renviron, warn = FALSE) else character(0)
  lines    <- lines[!grepl("^IDISBA_IA_KEY=", lines)]
  writeLines(c(lines, paste0("IDISBA_IA_KEY=", clau)), renviron)
  message("Clau desada a ~/.Renviron. Reinicia R perquè tingui efecte.")
}

#' Mostra els models disponibles
#'
#' Llista els models de IA disponibles amb els seus àlies i característiques.
#'
#' @return Data frame amb els models (invisible)
#' @export
#'
#' @examples
#' \dontrun{
#' ia_models()
#' }
ia_models <- function() {
  models <- .ia_models_taula()
  cat("── Models disponibles ──────────────────────────────────────────────────────────\n")
  cat(sprintf(" %-12s  %-7s  %-12s  %s\n", "Àlies", "Família", "Velocitat", "Model ID"))
  cat(sprintf(" %-12s  %-7s  %-12s  %s\n", "-----", "-------", "---------", "--------"))
  for (i in seq_len(nrow(models))) {
    defecte <- if (models$alias[i] == "sonnet") " *" else ""
    cat(sprintf(" %-12s  %-7s  %-12s  %s%s\n",
      models$alias[i], models$familia[i], models$velocitat[i], models$model_id[i], defecte))
  }
  cat("────────────────────────────────────────────────────────────────────────────────\n")
  cat(" * model per defecte\n")
  cat(" Ús: ia(\"prompt\", model = \"haiku\")\n")
  invisible(models)
}

#' Mostra les funcions disponibles del paquet
#'
#' @export
ia_ajuda <- function() {
  cat(
    "── IA IDISBA ─────────────────────────────────────────────────────\n",
    " ia(\"prompt\", model, data, fitxers, carpeta)\n",
    "                                      Consulta puntual\n",
    " ia_stream(\"prompt\", fitxers)        Resposta progressiva (streaming)\n",
    " ia_chat(\"prompt\", data, fitxers, carpeta)\n",
    "                                      Conversa (recorda missatges anteriors)\n",
    " ia_chat_nou()                        Esborra l'historial i comença de nou\n",
    " ia_fitxer(\"path\")                   Prepara imatge/PDF/R/CSV per adjuntar\n",
    " ia_carpeta(\"path\")                  Carrega tots els fitxers d'una carpeta\n",
    " ia_agent(\"tasca\", carpeta, model)   Agent autònom (llegeix/escriu/executa R)\n",
    " ia_models()                          Models locals disponibles\n",
    " ia_models_server()                   Models disponibles al servidor\n",
    " ia_prompts()                         Prompts especialitzats disponibles\n",
    " ia_consum()                          Tokens usats aquest mes\n",
    " ia_admin_consum()                    Consum de tots els usuaris (admin)\n",
    " ia_historial()                       Darreres consultes locals\n",
    " ia_configurar(\"la-teva-clau\")       Desa la clau API (1 cop)\n",
    " recomanar_instancia(\"tasca\")        Recomana instància EC2 per a la tasca\n",
    " ia_ajuda()                           Mostra aquest missatge\n",
    "──────────────────────────────────────────────────────────────────\n",
    " Exemples carpeta:\n",
    "   ia(\"Revisa el meu codi\", carpeta = \".\")\n",
    "   ia(\"Analitza\", fitxers = ia_carpeta(\".\", pattern = \"\\\\.R$\"))\n",
    " Exemple agent:\n",
    "   ia_agent(\"Genera un informe dels fitxers R d'aquest projecte\")\n",
    "──────────────────────────────────────────────────────────────────\n",
    sep = ""
  )
}

#' Mostra l'historial de consultes de l'usuari
#'
#' Llegeix el log local (~/.idisba_ia_log.csv) i mostra les darreres consultes.
#'
#' @param n Nombre de consultes a mostrar (per defecte 20)
#'
#' @return Data frame amb l'historial complet (invisible)
#' @export
ia_historial <- function(n = 20) {
  log_path <- file.path(Sys.getenv("HOME"), ".idisbaIA", "log.csv")
  if (!file.exists(log_path)) {
    message("Encara no hi ha consultes registrades.")
    return(invisible(NULL))
  }
  df <- tryCatch(
    read.csv(log_path, stringsAsFactors = FALSE),
    error = function(e) NULL
  )
  if (is.null(df) || nrow(df) == 0) {
    message("Encara no hi ha consultes registrades.")
    return(invisible(NULL))
  }
  df  <- tail(df, n)
  cat(sprintf("── Darreres %d consultes (%d totals) ──────────────────────────────\n",
              nrow(df), nrow(read.csv(log_path))))
  for (i in seq_len(nrow(df))) {
    sp <- if (!is.na(df$system_prompt[i]) && nchar(df$system_prompt[i]) > 0)
            df$system_prompt[i] else "—"
    cat(sprintf("[%d] %s · %s · %s\n", i, df$timestamp[i], df$model[i], sp))
    cat(sprintf("    Q: %s\n",   substr(df$prompt[i],   1, 120)))
    cat(sprintf("    R: %s\n\n", substr(df$resposta[i], 1, 200)))
  }
  invisible(df)
}

#' Conversa multi-torn amb la IA
#'
#' Manté l'historial de la conversa en memòria i l'envia sencer a cada crida,
#' de manera que el model recorda el context de missatges anteriors.
#' Usa \code{ia_chat_nou()} per començar una conversa nova.
#'
#' @param prompt Text del missatge de l'usuari
#' @param model Model a usar (per defecte "sonnet")
#' @param max_tokens Màxim de tokens de resposta (per defecte 1000)
#' @param system_prompt Context addicional per al model (opcional)
#'
#' @return Text de la resposta (invisible)
#' @export
#'
#' @examples
#' \dontrun{
#' ia_chat("Quina és la funció del gen TP53?")
#' ia_chat("I quines mutacions són les més freqüents?")
#' ia_chat("Resumeix-ho en dues frases")
#' ia_chat_nou()  # nova conversa
#' }
ia_chat <- function(prompt, model = "sonnet", max_tokens = 1000L, system_prompt = NULL,
                    data = NULL, fitxers = NULL, carpeta = NULL) {
  prompt_log <- prompt
  if (!is.null(data)) {
    prompt <- paste0(prompt, "\n\nDades:\n```\n", .ia_serialitzar_dades(data), "\n```")
  }

  if (!is.null(carpeta)) {
    fitxers_carpeta <- ia_carpeta(carpeta)
    fitxers <- c(fitxers_carpeta, if (!is.null(fitxers)) fitxers else list())
  }

  # Contingut del missatge: string simple o array de blocs si hi ha fitxers
  contingut <- if (!is.null(fitxers) && length(fitxers) > 0) {
    if (!is.list(fitxers) || !is.null(names(fitxers))) fitxers <- list(fitxers)
    c(fitxers, list(list(type = "text", text = prompt)))
  } else {
    prompt
  }

  .ia_sessio$missatges <- c(
    .ia_sessio$missatges,
    list(list(role = "user", content = contingut))
  )
  if (length(.ia_sessio$missatges) > 20)
    .ia_sessio$missatges <- tail(.ia_sessio$missatges, 20)

  sp  <- .ia_resolre_prompt(system_prompt)
  cos <- list(
    messages   = .ia_sessio$missatges,
    max_tokens = as.integer(max_tokens),
    model      = .ia_model(model)
  )
  if (!is.null(sp$text)) cos$system_prompt <- sp$text

  resp <- httr2::request(.ia_url()) |>
    httr2::req_url_path_append("invoke") |>
    httr2::req_headers(`X-API-KEY` = .ia_clau()) |>
    httr2::req_body_json(cos) |>
    httr2::req_error(body = function(r) {
      err <- tryCatch(httr2::resp_body_json(r)$error, error = function(e) NULL)
      if (is.null(err)) return(NULL)
      paste(as.character(err), collapse = " ")
    }) |>
    httr2::req_perform() |>
    httr2::resp_body_json()

  text <- paste(unlist(resp$resposta), collapse = "")

  .ia_sessio$missatges <- c(
    .ia_sessio$missatges,
    list(list(role = "assistant", content = text))
  )
  tok_in  <- as.integer(resp$tokens_input  %||% 0L)
  tok_out <- as.integer(resp$tokens_output %||% 0L)
  .ia_sessio$tokens_input  <- .ia_sessio$tokens_input  + tok_in
  .ia_sessio$tokens_output <- .ia_sessio$tokens_output + tok_out

  .ia_log_consulta(.ia_model(model), sp$nom, prompt_log, text, tok_in, tok_out)
  cat(text, "\n")
  invisible(text)
}

#' Consum de tots els usuaris (només administradors)
#'
#' @return Llista amb el consum per usuari (invisible)
#' @export
ia_admin_consum <- function() {
  resp <- httr2::request(.ia_url()) |>
    httr2::req_url_path_append("admin", "consum-global") |>
    httr2::req_headers(`X-API-KEY` = .ia_clau()) |>
    httr2::req_error(body = function(r) {
      err <- tryCatch(httr2::resp_body_json(r)$error, error = function(e) NULL)
      if (is.null(err)) return(NULL)
      paste(as.character(err), collapse = " ")
    }) |>
    httr2::req_perform() |>
    httr2::resp_body_json()

  cat("── Consum global del mes actual ──────────────────────────────────────\n")
  cat(sprintf(" %-20s  %10s / %10s  (%s%%)\n", "Usuari", "Usat", "Límit", "%"))
  cat(sprintf(" %-20s  %10s   %10s\n", "------", "----", "-----"))
  for (u in resp) {
    usat  <- as.integer(u$usat)
    limit <- as.integer(u$limit)
    cat(sprintf(" %-20s  %s / %s (%.1f%%)\n",
      u$usuari,
      format(usat,  big.mark = ","),
      format(limit, big.mark = ","),
      100 * usat / limit
    ))
  }
  cat("─────────────────────────────────────────────────────────────────────\n")
  invisible(resp)
}

#' Codifica un fitxer per enviar-lo a la IA
#'
#' Llegeix una imatge o document i el prepara en format base64 per passar-lo
#' a \code{ia()} o \code{ia_chat()} via el paràmetre \code{fitxers}.
#'
#' @param path Ruta al fitxer (JPEG, PNG, GIF, WebP, PDF, TXT, HTML, MD, CSV)
#'
#' @return Llista amb l'estructura de contingut per a la API
#' @export
#'
#' @examples
#' \dontrun{
#' ia("Descriu aquesta imatge", fitxers = ia_fitxer("figura.png"))
#' ia("Resumeix aquest article", fitxers = ia_fitxer("article.pdf"))
#' ia("Analitza", fitxers = list(ia_fitxer("img.png"), ia_fitxer("dades.pdf")))
#' }
ia_fitxer <- function(path) {
  if (!file.exists(path)) stop("Fitxer no trobat: ", path, call. = FALSE)

  ext <- tolower(tools::file_ext(path))
  media_type <- switch(ext,
    "jpg"  = , "jpeg" = "image/jpeg",
    "png"  = "image/png",
    "gif"  = "image/gif",
    "webp" = "image/webp",
    "pdf"  = "application/pdf",
    "txt"  = "text/plain",
    "csv"  = "text/plain",
    "html" = , "htm" = "text/html",
    "md"   = "text/markdown",
    "r"    = "text/plain",
    "rmd"  = "text/plain",
    "qmd"  = "text/plain",
    "py"   = "text/plain",
    stop("Tipus de fitxer no suportat: .", ext,
         "\nAdmesos: jpg, png, gif, webp, pdf, txt, csv, html, md, R, Rmd, qmd, py", call. = FALSE)
  )

  tipus  <- if (startsWith(media_type, "image/")) "image" else "document"
  dades  <- base64enc::base64encode(path)

  if (tipus == "image") {
    list(type = "image",
         source = list(type = "base64", media_type = media_type, data = dades))
  } else {
    list(type = "document",
         source = list(type = "base64", media_type = media_type, data = dades),
         title  = basename(path))
  }
}

#' Llegeix fitxers d'una carpeta per adjuntar-los a la IA
#'
#' Prepara tots els fitxers compatibles d'un directori per passar-los
#' a \code{ia()} o \code{ia_chat()} via el paràmetre \code{fitxers}.
#'
#' @param path Ruta a la carpeta (per defecte, directori de treball actual)
#' @param pattern Expressió regular per filtrar fitxers (per defecte, tots els admesos)
#' @param recursive Si TRUE, cerca fitxers en subdirectoris (per defecte FALSE)
#'
#' @return Llista de blocs de contingut llesta per a \code{fitxers}
#' @export
#'
#' @examples
#' \dontrun{
#' ia("Revisa el meu codi", fitxers = ia_carpeta())
#' ia("Analitza", fitxers = ia_carpeta("data/", pattern = "\\.csv$"))
#' ia_chat("Explica", fitxers = ia_carpeta(".", recursive = TRUE))
#' }
ia_carpeta <- function(path = getwd(), pattern = NULL, recursive = FALSE) {
  extensions <- c("jpg", "jpeg", "png", "gif", "webp",
                  "pdf", "txt", "csv", "html", "htm", "md",
                  "R", "Rmd", "qmd", "r", "rmd", "py")

  if (is.null(pattern)) {
    pattern <- paste0("\\.(", paste(extensions, collapse = "|"), ")$")
  }

  fitxers <- list.files(path, pattern = pattern, full.names = TRUE,
                        recursive = recursive, ignore.case = TRUE)
  fitxers <- fitxers[!file.info(fitxers)$isdir]

  if (length(fitxers) == 0) {
    message("ia_carpeta: cap fitxer compatible trobat a '", path, "'")
    return(list())
  }

  mida_total_kb <- sum(file.info(fitxers)$size, na.rm = TRUE) / 1024
  if (mida_total_kb > 100)
    message(sprintf(
      "ia_carpeta: %.0f KB de contingut total (%d fitxers) — pot generar cost elevat. Usa 'pattern' per filtrar.",
      mida_total_kb, length(fitxers)
    ))

  blocs <- lapply(fitxers, function(f) {
    tryCatch(ia_fitxer(f), error = function(e) NULL)
  })
  blocs <- Filter(Negate(is.null), blocs)

  message(sprintf("ia_carpeta: %d fitxer(s) carregats de '%s'", length(blocs), path))
  blocs
}

#' Consulta la IA amb resposta progressiva (streaming)
#'
#' Envia la consulta al model i mostra la resposta token a token a mesura que
#' arriba. Més adequat per a respostes llargues.
#'
#' @param prompt Text de la consulta
#' @param model Model a usar (per defecte "sonnet")
#' @param max_tokens Màxim de tokens (per defecte 1000)
#' @param system_prompt Context addicional (opcional)
#' @param fitxers Llista de fitxers via \code{ia_fitxer()} (opcional)
#'
#' @return Text complet de la resposta (invisible)
#' @export
#'
#' @examples
#' \dontrun{
#' ia_stream("Explica en detall el cicle de Krebs")
#' ia_stream("Descriu", fitxers = ia_fitxer("western_blot.png"))
#' }
ia_stream <- function(prompt, model = "sonnet", max_tokens = 1000L,
                      system_prompt = NULL, fitxers = NULL) {
  sp  <- .ia_resolre_prompt(system_prompt)
  cos <- list(
    prompt     = prompt,
    max_tokens = as.integer(max_tokens),
    model      = .ia_model(model)
  )
  if (!is.null(sp$text)) cos$system_prompt <- sp$text
  if (!is.null(fitxers) && length(fitxers) > 0) {
    if (!is.list(fitxers) || !is.null(names(fitxers))) fitxers <- list(fitxers)
    cos$fitxers <- fitxers
  }

  text_final <- ""

  httr2::request(.ia_url()) |>
    httr2::req_url_path_append("invoke-stream") |>
    httr2::req_headers(`X-API-KEY` = .ia_clau()) |>
    httr2::req_body_json(cos) |>
    httr2::req_error(body = function(r) {
      err <- tryCatch(httr2::resp_body_json(r)$error, error = function(e) NULL)
      if (is.null(err)) return(NULL)
      paste(as.character(err), collapse = " ")
    }) |>
    httr2::req_stream(function(chunk) {
      lines <- strsplit(rawToChar(chunk), "\n")[[1]]
      for (linia in lines) {
        if (!startsWith(linia, "data: ")) next
        event <- tryCatch(
          jsonlite::fromJSON(substr(linia, 7, nchar(linia)), simplifyVector = FALSE),
          error = function(e) NULL
        )
        if (is.null(event)) next
        if (identical(event$tipus, "delta") && !is.null(event$text)) {
          cat(event$text)
          text_final <<- paste0(text_final, event$text)
        } else if (identical(event$tipus, "error")) {
          stop(event$missatge, call. = FALSE)
        }
      }
      TRUE
    })

  cat("\n")
  invisible(text_final)
}

#' Models disponibles al servidor
#'
#' Consulta el servidor per obtenir la llista actualitzada de models.
#'
#' @return Data frame amb els models (invisible)
#' @export
ia_models_server <- function() {
  resp <- httr2::request(.ia_url()) |>
    httr2::req_url_path_append("models") |>
    httr2::req_headers(`X-API-KEY` = .ia_clau()) |>
    httr2::req_perform() |>
    httr2::resp_body_json()

  df <- do.call(rbind, lapply(resp, as.data.frame, stringsAsFactors = FALSE))
  cat("── Models disponibles al servidor ──────────────────────────────────────\n")
  cat(sprintf(" %-12s  %-7s  %-12s  %s\n", "Àlies", "Família", "Velocitat", "Model ID"))
  cat(sprintf(" %-12s  %-7s  %-12s  %s\n", "-----", "-------", "---------", "--------"))
  for (i in seq_len(nrow(df))) {
    cat(sprintf(" %-12s  %-7s  %-12s  %s\n",
                df$alias[i], df$familia[i], df$velocitat[i], df$model_id[i]))
  }
  cat("────────────────────────────────────────────────────────────────────────\n")
  invisible(df)
}

`%||%` <- function(x, y) if (!is.null(x)) x else y

#' Inicia una conversa nova (esborra l'historial en memòria)
#'
#' @export
ia_chat_nou <- function() {
  n <- length(.ia_sessio$missatges) / 2
  .ia_sessio$missatges     <- list()
  .ia_sessio$tokens_input  <- 0L
  .ia_sessio$tokens_output <- 0L
  message(sprintf("Conversa nova. (S'han esborrat %d intercanvis de la sessió anterior.)", n))
  invisible(NULL)
}

# ── Hooks del paquet ─────────────────────────────────────────────────────────

.onAttach <- function(libname, pkgname) {
  clau_ok <- nchar(Sys.getenv("IDISBA_IA_KEY")) > 0
  if (clau_ok) {
    packageStartupMessage(
      "IA IDISBA disponible. Escriu ia_ajuda() per veure les funcions."
    )
  } else {
    packageStartupMessage(
      "IA IDISBA: clau no configurada. Executa ia_configurar(\"la-teva-clau\") i reinicia R."
    )
  }
}

# ── Estat de la sessió de conversa ───────────────────────────────────────────

.ia_sessio <- new.env(parent = emptyenv())
.ia_sessio$missatges     <- list()
.ia_sessio$tokens_input  <- 0L
.ia_sessio$tokens_output <- 0L

# ── Helpers interns ──────────────────────────────────────────────────────────

.ia_models_taula <- function() {
  data.frame(
    alias     = c("haiku",   "sonnet",                              "sonnet-4.6",               "opus",                              "opus-4.5",                          "nova-micro",            "nova-lite",            "nova-pro"),
    familia   = c("Claude",  "Claude",                              "Claude",                   "Claude",                            "Claude",                            "Nova",                  "Nova",                 "Nova"),
    velocitat = c("Ràpid",   "Estàndard",                           "Estàndard",                "Potent",                            "Potent",                            "Molt ràpid",            "Ràpid",                "Estàndard"),
    model_id  = c(
      "eu.anthropic.claude-haiku-4-5-20251001-v1:0",
      "eu.anthropic.claude-sonnet-4-5-20250929-v1:0",
      "eu.anthropic.claude-sonnet-4-6",
      "eu.anthropic.claude-opus-4-5-20251101-v1:0",
      "eu.anthropic.claude-opus-4-5-20251101-v1:0",
      "eu.amazon.nova-micro-v1:0",
      "eu.amazon.nova-lite-v1:0",
      "eu.amazon.nova-pro-v1:0"
    ),
    stringsAsFactors = FALSE
  )
}

# Serialitza objectes R a text per incloure'ls al prompt
.ia_serialitzar_dades <- function(data) {
  if (is.data.frame(data) || is.matrix(data)) {
    paste(capture.output({
      cat(sprintf("Dimensions: %d x %d\n", nrow(data), ncol(data)))
      if (is.data.frame(data)) cat("Columnes:", paste(names(data), collapse = ", "), "\n\n")
      print(head(data, 15))
    }), collapse = "\n")
  } else if (is.function(data)) {
    paste(deparse(data), collapse = "\n")
  } else if (is.character(data) && length(data) == 1) {
    data
  } else {
    paste(capture.output(str(data)), collapse = "\n")
  }
}

# Converteix àlies (haiku/sonnet/opus) a model ID complet; passa strings desconeguts tal qual
.ia_model <- function(model) {
  models <- .ia_models_taula()
  idx <- match(tolower(model), models$alias)
  if (!is.na(idx)) models$model_id[idx] else model
}

.ia_clau <- function() {
  k <- Sys.getenv("IDISBA_IA_KEY")
  if (nchar(k) == 0) stop(
    "Clau no configurada. Executa:\n",
    "  ia_configurar(\"la_teva_clau\")\n",
    "Reinicia R i torna-ho a provar.",
    call. = FALSE
  )
  k
}

.ia_url <- function() {
  Sys.getenv("IDISBA_IA_URL", unset = "http://localhost:8765")
}

.ia_log_consulta <- function(model, system_prompt_nom, prompt, resposta, tokens_input = 0L, tokens_output = 0L) {
  dir_path <- file.path(Sys.getenv("HOME"), ".idisbaIA")
  if (!dir.exists(dir_path)) dir.create(dir_path)
  log_path <- file.path(dir_path, "log.csv")
  entrada  <- data.frame(
    timestamp     = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
    model         = model,
    system_prompt = if (is.na(system_prompt_nom)) "" else system_prompt_nom,
    tokens_input  = as.integer(tokens_input),
    tokens_output = as.integer(tokens_output),
    prompt        = gsub("\n", " ", prompt),
    resposta      = gsub("\n", " ", resposta),
    stringsAsFactors = FALSE
  )
  tryCatch(
    suppressWarnings(write.table(
      entrada, log_path,
      append    = TRUE,
      sep       = ",",
      col.names = !file.exists(log_path),
      row.names = FALSE,
      quote     = TRUE
    )),
    error = function(e) NULL
  )
  .ia_sync_s3(log_path)
}

.ia_sync_s3 <- function(log_path) {
  bucket  <- Sys.getenv("IDISBA_IA_S3_BUCKET", unset = "bucket")
  usuari  <- Sys.info()[["user"]]
  s3_key  <- paste0("logs/idisbaIA/", usuari, "/log.csv")
  tryCatch({
    s3 <- paws.storage::s3(config = list(region = "eu-west-1"))
    s3$put_object(
      Bucket = bucket,
      Key    = s3_key,
      Body   = readBin(log_path, "raw", file.info(log_path)$size)
    )
  }, error = function(e) NULL)
}
