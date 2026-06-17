# Funcions per interactuar amb models locals via Ollama (sense sortida de dades)

#' Consulta a un model local via Ollama
#'
#' Envia una consulta a Ollama (servidor local) i retorna la resposta.
#' Les dades no surten del servidor — adequat per a dades sensibles.
#'
#' @param prompt Text de la consulta (obligatori)
#' @param model Model d'Ollama a usar (per defecte "llama3")
#' @param system_prompt Context addicional per al model (opcional)
#' @param data Data frame o objecte R per incloure al prompt (opcional)
#' @param host URL base d'Ollama (per defecte "http://localhost:11434")
#'
#' @return Text de la resposta (invisible)
#' @export
#'
#' @examples
#' \dontrun{
#' ollama("Quina és la funció del gen TP53?")
#' ollama("Analitza aquest text", model = "mistral")
#' ollama("Hi ha noms de pacients?", data = df_pacients, model = "llama3")
#' }
ollama <- function(prompt, model = "llama3", system_prompt = NULL,
                   data = NULL, host = NULL) {
  if (!is.null(data)) {
    prompt <- paste0(prompt, "\n\nDades:\n```\n", .ia_serialitzar_dades(data), "\n```")
  }

  url  <- .ollama_host(host)
  cos  <- list(model = model, prompt = prompt, stream = FALSE,
               options = list(temperature = 0))
  if (!is.null(system_prompt)) cos$system <- system_prompt

  resp <- httr2::request(url) |>
    httr2::req_url_path_append("api", "generate") |>
    httr2::req_body_json(cos) |>
    httr2::req_error(body = function(r) {
      tryCatch(httr2::resp_body_string(r), error = function(e) NULL)
    }) |>
    httr2::req_perform() |>
    httr2::resp_body_json()

  text <- resp$response %||% ""
  cat(text, "\n")
  invisible(text)
}

#' Conversa multi-torn amb un model local via Ollama
#'
#' Manté l'historial de la conversa en memòria per a context entre torns.
#' Usa \code{ollama_chat_nou()} per començar una conversa nova.
#'
#' @param prompt Text del missatge de l'usuari
#' @param model Model d'Ollama (per defecte "llama3")
#' @param system_prompt Context addicional (opcional)
#' @param host URL base d'Ollama (opcional)
#'
#' @return Text de la resposta (invisible)
#' @export
#'
#' @examples
#' \dontrun{
#' ollama_chat("Tens dades sensibles en aquest fitxer?")
#' ollama_chat("I en la columna 'nom'?")
#' ollama_chat_nou()
#' }
ollama_chat <- function(prompt, model = "llama3", system_prompt = NULL, host = NULL) {
  .ollama_sessio$missatges <- c(
    .ollama_sessio$missatges,
    list(list(role = "user", content = prompt))
  )

  url <- .ollama_host(host)
  cos <- list(model = model, messages = .ollama_sessio$missatges, stream = FALSE,
               options = list(temperature = 0))
  if (!is.null(system_prompt)) cos$system <- system_prompt

  resp <- httr2::request(url) |>
    httr2::req_url_path_append("api", "chat") |>
    httr2::req_body_json(cos) |>
    httr2::req_error(body = function(r) {
      tryCatch(httr2::resp_body_string(r), error = function(e) NULL)
    }) |>
    httr2::req_perform() |>
    httr2::resp_body_json()

  text <- resp$message$content %||% ""

  .ollama_sessio$missatges <- c(
    .ollama_sessio$missatges,
    list(list(role = "assistant", content = text))
  )

  cat(text, "\n")
  invisible(text)
}

#' Inicia una conversa nova amb Ollama (esborra historial)
#'
#' @export
ollama_chat_nou <- function() {
  n <- length(.ollama_sessio$missatges) / 2
  .ollama_sessio$missatges <- list()
  message(sprintf("Conversa Ollama nova. (S'han esborrat %d intercanvis.)", n))
  invisible(NULL)
}

#' Llista els models disponibles a Ollama
#'
#' @param host URL base d'Ollama (opcional)
#'
#' @return Data frame amb els models (invisible)
#' @export
#'
#' @examples
#' \dontrun{
#' ollama_models()
#' }
ollama_models <- function(host = NULL) {
  url  <- .ollama_host(host)
  resp <- httr2::request(url) |>
    httr2::req_url_path_append("api", "tags") |>
    httr2::req_perform() |>
    httr2::resp_body_json()

  models <- resp$models
  if (length(models) == 0) {
    message("Cap model disponible. Instal·la'n un amb: ollama pull llama3")
    return(invisible(data.frame()))
  }

  df <- do.call(rbind, lapply(models, function(m) {
    data.frame(
      nom      = m$name,
      mida_gb  = round(m$size / 1e9, 1),
      familia  = strsplit(m$name, ":")[[1]][1],
      stringsAsFactors = FALSE
    )
  }))

  cat("── Models Ollama disponibles ────────────────────────────────────────────\n")
  cat(sprintf(" %-30s  %8s\n", "Model", "Mida (GB)"))
  cat(sprintf(" %-30s  %8s\n", "-----", "---------"))
  for (i in seq_len(nrow(df))) {
    cat(sprintf(" %-30s  %8.1f\n", df$nom[i], df$mida_gb[i]))
  }
  cat("────────────────────────────────────────────────────────────────────────\n")
  cat(" Ús: ollama(\"prompt\", model = \"llama3\")\n")
  invisible(df)
}

#' Detecta dades sensibles en un data frame (execució local via Ollama)
#'
#' Analitza un data frame i identifica columnes que poden contenir
#' dades personals o sensibles (noms, DNIs, dates de naixement, etc.)
#' sense enviar les dades fora del servidor.
#'
#' @param df Data frame a analitzar
#' @param model Model d'Ollama (per defecte "llama3")
#' @param host URL base d'Ollama (opcional)
#' @param fitxer_qmd Ruta del fitxer `.qmd` a generar (opcional). Si és NULL,
#'   imprimeix el resultat per consola.
#' @param render Si \code{TRUE} (per defecte) i \code{fitxer_qmd} és especificat,
#'   renderitza el `.qmd` a HTML automàticament via \code{quarto::quarto_render()}.
#'
#' @return Text amb l'avaluació de sensibilitat (invisible)
#' @export
#'
#' @examples
#' \dontrun{
#' ollama_detectar_sensibles(df_pacients)
#' ollama_detectar_sensibles(df_clinical, model = "mistral")
#' ollama_detectar_sensibles(df_pacients, fitxer_qmd = "informe_sensibles.qmd")
#' ollama_detectar_sensibles(df_pacients, fitxer_qmd = "informe.qmd", render = FALSE)
#' }
ollama_detectar_sensibles <- function(df, model = "llama3", host = NULL,
                                      fitxer_qmd = NULL, render = TRUE) {
  if (!is.data.frame(df)) stop("'df' ha de ser un data frame.", call. = FALSE)

  # Resum sense valors reals (noms de columna + mostres)
  resum <- paste0(
    "Columnes del data frame (", nrow(df), " files, ", ncol(df), " columnes):\n",
    paste(sapply(names(df), function(col) {
      vals <- head(df[[col]], 3)
      sprintf("  - %s [%s]: %s", col, class(df[[col]])[1],
              paste(as.character(vals), collapse = " | "))
    }), collapse = "\n")
  )

  # Prompt adaptat: taula markdown quan es vol QMD
  if (!is.null(fitxer_qmd)) {
    prompt <- paste0(
      "Analitza les columnes d'aquest data frame de recerca sanitària.\n",
      "Retorna la resposta en format markdown amb aquestes dues seccions exactes:\n\n",
      "## Taula de sensibilitat\n",
      "Una taula markdown amb les columnes: Columna | Tipus | Risc | Acció recomanada\n",
      "On Risc és: ALT, MITJÀ o BAIX\n",
      "I Acció és: Anonimitzar, Pseudonimitzar, Eliminar o Mantenir\n",
      "Inclou TOTES les columnes del dataset, fins i tot les no sensibles (Risc BAIX).\n\n",
      "## Conclusions\n",
      "Un paràgraf breu amb els riscos principals i recomanacions generals.\n\n",
      resum
    )
  } else {
    prompt <- paste0(
      "Analitza les columnes d'aquest data frame de recerca sanitària i indica:\n",
      "1. Quines columnes contenen dades personals o sensibles (noms, DNIs, SIP, ",
      "dates de naixement, adreces, telèfons, correus, diagnòstics, etc.)\n",
      "2. El nivell de risc per columna: ALT / MITJÀ / BAIX\n",
      "3. Recomanació d'acció per a cada columna sensible ",
      "(anonimitzar, pseudonimitzar, eliminar, mantenir)\n\n",
      resum
    )
  }

  sp <- paste(
    "Ets un expert en protecció de dades en recerca sanitària (GDPR, LOPD).",
    "Respon en català, de forma estructurada i concisa."
  )

  text <- ollama(prompt, model = model, system_prompt = sp, host = host)

  if (!is.null(fitxer_qmd)) {
    .ollama_escriure_qmd(text, resum, nrow(df), ncol(df), model, fitxer_qmd)
    if (render) .ollama_renderitzar_qmd(fitxer_qmd)
  }

  invisible(text)
}

# Renderitza el QMD des d'un dir temporal per evitar _quarto.yml de directoris pare
.ollama_renderitzar_qmd <- function(fitxer_qmd) {
  if (!nzchar(Sys.which("quarto")))
    stop("Quarto CLI no trobat al sistema.", call. = FALSE)

  fitxer_abs <- normalizePath(fitxer_qmd, mustWork = TRUE)
  html_dest  <- sub("\\.qmd$", ".html", fitxer_abs)

  # Directori temporal sense _quarto.yml al path
  dir_tmp    <- tempfile("idisba_qmd_")
  dir.create(dir_tmp)
  on.exit(unlink(dir_tmp, recursive = TRUE), add = TRUE)

  fitxer_tmp <- file.path(dir_tmp, basename(fitxer_qmd))
  file.copy(fitxer_abs, fitxer_tmp)

  ret <- system2("quarto", c("render", shQuote(fitxer_tmp)),
                 stdout = TRUE, stderr = TRUE)
  estat <- attr(ret, "status") %||% 0L
  if (!is.null(estat) && estat != 0L)
    stop("Error en renderitzar el QMD:\n", paste(ret, collapse = "\n"), call. = FALSE)

  html_tmp <- sub("\\.qmd$", ".html", fitxer_tmp)
  if (!file.exists(html_tmp))
    stop("Quarto no ha generat l'HTML esperat.", call. = FALSE)

  file.copy(html_tmp, html_dest, overwrite = TRUE)
  message("Informe HTML generat: ", html_dest)
  invisible(html_dest)
}

# Escriu el fitxer QMD amb l'anàlisi de sensibilitat
.ollama_escriure_qmd <- function(analisi, resum_cols, n_files, n_cols, model, fitxer_qmd) {
  data_actual <- format(Sys.Date(), "%d/%m/%Y")

  contingut <- paste0(
    '---\n',
    'title: "Detecció de dades sensibles"\n',
    'subtitle: "Anàlisi automatitzada · Model: ', model, '"\n',
    'date: "', data_actual, '"\n',
    'lang: ca\n',
    'format:\n',
    '  html:\n',
    '    toc: true\n',
    '    toc-title: "Contingut"\n',
    '    theme: cosmo\n',
    '    embed-resources: true\n',
    '---\n\n',
    '## Informació del conjunt de dades\n\n',
    '| Paràmetre | Valor |\n',
    '|:----------|:------|\n',
    '| Files | ', n_files, ' |\n',
    '| Columnes | ', n_cols, ' |\n',
    '| Model Ollama | `', model, '` |\n',
    '| Data anàlisi | ', data_actual, ' |\n\n',
    '## Columnes analitzades\n\n',
    '```\n',
    resum_cols, '\n',
    '```\n\n',
    analisi, '\n'
  )

  writeLines(contingut, fitxer_qmd, useBytes = TRUE)
  message("Fitxer QMD creat: ", fitxer_qmd)
}

# ── Estat de sessió ───────────────────────────────────────────────────────────

.ollama_sessio <- new.env(parent = emptyenv())
.ollama_sessio$missatges <- list()

# ── Helpers interns ───────────────────────────────────────────────────────────

.ollama_host <- function(host = NULL) {
  if (!is.null(host)) return(host)
  Sys.getenv("OLLAMA_HOST", unset = "http://localhost:11434")
}
