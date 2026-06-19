# ia_agent.R — Agent IA de propòsit general amb suport multi-agent
# Institut IDISBA | idisbaIA package

.AG_MAX_ITER  <- 10
.AG_MAX_DEPTH <- 3L

.AG_MODELS <- list(
  sonnet = "eu.anthropic.claude-sonnet-4-5-20250929-v1:0",
  opus   = "eu.anthropic.claude-opus-4-5-20251101-v1:0",
  haiku  = "eu.anthropic.claude-haiku-4-5-20251001-v1:0"
)

.AG_SYSTEM <- "Ets un agent IA de propòsit general. Tens accés al sistema de fitxers,
pots executar codi R i pots llançar sub-agents especialitzats per delegar sub-tasques.

EINES DISPONIBLES:
- llistar_fitxers(path, pattern, recursive): Llista fitxers i directoris
- llegir_fitxer(path): Llegeix el contingut d'un fitxer de text (màx 500 KB)
- escriure_fitxer(path, contingut): Crea o sobreescriu un fitxer
- executar_r(codi): Executa codi R; les variables persisteixen entre cridades
- llançar_agent(prompt, eines, system_prompt): Llança un sub-agent especialitzat

MEMÒRIA PERSISTENT:
- El fitxer 'agent_memory.md' de la carpeta de treball guarda context de sessions anteriors
- Si existeix, el seu contingut apareix al context inicial sota '── MEMÒRIA ──'
- Al final de cada tasca, actualitza 'agent_memory.md' si has après algo rellevant:
    · Estructura del projecte i fitxers clau
    · Anàlisis completades i resultats importants
    · Decisions preses i el seu motiu
    · Problemes o limitacions detectats
- Llegeix el fitxer abans d'escriure'l per conservar les entrades anteriors
- No escriguis informació trivial ni repeteixis el que ja hi ha

NORMES:
- Treballa sempre dins del directori base indicat a l'inici
- Usa rutes relatives al directori base
- Llegeix un fitxer abans de modificar-lo
- Usa llançar_agent per delegar sub-tasques especialitzades
- Respon en català. Sigues concís en el raonament entre eines."

# Entorn persistent d'execució R compartit entre agent i sub-agents
.ag_r_env <- new.env(parent = globalenv())

# Estat global de l'agent (compartit per tots els nivells)
.ag_st <- new.env(parent = emptyenv())

.ag_reset <- function(dir_base, model_id, verbose) {
  .ag_st$dir_base    <- dir_base
  .ag_st$model_id    <- model_id
  .ag_st$verbose     <- verbose
  .ag_st$profunditat <- 0L
  .ag_st$llegits     <- character(0)
  .ag_st$escrits     <- character(0)
  .ag_st$tok_in      <- 0L
  .ag_st$tok_out     <- 0L
  rm(list = ls(envir = .ag_r_env), envir = .ag_r_env)
  assign(".dir_base", dir_base, envir = .ag_r_env)
}

# Prefix de log segons profunditat
.ag_prefix <- function() strrep("  ", .ag_st$profunditat)

# ── Implementació de les eines ────────────────────────────────────────────────

.ag_llistar <- function(p) {
  path      <- p$path %||% "."
  pattern   <- p$pattern %||% NULL
  recursive <- isTRUE(p$recursive)

  path_abs <- file.path(.ag_st$dir_base, path)
  if (!dir.exists(path_abs))
    return(paste0("ERROR: directori no trobat: ", path))

  entrades <- list.files(path_abs, pattern = pattern, recursive = recursive,
                         full.names = FALSE, include.dirs = TRUE)
  if (length(entrades) == 0) return("(directori buit)")

  info  <- file.info(file.path(path_abs, entrades))
  tipus <- ifelse(info$isdir, "[D]", "[F]")
  mides <- ifelse(info$isdir, "", paste0("  ", .ag_fmt_mida(info$size)))
  paste(paste0(tipus, " ", entrades, mides), collapse = "\n")
}

.AG_EXTS_BINARIES <- c("xlsx","xls","xlsm","docx","doc","pptx","ppt",
                       "pdf","rds","rda","rdata","zip","gz","tar","bz2",
                       "png","jpg","jpeg","gif","bmp","tiff","svg",
                       "mp3","mp4","wav","avi","mov",
                       "so","dll","exe","bin","o")

.AG_FITXERS_BLOCATS <- c("api_keys.csv",".env",".Renviron","credentials",
                         ".aws/credentials","secrets.csv","passwords.csv")

.ag_llegir <- function(p) {
  path <- p$path
  if (is.null(path)) return("ERROR: cal el paràmetre 'path'")

  # Bloquejar fitxers sensibles per nom
  nom_fitxer <- basename(path)
  if (nom_fitxer %in% .AG_FITXERS_BLOCATS || path %in% .AG_FITXERS_BLOCATS)
    return(paste0("ACCÉS DENEGAT: '", path, "' conté informació sensible i no es pot llegir."))

  path_abs <- file.path(.ag_st$dir_base, path)
  if (!file.exists(path_abs)) return(paste0("ERROR: fitxer no trobat: ", path))
  if (isTRUE(file.info(path_abs)$isdir))
    return(paste0("ERROR: '", path, "' és un directori; usa llistar_fitxers"))

  # Bloquejar fitxers binaris per extensió
  ext <- tolower(tools::file_ext(path))
  if (ext %in% .AG_EXTS_BINARIES)
    return(paste0("ERROR: '", path, "' és un fitxer binari (.", ext,
                  "). No es pot llegir com a text. Usa executar_r per processar-lo."))

  mida <- file.info(path_abs)$size
  if (mida > 500000)
    return(paste0("ERROR: fitxer massa gran (", .ag_fmt_mida(mida), "). Màxim 500 KB."))

  lines <- tryCatch(
    readLines(path_abs, warn = FALSE, encoding = "UTF-8"),
    error = function(e) paste0("ERROR llegint fitxer: ", e$message)
  )
  if (length(lines) == 1 && startsWith(lines, "ERROR")) return(lines)

  .ag_st$llegits <- union(.ag_st$llegits, path)
  paste0("=== ", path, " (", length(lines), " línies) ===\n", paste(lines, collapse = "\n"))
}

.ag_escriure <- function(p) {
  path      <- p$path
  contingut <- p$contingut
  if (is.null(path) || is.null(contingut))
    return("ERROR: cal els paràmetres 'path' i 'contingut'")

  path_abs <- file.path(.ag_st$dir_base, path)
  dir_pare <- dirname(path_abs)
  if (!dir.exists(dir_pare))
    dir.create(dir_pare, recursive = TRUE, showWarnings = FALSE)

  existia <- file.exists(path_abs)
  tryCatch({
    cat(contingut, file = path_abs, sep = "")
    .ag_st$escrits <- union(.ag_st$escrits, path)
    paste0(if (existia) "Actualitzat: " else "Creat: ", path,
           " (", nchar(contingut, type = "bytes"), " bytes)")
  }, error = function(e) paste0("ERROR escrivint '", path, "': ", e$message))
}

.ag_executar_r <- function(p) {
  codi <- p$codi
  if (is.null(codi)) return("ERROR: cal el paràmetre 'codi'")

  old_wd <- getwd()
  on.exit(setwd(old_wd), add = TRUE)
  setwd(.ag_st$dir_base)

  resultat <- NULL
  output <- tryCatch(
    capture.output(
      resultat <- withCallingHandlers(
        eval(parse(text = codi), envir = .ag_r_env),
        warning = function(w) {
          message("AVÍS: ", conditionMessage(w))
          invokeRestart("muffleWarning")
        }
      ),
      type = "output"
    ),
    error = function(e) paste0("ERROR R: ", e$message)
  )

  if (length(output) == 1 && startsWith(output, "ERROR R:")) return(output)

  res_txt <- if (!is.null(resultat))
    tryCatch(paste(capture.output(print(resultat)), collapse = "\n"), error = function(e) "")
  else ""

  parts <- character(0)
  if (length(output) > 0 && any(nchar(output) > 0))
    parts <- c(parts, paste0("Output:\n", paste(output, collapse = "\n")))
  if (nchar(res_txt) > 0)
    parts <- c(parts, paste0("Resultat:\n", res_txt))
  if (length(parts) == 0) "OK (sense output)" else paste(parts, collapse = "\n\n")
}

.ag_llancar <- function(p) {
  if (.ag_st$profunditat >= .AG_MAX_DEPTH)
    return(sprintf("ERROR: profunditat màxima de sub-agents assolida (%d)", .AG_MAX_DEPTH))

  prompt_sub   <- p$prompt
  eines_noms   <- p$eines %||% c("llistar_fitxers", "llegir_fitxer", "escriure_fitxer", "executar_r")
  system_extra <- p$system_prompt %||% NULL

  if (is.null(prompt_sub)) return("ERROR: cal el paràmetre 'prompt'")

  # Filtrar eines vàlides (excloure llançar_agent si el sub-agent no el necessita)
  eines_valides <- names(.AG_TOOLS_MAP)
  eines_sel     <- intersect(eines_noms, eines_valides)
  if (length(eines_sel) == 0)
    return(paste0("ERROR: cap eina vàlida. Disponibles: ", paste(eines_valides, collapse = ", ")))

  tools_sub <- unname(.AG_TOOLS_MAP[eines_sel])

  system_sub <- paste0(
    "Ets un sub-agent especialitzat. Tens accés a les eines: ",
    paste(eines_sel, collapse = ", "), ".\n\n",
    if (!is.null(system_extra)) paste0(system_extra, "\n\n") else "",
    "Treballa dins del directori base indicat. Usa rutes relatives. Respon en català."
  )

  missatge_sub <- paste0(
    "Directori base: ", .ag_st$dir_base, "\n\n",
    "Sub-tasca: ", prompt_sub
  )

  pref <- .ag_prefix()
  cat(sprintf("\n%s[Sub-agent nivell %d] Eines: %s\n",
              pref, .ag_st$profunditat + 1L, paste(eines_sel, collapse = ", ")))
  cat(sprintf("%s[Sub-agent] Tasca: %s\n", pref, substr(prompt_sub, 1, 200)))

  .ag_st$profunditat <- .ag_st$profunditat + 1L
  on.exit(.ag_st$profunditat <- .ag_st$profunditat - 1L, add = TRUE)

  msgs <- .ag_loop(missatge_sub, .ag_st$model_id, .ag_st$verbose,
                   tools = tools_sub, system = system_sub)

  # Extreure la resposta textual final del sub-agent
  text_final <- ""
  for (msg in rev(msgs)) {
    if (!identical(msg$role, "assistant")) next
    for (bloc in msg$content) {
      if (identical(bloc$type, "text") && nchar(trimws(bloc$text)) > 0) {
        text_final <- bloc$text
        break
      }
    }
    if (nchar(text_final) > 0) break
  }

  if (nchar(text_final) == 0) text_final <- "Sub-agent completat sense resposta textual."
  paste0("[Sub-agent completat]\n", text_final)
}

.ag_fmt_mida <- function(bytes) {
  ifelse(bytes < 1024,    paste0(bytes, " B"),
  ifelse(bytes < 1048576, paste0(round(bytes / 1024, 1), " KB"),
                          paste0(round(bytes / 1048576, 1), " MB")))
}

# ── Mapa d'eines (nom → definició Bedrock) ────────────────────────────────────
# Estructura com a llista nomenada per permetre subconjunts dinàmics

.AG_TOOLS_MAP <- list(

  llistar_fitxers = list(
    name        = "llistar_fitxers",
    description = "Llista fitxers i subdirectoris d'una carpeta. Usa '.' per al directori base.",
    input_schema = list(
      type = "object",
      properties = list(
        path      = list(type = "string",  description = "Ruta relativa al directori base (default '.')"),
        pattern   = list(type = "string",  description = "Regex per filtrar noms de fitxer (opcional)"),
        recursive = list(type = "boolean", description = "Si TRUE, cerca en subdirectoris")
      )
    )
  ),

  llegir_fitxer = list(
    name        = "llegir_fitxer",
    description = "Llegeix el contingut complet d'un fitxer de text. Màxim 500 KB.",
    input_schema = list(
      type       = "object",
      properties = list(
        path = list(type = "string", description = "Ruta relativa al fitxer")
      ),
      required   = list("path")
    )
  ),

  escriure_fitxer = list(
    name        = "escriure_fitxer",
    description = "Crea un fitxer nou o sobreescriu un d'existent. Crea directoris pare si cal.",
    input_schema = list(
      type       = "object",
      properties = list(
        path      = list(type = "string", description = "Ruta relativa on escriure"),
        contingut = list(type = "string", description = "Contingut complet del fitxer")
      ),
      required   = list("path", "contingut")
    )
  ),

  executar_r = list(
    name        = "executar_r",
    description = "Executa codi R. Variables i paquets persisteixen entre cridades. Working dir = directori base.",
    input_schema = list(
      type       = "object",
      properties = list(
        codi = list(type = "string", description = "Codi R a executar")
      ),
      required   = list("codi")
    )
  ),

  llancar_agent = list(
    name        = "llancar_agent",
    description = paste0(
      "Llança un sub-agent especialitzat per completar una sub-tasca. ",
      "Eines disponibles per al sub-agent: llistar_fitxers, llegir_fitxer, ",
      "escriure_fitxer, executar_r, llancar_agent. ",
      "Profunditat màxima: ", .AG_MAX_DEPTH, " nivells."
    ),
    input_schema = list(
      type       = "object",
      properties = list(
        prompt = list(
          type        = "string",
          description = "Descripció de la sub-tasca per al sub-agent"
        ),
        eines = list(
          type        = "array",
          items       = list(type = "string"),
          description = paste0("Eines que tindrà el sub-agent. Valors possibles: ",
                               "llistar_fitxers, llegir_fitxer, escriure_fitxer, ",
                               "executar_r, llancar_agent")
        ),
        system_prompt = list(
          type        = "string",
          description = "Instruccions addicionals de comportament per al sub-agent (opcional)"
        )
      ),
      required = list("prompt", "eines")
    )
  )
)

# ── Executor d'eines ──────────────────────────────────────────────────────────

.ag_executar <- function(nom, params) {
  pref <- .ag_prefix()
  tryCatch(
    switch(nom,
      llistar_fitxers = .ag_llistar(params),
      llegir_fitxer   = .ag_llegir(params),
      escriure_fitxer = .ag_escriure(params),
      executar_r      = .ag_executar_r(params),
      llancar_agent   = .ag_llancar(params),
      paste0("Eina desconeguda: ", nom)
    ),
    error = function(e) paste0("ERROR [", nom, "]: ", e$message)
  )
}

# Converteix el resultat d'una eina a text UTF-8 net, eliminant bytes invàlids
.ag_sanititzar_resultat <- function(res) {
  txt <- tryCatch(as.character(res), error = function(e) paste0("ERROR: ", e$message))
  if (length(txt) != 1) txt <- paste(txt, collapse = "\n")
  tryCatch(
    iconv(txt, from = "UTF-8", to = "UTF-8", sub = ""),
    error = function(e) "[resultat no representable com a text UTF-8]"
  )
}

# ── Bucle de l'agent ──────────────────────────────────────────────────────────

.ag_loop <- function(missatge_ini, model_id, verbose,
                     tools  = unname(.AG_TOOLS_MAP),
                     system = .AG_SYSTEM) {
  messages <- list(list(role = "user", content = missatge_ini))
  iter     <- 0L
  pref     <- .ag_prefix()

  invocar <- function(msgs) {
    cos <- list(messages = msgs, tools = tools, system = system,
                model = model_id, max_tokens = 2048L)
    httr2::request(.ia_url()) |>
      httr2::req_url_path_append("invoke-step") |>
      httr2::req_headers(`X-API-KEY` = .ia_clau()) |>
      httr2::req_body_json(cos) |>
      httr2::req_error(body = function(r) {
        err <- tryCatch(httr2::resp_body_json(r)$error, error = function(e) NULL)
        if (is.null(err)) return(NULL)
        paste(as.character(err), collapse = " ")
      }) |>
      httr2::req_perform() |>
      httr2::resp_body_json(simplifyVector = FALSE)
  }

  repeat {
    iter <- iter + 1L
    if (iter > .AG_MAX_ITER) { message(pref, "AVÍS: màxim d'iteracions assolit"); break }

    r <- tryCatch(invocar(messages),
                  error = function(e) { message(pref, "Error Bedrock: ", e$message); NULL })
    if (is.null(r)) break

    .ag_st$tok_in  <- .ag_st$tok_in  + as.integer(r$tokens_input  %||% 0L)
    .ag_st$tok_out <- .ag_st$tok_out + as.integer(r$tokens_output %||% 0L)

    stop_reason <- r$stop_reason
    content     <- r$content

    messages <- c(messages, list(list(role = "assistant", content = content)))

    if (verbose) {
      for (bloc in content)
        if (identical(bloc$type, "text") && nchar(trimws(bloc$text)) > 0)
          cat(pref, "[Agent]", bloc$text, "\n")
    }

    if (stop_reason == "end_turn") break

    if (stop_reason == "tool_use") {
      tool_results <- list()
      for (bloc in content) {
        if (identical(bloc$type, "tool_use")) {
          if (verbose) cat(sprintf("%s[Eina] %s\n", pref, bloc$name))
          res <- .ag_executar(bloc$name, bloc$input)
          res_txt <- .ag_sanititzar_resultat(res)
          if (nchar(res_txt) > 8000)
            res_txt <- paste0(substr(res_txt, 1, 8000), "\n[...truncat a 8.000 caràcters]")
          if (verbose) cat(sprintf("%s[Resultat] %s\n", pref, substr(res_txt, 1, 600)))
          tool_results <- c(tool_results, list(list(
            type        = "tool_result",
            tool_use_id = bloc$id,
            content     = res_txt
          )))
        }
      }
      messages <- c(messages, list(list(role = "user", content = tool_results)))
    }
  }

  invisible(messages)
}

# ── Punt d'entrada públic ─────────────────────────────────────────────────────

#' Agent IA de propòsit general amb suport multi-agent
#'
#' Executa un agent intel·ligent que pot llistar directoris, llegir i escriure
#' fitxers, executar codi R i llançar sub-agents especialitzats de forma autònoma.
#' L'agent usa AWS Bedrock directament (requereix credencials AWS configurades).
#'
#' @param prompt Descripció de la tasca a realitzar
#' @param carpeta Directori base de treball (per defecte, directori de treball actual)
#' @param model Model a usar: "sonnet" (default), "opus" o "haiku"
#' @param verbose Mostrar raonament i accions de l'agent (default TRUE)
#'
#' @return Llista invisible amb \code{llegits}, \code{escrits} i \code{missatges}
#' @export
#'
#' @examples
#' \dontrun{
#' # Tasca simple
#' ia_agent("Crea un README.md que descrigui els fitxers d'aquest directori")
#'
#' # Tasca que el model pot delegar a sub-agents
#' ia_agent("Analitza tots els CSV (sub-agent lector) i genera un informe (sub-agent escriptor)")
#'
#' # Amb model més potent per tasques complexes
#' ia_agent("Revisa i refactoritza tot el codi R del projecte", model = "opus")
#' }
ia_agent <- function(prompt, carpeta = getwd(), model = "sonnet", verbose = TRUE) {
  carpeta  <- normalizePath(carpeta, mustWork = TRUE)
  model_id <- .AG_MODELS[[model]] %||% .AG_MODELS$sonnet
  .ag_reset(carpeta, model_id, verbose)

  # Llegir memòria persistent si existeix
  memory_path <- file.path(carpeta, "agent_memory.md")
  memory_bloc <- NULL
  if (file.exists(memory_path)) {
    mem_lines <- tryCatch(
      readLines(memory_path, warn = FALSE, encoding = "UTF-8"),
      error = function(e) NULL
    )
    if (!is.null(mem_lines) && any(nchar(trimws(mem_lines)) > 0)) {
      memory_bloc <- paste0(
        "\n\n── MEMÒRIA (sessions anteriors) ─────────────────────────\n",
        paste(mem_lines, collapse = "\n"),
        "\n─────────────────────────────────────────────────────────"
      )
      if (verbose) cat("Memòria carregada:", memory_path, "\n")
    }
  }

  missatge <- paste0(
    "Directori base de treball: ", carpeta,
    if (!is.null(memory_bloc)) memory_bloc else "",
    "\n\nTasca: ", prompt
  )

  if (verbose) {
    cat("=== AGENT IA IDISBA ===\n")
    cat("Model  :", model, "\n")
    cat("Carpeta:", carpeta, "\n")
    cat("Tasca  :", prompt, "\n\n")
  }

  msgs <- .ag_loop(missatge, model_id, verbose)

  .ia_log_consulta(model_id, "ia_agent", prompt, "", .ag_st$tok_in, .ag_st$tok_out)

  if (verbose) {
    cat("\n── Resum ────────────────────────────────────\n")
    if (length(.ag_st$llegits) > 0)
      cat("Llegits:", paste(.ag_st$llegits, collapse = ", "), "\n")
    if (length(.ag_st$escrits) > 0)
      cat("Escrits:", paste(.ag_st$escrits, collapse = ", "), "\n")
    if ("agent_memory.md" %in% .ag_st$escrits)
      cat("Memòria actualitzada: agent_memory.md\n")
    if (length(.ag_st$llegits) == 0 && length(.ag_st$escrits) == 0)
      cat("Cap fitxer accedit.\n")
    cat("─────────────────────────────────────────────\n")
  }

  invisible(list(
    llegits   = .ag_st$llegits,
    escrits   = .ag_st$escrits,
    missatges = msgs
  ))
}
