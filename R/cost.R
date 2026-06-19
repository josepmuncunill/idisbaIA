# cost.R — Funcions de cost Bedrock (requereix rol IAM amb ce:GetCostAndUsage)

# ── Taula de preus ($ per milió de tokens) ───────────────────────────────────
.PREUS <- data.frame(
  model_pattern = c("claude-haiku-4-5", "claude-sonnet-4-5", "claude-sonnet-4-6",
                    "claude-opus-4-5",  "nova-micro", "nova-lite", "nova-pro"),
  input_per_M   = c(0.80,  3.00,  3.00, 15.00, 0.035, 0.06, 0.80),
  output_per_M  = c(4.00, 15.00, 15.00, 75.00, 0.140, 0.24, 3.20),
  stringsAsFactors = FALSE
)

# Correspondència noms AWS → patró model
.AWS_MODELS <- data.frame(
  aws_pattern   = c("Haiku 4.5", "Sonnet 4.5", "Sonnet 4.6", "Opus 4.5",
                    "Nova Micro", "Nova Lite", "Nova Pro"),
  model_pattern = c("claude-haiku-4-5", "claude-sonnet-4-5", "claude-sonnet-4-6",
                    "claude-opus-4-5",  "nova-micro", "nova-lite", "nova-pro"),
  stringsAsFactors = FALSE
)

.preu_model <- function(model_id) {
  for (i in seq_len(nrow(.PREUS))) {
    if (grepl(.PREUS$model_pattern[i], model_id, fixed = TRUE))
      return(list(input = .PREUS$input_per_M[i], output = .PREUS$output_per_M[i]))
  }
  list(input = NA_real_, output = NA_real_)
}

.model_pattern <- function(model_id) {
  for (p in .PREUS$model_pattern)
    if (grepl(p, model_id, fixed = TRUE)) return(p)
  model_id
}

.aws_a_pattern <- function(servei) {
  for (i in seq_len(nrow(.AWS_MODELS)))
    if (grepl(.AWS_MODELS$aws_pattern[i], servei, fixed = TRUE))
      return(.AWS_MODELS$model_pattern[i])
  servei
}

.llegir_logs_cost <- function(dir_logs, mes, usuari) {
  fitxers <- list.files(dir_logs,
                        pattern = "^log_.*_\\d{4}-\\d{2}\\.csv$",
                        full.names = TRUE)
  if (!is.null(mes))    fitxers <- fitxers[grepl(mes,    fitxers, fixed = TRUE)]
  if (!is.null(usuari)) fitxers <- fitxers[grepl(usuari, fitxers, fixed = TRUE)]
  if (length(fitxers) == 0) return(NULL)

  df <- do.call(rbind, lapply(fitxers, function(f) {
    tryCatch(read.csv(f, stringsAsFactors = FALSE), error = function(e) NULL)
  }))
  if (is.null(df) || nrow(df) == 0) return(NULL)
  df$mes <- substr(df$timestamp, 1, 7)
  df
}


#' Cost estimat de Bedrock per usuari i model (basat en log local)
#'
#' Llegeix els logs de `/srv/bedrock/` i calcula el cost estimat aplicant
#' els preus oficials als tokens consumits.
#' Requereix accés de lectura a `/srv/bedrock/`.
#'
#' @param dir_logs Directori amb els logs (default `/srv/bedrock`)
#' @param mes      Filtra per mes "YYYY-MM" (NULL = tots)
#' @param usuari   Filtra per usuari (NULL = tots)
#' @param per_dia  Si TRUE, desglossa per dia en comptes de per mes (default FALSE)
#' @return data.frame amb cost estimat per usuari, model i període
#' @export
ia_cost_log <- function(dir_logs = "/srv/bedrock", mes = NULL, usuari = NULL,
                        per_dia = FALSE) {
  df <- .llegir_logs_cost(dir_logs, mes, usuari)
  if (is.null(df)) {
    message("Cap log trobat.")
    return(invisible(NULL))
  }

  df$tokens_input  <- as.numeric(df$tokens_input)
  df$tokens_output <- as.numeric(df$tokens_output)
  df$cost_input  <- mapply(function(m, t) t / 1e6 * .preu_model(m)$input,
                           df$model, df$tokens_input)
  df$cost_output <- mapply(function(m, t) t / 1e6 * .preu_model(m)$output,
                           df$model, df$tokens_output)
  df$cost_total  <- df$cost_input + df$cost_output
  df$model_pattern <- sapply(df$model, .model_pattern)

  periode <- if (per_dia) substr(df$timestamp, 1, 10) else df$mes
  df$periode <- periode

  resum <- aggregate(
    cbind(n_consultes = rep(1, nrow(df)),
          tokens_input, tokens_output, cost_usd = cost_total) ~ periode + usuari + model_pattern,
    data = transform(df, n_consultes = 1),
    FUN  = sum
  )
  resum$cost_usd <- round(resum$cost_usd, 4)
  resum[order(resum$periode, -resum$cost_usd), ]
}


#' Cost real de Bedrock des d'AWS Cost Explorer
#'
#' Consulta la factura real d'AWS per al mes indicat.
#' Requereix permís IAM `ce:GetCostAndUsage` al rol de la instància.
#'
#' @param mes Mes en format "YYYY-MM" (default: mes actual)
#' @return data.frame amb cost real per model, o NULL si no hi ha accés
#' @export
ia_cost_aws <- function(mes = format(Sys.Date(), "%Y-%m")) {
  if (!requireNamespace("paws.cost.management", quietly = TRUE))
    stop("Paquet 'paws.cost.management' no instal·lat.", call. = FALSE)

  inici <- paste0(mes, "-01")
  fi    <- format(seq(as.Date(inici), by = "month", length.out = 2)[2], "%Y-%m-%d")

  ce   <- paws.cost.management::costexplorer()
  resp <- tryCatch(
    ce$get_cost_and_usage(
      TimePeriod  = list(Start = inici, End = fi),
      Granularity = "MONTHLY",
      Metrics     = list("UnblendedCost"),
      GroupBy     = list(list(Type = "DIMENSION", Key = "SERVICE"))
    ),
    error = function(e) {
      if (grepl("AccessDenied", e$message))
        stop("Sense permís per consultar costos AWS (ce:GetCostAndUsage).\n",
             "Aquesta funció requereix un rol IAM específic.", call. = FALSE)
      stop(e$message, call. = FALSE)
    }
  )

  grups <- resp$ResultsByTime[[1]]$Groups
  if (length(grups) == 0) return(data.frame())

  df <- do.call(rbind, lapply(grups, function(g) {
    data.frame(servei    = g$Keys[[1]],
               cost_aws  = as.numeric(g$Metrics$UnblendedCost$Amount),
               stringsAsFactors = FALSE)
  }))
  df <- df[grepl("Bedrock|Claude|Nova", df$servei) & df$cost_aws > 0, ]
  df$model_pattern <- sapply(df$servei, .aws_a_pattern)
  df[order(-df$cost_aws), ]
}


#' Resum de costos Bedrock: factura AWS + desglos per usuari
#'
#' Combina el cost real d'AWS Cost Explorer amb la proporció de tokens
#' de cada usuari del log local per estimar el cost real per usuari.
#' Requereix permís IAM `ce:GetCostAndUsage` i accés a `/srv/bedrock/`.
#'
#' @param mes      Mes en format "YYYY-MM" (default: mes actual)
#' @param dir_logs Directori amb els logs (default `/srv/bedrock`)
#' @return data.frame amb cost real per usuari (invisible)
#' @export
ia_cost_resum <- function(mes = format(Sys.Date(), "%Y-%m"),
                          dir_logs = "/srv/bedrock") {
  aws <- tryCatch(ia_cost_aws(mes), error = function(e) {
    message("AWS Cost Explorer: ", e$message)
    NULL
  })
  log <- ia_cost_log(dir_logs, mes = mes)

  if (is.null(log)) {
    message("Sense dades de log per al mes ", mes)
    return(invisible(NULL))
  }

  # Proporcions per usuari dins de cada model
  log$prop <- ave(log$cost_usd, log$model_pattern,
                  FUN = function(x) x / sum(x))

  # Unir amb cost real AWS
  if (!is.null(aws) && nrow(aws) > 0) {
    log <- merge(log, aws[, c("model_pattern", "cost_aws")],
                 by = "model_pattern", all.x = TRUE)
    log$cost_real <- round(log$cost_aws * log$prop, 4)
  } else {
    log$cost_aws  <- NA_real_
    log$cost_real <- NA_real_
  }

  log <- log[order(-log$cost_usd), ]

  # ── Impressió ─────────────────────────────────────────────────────────────
  cat(sprintf("── Cost Bedrock · %s ────────────────────────────────────────\n", mes))

  if (!is.null(aws) && nrow(aws) > 0) {
    cat("\nFACTURA AWS (cost real per model):\n")
    cat(sprintf("  %-38s  %8s\n", "Model", "Cost $"))
    cat(sprintf("  %-38s  %8s\n", "-----", "------"))
    for (i in seq_len(nrow(aws)))
      cat(sprintf("  %-38s  %8.4f\n",
                  gsub(" \\(Amazon Bedrock Edition\\)", "", aws$servei[i]),
                  aws$cost_aws[i]))
    cat(sprintf("  %-38s  %8.4f\n", "TOTAL", sum(aws$cost_aws)))
  } else {
    cat("\nFACTURA AWS: no disponible\n")
  }

  cat("\nDESGLOS PER USUARI:\n")
  cat(sprintf("  %-15s  %-20s  %6s  %8s  %8s\n",
              "Usuari", "Model", "N", "Est. $", "Real $"))
  cat(sprintf("  %-15s  %-20s  %6s  %8s  %8s\n",
              "------", "-----", "-", "------", "------"))
  for (i in seq_len(nrow(log)))
    cat(sprintf("  %-15s  %-20s  %6d  %8.4f  %8s\n",
      log$usuari[i], log$model_pattern[i], log$n_consultes[i],
      log$cost_usd[i],
      if (is.na(log$cost_real[i])) "—" else sprintf("%.4f", log$cost_real[i])))

  cat(sprintf("  %-38s  %8.4f  %8.4f\n", "TOTAL",
              sum(log$cost_usd), sum(log$cost_real, na.rm = TRUE)))
  cat("─────────────────────────────────────────────────────────────────\n")
  cat(" Est. $ = estimació per preus oficials\n")
  cat(" Real $ = proporció del cost real facturat per AWS\n\n")

  invisible(log)
}
