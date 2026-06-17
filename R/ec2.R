# ec2.R — Recomanació d'instància EC2 per a tasques bioinformàtiques
# Funcions pures (sense LLM): llegeix /proc i IMDS, aplica regles R.

# ── Catàleg d'instàncies ──────────────────────────────────────────────────────
# Preus aproximats on-demand eu-west-1 (EUR). Actualitzar periòdicament.
.EC2_CATALEG <- data.frame(
  nom = c(
    "t3.medium",  "t3.large",
    "m6i.large",  "m6i.xlarge",  "m6i.4xlarge",
    "m7i.xlarge", "m7i.4xlarge",
    "r6i.large",  "r6i.xlarge",  "r6i.4xlarge",  "r6i.8xlarge",
    "r7i.large",  "r7i.xlarge",  "r7i.4xlarge",  "r7i.8xlarge",
    "c6i.xlarge", "c6i.4xlarge", "c6i.8xlarge",
    "c7i.xlarge", "c7i.4xlarge",
    "g4dn.xlarge","g4dn.4xlarge",
    "p3.2xlarge"
  ),
  vcpu = c(
     2,  4,   2,  4, 16,   4, 16,
     2,  4, 16, 32,   2,  4, 16, 32,
     4, 16, 32,   4, 16,
     4, 16,  8
  ),
  ram_gb = c(
     4,  8,   8, 16, 64,  16, 64,
    16, 32,128,256,  16, 32,128,256,
     8, 32, 64,   8, 32,
    16, 64, 61
  ),
  gpu = c(rep(FALSE, 20), TRUE, TRUE, TRUE),
  gpu_model  = c(rep(NA, 20), "T4", "T4", "V100"),
  gpu_mem_gb = c(rep(0,  20),  16,   16,    16),
  preu_eur_h = c(
    0.04, 0.08,
    0.09, 0.18, 0.72,  0.20, 0.80,
    0.12, 0.24, 0.95, 1.90,  0.13, 0.25, 1.00, 2.00,
    0.16, 0.64, 1.28,  0.18, 0.70,
    0.49, 1.40, 2.85
  ),
  perfil = c(
    "dev", "dev",
    "general", "general", "general", "general", "general",
    "memoria", "memoria", "memoria", "memoria",
    "memoria", "memoria", "memoria", "memoria",
    "cpu", "cpu", "cpu", "cpu", "cpu",
    "gpu", "gpu", "gpu_hpc"
  ),
  us_recomanat = c(
    "Dev, scripts lleugers, tests",
    "Dev, pipelines petites (<20 mostres)",
    "Analisi microarrays moderada",
    "Affymetrix / RNA-seq fins 50 mostres",
    "RNA-seq o WGS lots grans (>100 mostres)",
    "Affymetrix / RNA-seq fins 50 mostres (gen 7)",
    "RNA-seq o WGS lots grans (gen 7)",
    "scRNA-seq (Seurat <5k cel.lules), limma gran",
    "scRNA-seq (Seurat 5k-20k cel.lules)",
    "scRNA-seq gran (>20k cel.lules), multi-omics",
    "Integracio massiva, analisi de cohorts grans",
    "scRNA-seq (Seurat <5k cel.lules) (gen 7)",
    "scRNA-seq (Seurat 5k-20k cel.lules) (gen 7)",
    "scRNA-seq gran (>20k cel.lules) (gen 7)",
    "Integracio massiva (gen 7)",
    "Alineament STAR/HISAT2 <20 mostres WGS",
    "Alineament massiu WGS/WES (>50 mostres)",
    "Pipelines CPU-intensives molt grans",
    "Alineament STAR/HISAT2 <20 mostres WGS (gen 7)",
    "Alineament massiu WGS/WES (gen 7)",
    "DL lleuger, embeddings, fine-tuning petit",
    "DL moderat, xarxes neuronals, scVI",
    "DL intensiu, transformers grans"
  ),
  stringsAsFactors = FALSE
)

#' Consulta el cataleg d'instancies EC2 recomanades per bioinformatica
#'
#' @param perfil   Filtra per perfil: "dev","general","memoria","cpu","gpu","gpu_hpc"
#' @param min_ram  RAM minima en GB
#' @param min_vcpu Nombre minim de vCPUs
#' @return data.frame amb les instancies filtrades
#' @export
get_cataleg_instancies <- function(perfil = NULL, min_ram = NULL, min_vcpu = NULL) {
  df <- .EC2_CATALEG
  if (!is.null(perfil))   df <- df[df$perfil %in% perfil, ]
  if (!is.null(min_ram))  df <- df[df$ram_gb >= min_ram, ]
  if (!is.null(min_vcpu)) df <- df[df$vcpu   >= min_vcpu, ]
  df
}

# ── Regles per tipus de tasca ─────────────────────────────────────────────────

.EC2_REGLES <- list(

  microarrays = function(n, nc, mb, gpu) {
    n <- n %||% 50
    if      (n <= 100) list(nom = "m6i.xlarge",  bottleneck = "balancejat",
                            motiu = paste0(n, " mostres: general equilibrat"))
    else if (n <= 300) list(nom = "m6i.4xlarge", bottleneck = "cpu",
                            motiu = paste0(n, " mostres: CPU per normalitzacio/DEG"))
    else               list(nom = "r6i.xlarge",  bottleneck = "ram",
                            motiu = paste0(n, " mostres: matriu expressio massa gran per m6i"))
  },

  rnaseq = function(n, nc, mb, gpu) {
    n <- n %||% 20
    if      (n <= 20)  list(nom = "m6i.xlarge",  bottleneck = "balancejat",
                            motiu = paste0(n, " mostres: pipeline lleugera"))
    else if (n <= 80)  list(nom = "c6i.xlarge",  bottleneck = "cpu",
                            motiu = paste0(n, " mostres: alineament STAR/HISAT2 CPU-intensiu"))
    else if (n <= 150) list(nom = "c6i.4xlarge", bottleneck = "cpu",
                            motiu = paste0(n, " mostres: lots grans d'alineament"))
    else               list(nom = "c6i.8xlarge", bottleneck = "cpu",
                            motiu = paste0(n, " mostres: pipeline massiva, parallelisme maxim"))
  },

  wgs = function(n, nc, mb, gpu) {
    n <- n %||% 10
    if (n <= 30) list(nom = "c6i.4xlarge", bottleneck = "cpu",
                      motiu = paste0(n, " mostres WGS: BWA/GATK CPU i I/O intensius"))
    else         list(nom = "c6i.8xlarge", bottleneck = "cpu",
                      motiu = paste0(n, " mostres WGS: pipeline massiva"))
  },

  scrnaseq = function(n, nc, mb, gpu) {
    nc <- nc %||% ((n %||% 1) * 5000)
    if      (nc <= 5000)  list(nom = "r6i.xlarge",  bottleneck = "ram",
                               motiu = paste0(nc, " cel.lules: Seurat basic (32 GB suficients)"))
    else if (nc <= 20000) list(nom = "r6i.4xlarge", bottleneck = "ram",
                               motiu = paste0(nc, " cel.lules: Seurat necessita >=128 GB"))
    else                  list(nom = "r6i.8xlarge", bottleneck = "ram",
                               motiu = paste0(nc, " cel.lules: Seurat massiu, integracio inclosa"))
  },

  multiomics = function(n, nc, mb, gpu) {
    n <- n %||% 5
    if (n <= 10) list(nom = "r6i.4xlarge", bottleneck = "ram",
                      motiu = "integracio multi-omics: RAM principal coll d'ampolla")
    else         list(nom = "r6i.8xlarge", bottleneck = "ram",
                      motiu = paste0(n, " mostres multi-omics: cohort gran, RAM critica"))
  },

  deeplearning = function(n, nc, mb, gpu) {
    mb <- mb %||% 0
    n  <- n  %||% 0
    if (mb > 50 || n > 100)
      list(nom = "g4dn.4xlarge", bottleneck = "gpu",
           motiu = "dataset gran: es necessiten 4 GPU T4 en paral.lel")
    else
      list(nom = "g4dn.xlarge",  bottleneck = "gpu",
           motiu = "deep learning: GPU T4 16GB suficient per a models estandard")
  },

  general = function(n, nc, mb, gpu) {
    if (isTRUE(gpu))
      list(nom = "g4dn.xlarge", bottleneck = "gpu",   motiu = "tasca GPU generica")
    else
      list(nom = "m6i.xlarge",  bottleneck = "balancejat", motiu = "tasca general equilibrada")
  }
)

.EC2_ALIAS <- c(
  affymetrix = "microarrays", array      = "microarrays", microarray  = "microarrays",
  rna        = "rnaseq",      "rna-seq"  = "rnaseq",
  rnaseq_wgs = "wgs",         wes        = "wgs",         alignment   = "wgs",
  alineament = "wgs",         genome     = "wgs",
  scrna      = "scrnaseq",    seurat     = "scrnaseq",    singlecell  = "scrnaseq",
  "single-cell" = "scrnaseq", sc         = "scrnaseq",
  multi      = "multiomics",  multiome   = "multiomics",
  dl         = "deeplearning",pytorch    = "deeplearning",tensorflow  = "deeplearning",
  keras      = "deeplearning",scvi       = "deeplearning",nn          = "deeplearning"
)

# ── Helpers interns: lectura de sistema i IMDS ────────────────────────────────

.ec2_imds_token <- function() {
  tryCatch({
    out <- trimws(system(
      'curl -s --connect-timeout 2 -X PUT -H "X-aws-ec2-metadata-token-ttl-seconds: 60" http://169.254.169.254/latest/api/token',
      intern = TRUE))
    if (length(out) > 0 && nzchar(out[1])) out[1] else character(0)
  }, error = function(e) character(0))
}

.ec2_metadata <- function(path) {
  token <- .ec2_imds_token()
  if (length(token) == 0) return(NULL)
  tryCatch({
    out <- trimws(system(
      sprintf('curl -s --connect-timeout 2 -H "X-aws-ec2-metadata-token: %s" http://169.254.169.254/latest/meta-data/%s',
              token, path),
      intern = TRUE))
    if (length(out) > 0 && nzchar(out[1])) out[1] else NULL
  }, error = function(e) NULL)
}

.ec2_info_instancia <- function() {
  tipus <- .ec2_metadata("instance-type")
  id    <- .ec2_metadata("instance-id")
  zona  <- .ec2_metadata("placement/availability-zone")
  list(
    instance_type = tipus %||% "desconegut",
    instance_id   = id    %||% "<ID>",
    region        = if (!is.null(zona)) sub(".$", "", zona) else "<REGION>"
  )
}

.ec2_metriques <- function() {
  ram_pct <- tryCatch({
    mi    <- readLines("/proc/meminfo")
    val   <- function(p) as.numeric(gsub("[^0-9]", "", grep(p, mi, value=TRUE)[1]))
    total <- val("^MemTotal:")
    disp  <- val("^MemAvailable:")
    round(100 * (total - disp) / total, 1)
  }, error = function(e) NA_real_)

  disc_pct <- tryCatch({
    l <- system("df -P / | tail -1", intern = TRUE)
    as.numeric(gsub("%", "", strsplit(trimws(l), "\\s+")[[1]][5]))
  }, error = function(e) NA_real_)

  gpu_ok <- tryCatch({
    ex <- system("nvidia-smi -L > /dev/null 2>&1", ignore.stdout=TRUE, ignore.stderr=TRUE)
    ex == 0
  }, error = function(e) FALSE)

  list(ram_pct = ram_pct, disc_pct = disc_pct, gpu_disponible = gpu_ok)
}

# ── Funció principal ──────────────────────────────────────────────────────────

#' Recomana la instancia EC2 optima per a una tasca bioinformatica
#'
#' Funcio rapida basada en regles (sense LLM). Llegeix les metriques del sistema
#' i compara amb la instancia actual. Pensada per cridar-se al principi d'un
#' pipeline per verificar si la instancia es l'adequada.
#'
#' Tasques suportades: \code{"microarrays"}, \code{"rnaseq"}, \code{"wgs"},
#' \code{"scrnaseq"}, \code{"multiomics"}, \code{"deeplearning"}, \code{"general"}.
#' Aliases comuns: \code{"affymetrix"}, \code{"seurat"}, \code{"wes"},
#' \code{"pytorch"}, \code{"tensorflow"}, \code{"scvi"}, etc.
#'
#' @param tasca        Tipus d'analisi (vegeu la llista a dalt)
#' @param n_mostres    Nombre de mostres (millora la precisio)
#' @param n_cel_lules  Nombre de cel.lules (per scRNA-seq)
#' @param mida_gb      Mida total de les dades en GB
#' @param necessita_gpu Forca recomanacio GPU (default FALSE)
#' @param silenci      Suprimeix la sortida per consola (default FALSE)
#'
#' @return Objecte S3 \code{recomanacio_ec2} (llista estructurada, imprimible).
#'   Camps principals: \code{instancia_rec}, \code{cal_canviar}, \code{valoracio},
#'   \code{alertes}.
#'
#' @export
#'
#' @examples
#' \dontrun{
#' recomanar_instancia("rnaseq", n_mostres = 80)
#' recomanar_instancia("scrnaseq", n_cel_lules = 15000)
#'
#' # Us programatic al cap d'un pipeline
#' r <- recomanar_instancia("wgs", n_mostres = 40, silenci = TRUE)
#' if (r$valoracio == "insuficient") stop("Canvia a: ", r$instancia_rec)
#' }
recomanar_instancia <- function(
    tasca,
    n_mostres     = NULL,
    n_cel_lules   = NULL,
    mida_gb       = NULL,
    necessita_gpu = FALSE,
    silenci       = FALSE
) {
  # Normalitza i resol alias
  tipus <- tolower(trimws(tasca))
  alias <- .EC2_ALIAS[tipus]
  if (!is.na(alias)) tipus <- unname(alias)
  if (!tipus %in% names(.EC2_REGLES)) {
    message("Tasca '", tasca, "' no reconeguda, s'usa 'general'.")
    tipus <- "general"
  }

  rec     <- .EC2_REGLES[[tipus]](n_mostres, n_cel_lules, mida_gb, necessita_gpu)
  cat_rec <- .EC2_CATALEG[.EC2_CATALEG$nom == rec$nom, ]

  actual   <- tryCatch(.ec2_info_instancia(), error = function(e) NULL)
  metriques <- tryCatch(.ec2_metriques(),      error = function(e) NULL)

  tipus_actual <- if (!is.null(actual)) actual$instance_type else "desconeguda"
  cat_actual   <- .EC2_CATALEG[.EC2_CATALEG$nom == tipus_actual, ]

  # Valoració
  tipus_iguals <- (tipus_actual == rec$nom)
  valoracio <- if (tipus_iguals) {
    "adequada"
  } else if (nrow(cat_actual) > 0 && nrow(cat_rec) > 0) {
    ram_ok  <- cat_actual$ram_gb[1] >= cat_rec$ram_gb[1]
    vcpu_ok <- cat_actual$vcpu[1]   >= cat_rec$vcpu[1]
    gpu_ok  <- !cat_rec$gpu[1] || isTRUE(cat_actual$gpu[1])
    if (ram_ok && vcpu_ok && gpu_ok) "sobredimensionada" else "insuficient"
  } else if (nrow(cat_actual) == 0 && nrow(cat_rec) > 0) {
    fam <- sub("\\..*", "", tipus_actual)
    if      (grepl("^r", fam) && rec$bottleneck == "ram") "sobredimensionada"
    else if (grepl("^c", fam) && rec$bottleneck == "cpu") "sobredimensionada"
    else if (grepl("^g|^p", fam) && rec$bottleneck == "gpu") "sobredimensionada"
    else "insuficient"
  } else {
    "desconeguda"
  }

  # Alertes
  alertes <- character(0)
  if (!is.null(metriques)) {
    if (!is.na(metriques$disc_pct) && metriques$disc_pct >= 85)
      alertes <- c(alertes,
        paste0("Disc / al ", metriques$disc_pct, "% — neteja abans d'iniciar la tasca"))
    if (!is.na(metriques$ram_pct) && metriques$ram_pct >= 75)
      alertes <- c(alertes,
        paste0("RAM al ", metriques$ram_pct, "% — pot interferir amb la tasca nova"))
    if (rec$bottleneck == "gpu" && !isTRUE(metriques$gpu_disponible))
      alertes <- c(alertes,
        "Tasca GPU pero la instancia actual no te GPU operativa")
  }

  r <- structure(list(
    tasca            = tasca,
    tasca_tipus      = tipus,
    params           = list(n_mostres=n_mostres, n_cel_lules=n_cel_lules, mida_gb=mida_gb),
    bottleneck       = rec$bottleneck,
    motiu            = rec$motiu,
    instancia_rec    = rec$nom,
    vcpu_rec         = if (nrow(cat_rec) > 0) cat_rec$vcpu[1]       else NA_integer_,
    ram_gb_rec       = if (nrow(cat_rec) > 0) cat_rec$ram_gb[1]     else NA_integer_,
    gpu_rec          = if (nrow(cat_rec) > 0) cat_rec$gpu[1]        else FALSE,
    preu_rec         = if (nrow(cat_rec) > 0) cat_rec$preu_eur_h[1] else NA_real_,
    instancia_actual = tipus_actual,
    instance_id      = if (!is.null(actual)) actual$instance_id else "<ID>",
    region           = if (!is.null(actual)) actual$region      else "<REGION>",
    vcpu_actual      = if (nrow(cat_actual) > 0) cat_actual$vcpu[1]       else NA_integer_,
    ram_gb_actual    = if (nrow(cat_actual) > 0) cat_actual$ram_gb[1]     else NA_integer_,
    preu_actual      = if (nrow(cat_actual) > 0) cat_actual$preu_eur_h[1] else NA_real_,
    valoracio        = valoracio,
    cal_canviar      = !tipus_iguals,
    alertes          = alertes
  ), class = "recomanacio_ec2")

  if (!silenci) print(r)
  invisible(r)
}

#' @export
print.recomanacio_ec2 <- function(x, ...) {
  linia <- strrep("═", 58)

  params_txt <- paste(Filter(Negate(is.null), list(
    if (!is.null(x$params$n_mostres))   paste0(x$params$n_mostres,   " mostres"),
    if (!is.null(x$params$n_cel_lules)) paste0(x$params$n_cel_lules, " cel.lules"),
    if (!is.null(x$params$mida_gb))     paste0(x$params$mida_gb,     " GB")
  )), collapse = ", ")
  tasca_txt <- if (nzchar(params_txt)) paste0(x$tasca, " (", params_txt, ")") else x$tasca

  val_etiq <- switch(x$valoracio,
    adequada          = "[OK]",
    sobredimensionada = "[SOBREDIMENSIONADA]",
    insuficient       = "[INSUFICIENT]",
    "[?]"
  )

  cost_txt <- ""
  if (!is.na(x$preu_rec %||% NA) && !is.na(x$preu_actual %||% NA)) {
    diff  <- x$preu_rec - x$preu_actual
    mens  <- round(diff * 8 * 22, 0)
    signe <- if (diff >= 0) "+" else ""
    cost_txt <- sprintf("  Cost: %s%.2f EUR/h (~%s%.0f EUR/mes)", signe, diff, signe, mens)
  }

  cat(linia, "\n")
  cat(sprintf("%-20s %s\n", "Tasca:",             tasca_txt))
  cat(sprintf("%-20s %s\n", "Bottleneck previst:", x$bottleneck))
  cat(sprintf("%-20s %s\n", "Motiu:",             x$motiu))
  cat("\n")
  cat(sprintf("%-20s %s\n", "Rec. instancia:", x$instancia_rec))
  cat(sprintf("  vCPUs: %-4s RAM: %-6s GPU: %s  ~%.2f EUR/h\n",
              x$vcpu_rec, paste0(x$ram_gb_rec, "GB"),
              if (isTRUE(x$gpu_rec)) "Si" else "No",
              x$preu_rec %||% 0))
  cat("\n")
  cat(sprintf("%-20s %s  %s\n", "Instancia actual:", x$instancia_actual, val_etiq))
  if (!is.na(x$vcpu_actual %||% NA))
    cat(sprintf("  vCPUs: %-4s RAM: %-6s         ~%.2f EUR/h\n",
                x$vcpu_actual, paste0(x$ram_gb_actual, "GB"),
                x$preu_actual %||% 0))
  if (nzchar(cost_txt)) cat(cost_txt, "\n")
  cat("\n")

  if (length(x$alertes) > 0) {
    for (a in x$alertes) cat("!! ", a, "\n")
    cat("\n")
  }

  if (x$cal_canviar) {
    id  <- x$instance_id
    reg <- x$region
    cat(sprintf("aws ec2 stop-instances --instance-ids %s --region %s\n", id, reg))
    cat(sprintf("aws ec2 modify-instance-attribute --instance-id %s --instance-type %s --region %s\n",
                id, x$instancia_rec, reg))
    cat(sprintf("aws ec2 start-instances --instance-ids %s --region %s\n", id, reg))
    cat("\n")
  }
  cat(linia, "\n")
  invisible(x)
}
