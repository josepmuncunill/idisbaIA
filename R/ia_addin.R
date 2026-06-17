#' Addin RStudio per consultar la IA IDISBA
#'
#' Obre un panell interactiu per enviar consultes al model de IA.
#' Si hi ha text seleccionat a l'editor, s'usa com a prompt inicial.
#' En mode conversa, el model recorda els missatges anteriors de la sessió.
#'
#' @export
ia_addin <- function() {

  seleccio <- tryCatch(
    paste(rstudioapi::selectionGet()$value, collapse = "\n"),
    error = function(e) ""
  )

  models  <- .ia_models_taula()
  choices_models <- stats::setNames(
    models$alias,
    paste0(models$alias, " — ", models$velocitat)
  )

  choices_prompts <- c(
    "Cap (genèric)" = "",
    stats::setNames(names(.IA_PROMPTS), names(.IA_PROMPTS))
  )

  # Mesos disponibles: mes actual i els 5 anteriors
  mesos <- format(seq(Sys.Date(), by = "-1 month", length.out = 6), "%Y-%m")

  ui <- shiny::fluidPage(
    shiny::titlePanel("IA IDISBA"),
    shiny::tabsetPanel(
      id = "tabs",

      # ── Pestanya Consulta ─────────────────────────────────────────────────
      shiny::tabPanel("Consulta",
        shiny::br(),
        shiny::fluidRow(
          shiny::column(4,
            shiny::selectInput("model", "Model:", choices = choices_models,
                               selected = "sonnet", width = "100%")
          ),
          shiny::column(3,
            shiny::selectInput("system_prompt", "Prompt especialitzat:",
                               choices = choices_prompts, selected = "",
                               width = "100%")
          ),
          shiny::column(2,
            shiny::numericInput("max_tokens", "Tokens:",
                                value = 1000, min = 100, max = 4000,
                                step = 100, width = "100%")
          ),
          shiny::column(3,
            shiny::div(style = "margin-top:25px;",
              shiny::checkboxInput("mode_conversa", "Mode conversa", value = FALSE)
            )
          )
        ),
        shiny::textAreaInput("prompt", "Consulta:",
          value       = seleccio,
          placeholder = "Escriu la teva consulta...",
          rows        = 4,
          width       = "100%"
        ),
        shiny::fluidRow(
          shiny::column(3,
            shiny::actionButton("enviar", "Enviar",
                                class = "btn-primary btn-sm")
          ),
          shiny::column(3,
            shiny::conditionalPanel(
              condition = "input.mode_conversa == true",
              shiny::actionButton("nova_conversa", "Nova conversa",
                                  class = "btn-warning btn-sm")
            )
          ),
          shiny::column(3,
            shiny::conditionalPanel(
              condition = "input.mode_conversa == false",
              shiny::actionButton("inserir", "Inserir a l'editor",
                                  class = "btn-default btn-sm")
            )
          ),
          shiny::column(3,
            shiny::textOutput("estat")
          )
        ),
        shiny::uiOutput("tokens_ui"),
        shiny::hr(),
        shiny::conditionalPanel(
          condition = "input.mode_conversa == true",
          shiny::div(
            style = "height:350px; overflow-y:auto; background:#f8f9fa;
                     border:1px solid #dee2e6; border-radius:4px; padding:10px;",
            shiny::uiOutput("historial_ui")
          )
        ),
        shiny::conditionalPanel(
          condition = "input.mode_conversa == false",
          shiny::verbatimTextOutput("resposta")
        )
      ),

      # ── Pestanya Costos ───────────────────────────────────────────────────
      shiny::tabPanel("Costos",
        shiny::br(),
        shiny::fluidRow(
          shiny::column(3,
            shiny::selectInput("mes_cost", "Mes:",
                               choices = mesos, selected = mesos[1],
                               width = "100%")
          ),
          shiny::column(2,
            shiny::div(style = "margin-top:25px;",
              shiny::actionButton("actualitzar_cost", "Actualitzar",
                                  class = "btn-primary btn-sm")
            )
          ),
          shiny::column(7,
            shiny::div(style = "margin-top:28px; font-size:0.85em; color:#6c757d;",
              shiny::textOutput("estat_cost")
            )
          )
        ),
        shiny::hr(),
        shiny::fluidRow(
          # Factura AWS
          shiny::column(5,
            shiny::h5("Factura AWS (cost real per model)"),
            shiny::tableOutput("taula_aws")
          ),
          # Desglos per usuari
          shiny::column(7,
            shiny::h5("Desglos per usuari"),
            shiny::tableOutput("taula_usuaris")
          )
        ),
        shiny::hr(),
        shiny::div(
          style = "font-size:0.80em; color:#6c757d;",
          "Est. $ = estimació per preus oficials · Real $ = proporció del cost real AWS"
        )
      )
    )
  )

  server <- function(input, output, session) {

    # ── Estat consulta ──────────────────────────────────────────────────────
    resposta_text   <- shiny::reactiveVal("")
    historial_local <- shiny::reactiveVal(.ia_sessio$missatges)
    tokens_local    <- shiny::reactiveVal(list(input = 0L, output = 0L))

    output$estat <- shiny::renderText({ "" })

    shiny::observeEvent(input$enviar, {
      prompt <- trimws(input$prompt)
      if (nchar(prompt) == 0) return()

      output$estat <- shiny::renderText({ "Consultant la IA..." })
      shiny::updateTextAreaInput(session, "prompt", value = "")

      tryCatch({
        sp <- if (nchar(input$system_prompt) > 0) input$system_prompt else NULL

        if (input$mode_conversa) {
          text <- ia_chat(prompt = prompt, model = input$model,
                          max_tokens = as.integer(input$max_tokens),
                          system_prompt = sp)
          historial_local(.ia_sessio$missatges)
          tokens_local(list(input  = .ia_sessio$tokens_input,
                            output = .ia_sessio$tokens_output))
        } else {
          text <- ia(prompt = prompt, model = input$model,
                     max_tokens = as.integer(input$max_tokens),
                     system_prompt = sp)
          tokens_local(list(input  = .ia_sessio$tokens_input,
                            output = .ia_sessio$tokens_output))
        }
        resposta_text(text)
      }, error = function(e) {
        resposta_text(paste("Error:", conditionMessage(e)))
      })

      output$estat <- shiny::renderText({ "" })
    })

    shiny::observe({
      n <- length(historial_local()) %/% 2
      label <- if (n == 0) "Nova conversa"
               else sprintf("Nova conversa (%d missatges)", n)
      shiny::updateActionButton(session, "nova_conversa", label = label)
    })

    shiny::observeEvent(input$nova_conversa, {
      ia_chat_nou()
      historial_local(list())
      tokens_local(list(input = 0L, output = 0L))
      resposta_text("")
    })

    output$tokens_ui <- shiny::renderUI({
      tk <- tokens_local()
      if (tk$input == 0 && tk$output == 0) return(NULL)
      shiny::div(
        style = "font-size:0.82em; color:#6c757d; margin-top:4px;",
        sprintf("Tokens — entrada: %s · sortida: %s · total: %s",
          formatC(tk$input,             format = "d", big.mark = "."),
          formatC(tk$output,            format = "d", big.mark = "."),
          formatC(tk$input + tk$output, format = "d", big.mark = "."))
      )
    })

    output$resposta <- shiny::renderText({ resposta_text() })

    output$historial_ui <- shiny::renderUI({
      msgs <- historial_local()
      if (length(msgs) == 0) {
        return(shiny::p(shiny::em("Comença escrivint una consulta..."),
                        style = "color:#6c757d;"))
      }
      blocs <- lapply(msgs, function(m) {
        if (m$role == "user") {
          shiny::div(style = "margin-bottom:8px;",
            shiny::strong("Tu: ", style = "color:#0d6efd;"),
            shiny::span(m$content))
        } else {
          shiny::div(
            style = "margin-bottom:14px; padding-left:10px;
                     border-left:3px solid #198754;",
            shiny::strong("IA: ", style = "color:#198754;"),
            shiny::span(m$content, style = "white-space:pre-wrap;"))
        }
      })
      do.call(shiny::tagList, blocs)
    })

    shiny::observeEvent(input$inserir, {
      text <- resposta_text()
      if (nchar(text) > 0)
        tryCatch(rstudioapi::insertText(text), error = function(e) NULL)
    })

    # ── Pestanya Costos ─────────────────────────────────────────────────────
    dades_cost <- shiny::reactiveVal(NULL)

    # Carregar en obrir la pestanya o en clicar Actualitzar
    shiny::observeEvent(
      list(input$tabs, input$actualitzar_cost),
      {
        if (input$tabs != "Costos") return()
        output$estat_cost <- shiny::renderText({ "Carregant dades..." })

        tryCatch({
          mes <- input$mes_cost
          aws <- ia_cost_aws(mes)
          log <- ia_cost_log(mes = mes)

          dades_cost(list(aws = aws, log = log, mes = mes))
          output$estat_cost <- shiny::renderText({
            sprintf("Actualitzat: %s", format(Sys.time(), "%H:%M:%S"))
          })
        }, error = function(e) {
          output$estat_cost <- shiny::renderText({
            paste("Error:", conditionMessage(e))
          })
        })
      },
      ignoreInit = FALSE
    )

    output$taula_aws <- shiny::renderTable({
      d <- dades_cost()
      if (is.null(d) || is.null(d$aws) || nrow(d$aws) == 0)
        return(data.frame(Info = "Sense dades AWS"))

      aws <- d$aws
      aws$Model <- gsub(" \\(Amazon Bedrock Edition\\)", "", aws$servei)
      total <- data.frame(Model = "TOTAL", cost_aws = sum(aws$cost_aws),
                          stringsAsFactors = FALSE)
      res <- rbind(aws[, c("Model", "cost_aws")], total)
      names(res) <- c("Model", "Cost $")
      res
    }, digits = 4, striped = TRUE, hover = TRUE, bordered = TRUE)

    output$taula_usuaris <- shiny::renderTable({
      d <- dades_cost()
      if (is.null(d) || is.null(d$log) || nrow(d$log) == 0)
        return(data.frame(Info = "Sense dades de log"))

      log <- d$log
      aws <- d$aws

      log$prop <- ave(log$cost_usd, log$model_pattern,
                      FUN = function(x) x / sum(x))

      if (!is.null(aws) && nrow(aws) > 0) {
        log <- merge(log, aws[, c("model_pattern", "cost_aws")],
                     by = "model_pattern", all.x = TRUE)
        log$cost_real <- round(log$cost_aws * log$prop, 4)
      } else {
        log$cost_real <- NA_real_
      }

      log <- log[order(-log$cost_usd), ]
      res <- log[, c("usuari", "model_pattern", "n_consultes", "cost_usd", "cost_real")]
      names(res) <- c("Usuari", "Model", "N", "Est. $", "Real $")

      total <- data.frame(
        Usuari = "TOTAL", Model = "",
        N      = sum(res$N),
        `Est. $` = round(sum(res$`Est. $`), 4),
        `Real $` = round(sum(res$`Real $`, na.rm = TRUE), 4),
        check.names = FALSE
      )
      rbind(res, total)
    }, digits = 4, striped = TRUE, hover = TRUE, bordered = TRUE)

  }

  shiny::runApp(
    shiny::shinyApp(ui, server),
    launch.browser = rstudioapi::viewer
  )
}
