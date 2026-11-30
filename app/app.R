# Shiny-app: geboortemaandeffect in Oranje-selecties (WK 1994 - WK 2026)
#
# Benodigd: install.packages(c("shiny", "ggplot2"))
# Zet dit bestand en 'oranje_selecties_1994_2026.csv' in dezelfde map
# en start de app met shiny::runApp() vanuit die map.

library(shiny)
library(ggplot2)

# ---- Data ------------------------------------------------------------------
maanden <- c("jan", "feb", "mrt", "apr", "mei", "jun",
             "jul", "aug", "sep", "okt", "nov", "dec")
maanden_lang <- c("januari", "februari", "maart", "april", "mei", "juni",
                  "juli", "augustus", "september", "oktober", "november", "december")

sel <- read.csv("oranje_selecties_1994_2026.csv", encoding = "UTF-8")
sel$geboortedatum <- as.Date(sel$geboortedatum)
sel <- sel[order(sel$jaar, sel$nr), ]
sel$maand        <- as.integer(format(sel$geboortedatum, "%m"))
sel$geboortejaar <- as.integer(format(sel$geboortedatum, "%Y"))
sel$uniek        <- !duplicated(sel$speler)  # eerste selectie van elke speler

cohorten <- list(
  "Alle spelers"           = c(-Inf, Inf),
  "Geboren t/m 1980"       = c(-Inf, 1980),
  "Geboren 1981-1988" = c(1981, 1988),
  "Geboren 1989 e.v."      = c(1989, Inf)
)

# Positie (1-12) van een geboortemaand binnen het selectiejaar dat begint in maand 'peil'
relatieve_maand <- function(maand, peil) ((maand - peil) %% 12) + 1

kwartaal_labels <- function(peil) {
  sapply(1:4, function(k) {
    m1 <- (peil - 1 + 3 * (k - 1)) %% 12 + 1
    m3 <- (m1 + 1) %% 12 + 1
    lab <- paste0(maanden[m1], "-", maanden[m3])
    if (k == 1) lab <- paste0(lab, "\n(oudsten)")
    if (k == 4) lab <- paste0(lab, "\n(jongsten)")
    lab
  })
}

maand_labels <- function(peil) {
  labs <- maanden[(peil - 1 + 0:11) %% 12 + 1]
  labs[1]  <- paste0(labs[1], "\n(oudsten)")
  labs[12] <- paste0(labs[12], "\n(jongsten)")
  labs
}

# ---- UI --------------------------------------------------------------------

ui <- fluidPage(
  titlePanel("Geboortemaandeffect in Oranje-selecties, WK 1994 - WK 2026"),
  sidebarLayout(
    sidebarPanel(
      selectInput("peil", "Peildatum: 1 ...",
                  choices = setNames(1:12, maanden_lang), selected = 1),
      helpText("De KNVB gebruikte 1 augustus tot 1999 en gebruikt sindsdien 1 januari."),
      checkboxGroupInput("cohort", "Cohort(en)",
                         choices = names(cohorten),
                         selected = c("Geboren t/m 1980", "Geboren 1989 e.v.")),
      radioButtons("eenheid", "Tel",
                   choices = c("Unieke spelers" = "uniek",
                               "Selectieplekken (spelers tellen per toernooi)" = "plekken"),
                   selected = "uniek"),
      radioButtons("niveau", "Indeling",
                   choices = c("Per kwartaal" = "kwartaal", "Per maand" = "maand"),
                   selected = "kwartaal"),
      radioButtons("schaal", "Y-as",
                   choices = c("Percentage binnen cohort" = "pct", "Aantal" = "n"),
                   selected = "pct"),
      hr(),
      helpText("Bron: definitieve selecties volgens de Wikipedia-squadlijsten.",
               "Het WK 2002 ontbreekt, omdat Oranje zich niet plaatste.")
    ),
    mainPanel(
      plotOutput("grafiek", height = "460px"),
      p(em("De stippellijn is de verwachte waarde bij een gelijke spreiding over het jaar.")),
      tableOutput("toets")
    )
  )
)

# ---- Server ----------------------------------------------------------------

server <- function(input, output, session) {

  data_basis <- reactive({
    if (input$eenheid == "uniek") sel[sel$uniek, ] else sel
  })

  telling <- reactive({
    req(length(input$cohort) > 0)
    peil  <- as.integer(input$peil)
    d     <- data_basis()
    d$rel <- relatieve_maand(d$maand, peil)

    if (input$niveau == "kwartaal") {
      d$cat <- (d$rel - 1) %/% 3 + 1
      labs  <- kwartaal_labels(peil)
    } else {
      d$cat <- d$rel
      labs  <- maand_labels(peil)
    }
    k <- length(labs)

    res <- do.call(rbind, lapply(input$cohort, function(nm) {
      grenzen <- cohorten[[nm]]
      x  <- d[d$geboortejaar >= grenzen[1] & d$geboortejaar <= grenzen[2], ]
      n  <- tabulate(x$cat, nbins = k)
      data.frame(cohort = sprintf("%s (n=%d)", nm, nrow(x)),
                 cat    = factor(labs, levels = labs),
                 n      = n,
                 pct    = if (nrow(x) > 0) 100 * n / nrow(x) else 0)
    }))
    res$cohort <- factor(res$cohort, levels = unique(res$cohort))
    attr(res, "k") <- k
    res
  })

  output$grafiek <- renderPlot({
    t <- telling()
    k <- attr(t, "k")
    y <- if (input$schaal == "pct") "pct" else "n"
    p <- ggplot(t, aes(x = cat, y = .data[[y]], fill = cohort)) +
      geom_col(position = position_dodge(width = 0.8), width = 0.75) +
      labs(x = NULL,
           y = if (y == "pct") "% van spelers binnen cohort" else "Aantal",
           fill = NULL,
           title = sprintf("Peildatum 1 %s, %s", maanden_lang[as.integer(input$peil)],
                           if (input$eenheid == "uniek") "unieke spelers" else "selectieplekken")) +
      theme_minimal(base_size = 14) +
      theme(legend.position = "bottom", panel.grid.major.x = element_blank())
    if (y == "pct") p <- p + geom_hline(yintercept = 100 / k, linetype = "dashed")
    p
  })

  output$toets <- renderTable({
    t <- telling()
    do.call(rbind, lapply(split(t, t$cohort, drop = TRUE), function(x) {
      p <- if (sum(x$n) > 0) suppressWarnings(chisq.test(x$n)$p.value) else NA
      data.frame(Cohort = x$cohort[1],
                 Oudste = sprintf("%.0f%%", x$pct[1]),
                 Jongste = sprintf("%.0f%%", x$pct[nrow(x)]),
                 `p (chi-kwadraat, gelijke spreiding)` = sprintf("%.3f", p),
                 check.names = FALSE)
    }))
  }, caption = "Aandeel in de oudste en jongste categorie, met een toets tegen een gelijke spreiding")
}

shinyApp(ui, server)
