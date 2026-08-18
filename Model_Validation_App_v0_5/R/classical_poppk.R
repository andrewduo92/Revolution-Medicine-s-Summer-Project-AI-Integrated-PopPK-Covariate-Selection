# ============================================================
# Model Validation App v0.5
# Classical PopPK
#
# Protected integration shell.
#
# Stage 01 backend will be connected only after the UI shell
# passes app navigation testing.
# ============================================================


classical_poppk_ui <- function(id) {

  ns <- shiny::NS(id)

  shiny::tagList(

    shiny::div(
      class = "section-card",

      shiny::h3(
        "2 Classical PopPK"
      ),

      shiny::p(
        paste(
          "Classical population PK modeling using the",
          "validated oral two-compartment nlmixr2 workflow."
        )
      ),

      shiny::div(
        class = "workflow-steps",

        shiny::span(
          class = "step active",
          "01 Base Model"
        ),

        shiny::span(
          class = "step",
          "02 IIV / RUV / FOCEI"
        ),

        shiny::span(
          class = "step",
          "03 Parameter Uncertainty"
        ),

        shiny::span(
          class = "step",
          "04 GOF"
        ),

        shiny::span(
          class = "step",
          "05 ETA / Shrinkage"
        ),

        shiny::span(
          class = "step",
          "06 VPC"
        ),

        shiny::span(
          class = "step",
          "07 Bootstrap"
        ),

        shiny::span(
          class = "step",
          "08 NPDE"
        ),

        shiny::span(
          class = "step",
          "09 SCM"
        ),

        shiny::span(
          class = "step",
          "10 Qualification / ETA Export"
        )
      )
    ),


    shiny::tabsetPanel(
      id = ns("classical_stage_tabs"),

      selected = "01 Base Model",


      shiny::tabPanel(
        "01 Base Model",

        shiny::br(),

        shiny::div(
          class = "section-card",

          shiny::h4(
            "01 Base Model"
          ),

          shiny::p(
            paste(
              "This stage will connect the active cohort",
              "and saved Model Setup to the validated",
              "oral two-compartment nlmixr2 FOCEI backend."
            )
          ),

          shiny::hr(),

          shiny::h5(
            "Protected integration status"
          ),

          shiny::p(
            "UI shell installed."
          ),

          shiny::p(
            class = "subtle",
            paste(
              "No model execution is enabled in this",
              "checkpoint. The backend will be connected",
              "after navigation is verified."
            )
          )
        )
      ),


      shiny::tabPanel(
        "02 IIV / RUV / FOCEI",

        shiny::br(),

        shiny::div(
          class = "section-card",

          shiny::h4(
            "02 IIV / RUV / FOCEI"
          ),

          shiny::p(
            paste(
              "Candidate variability and residual-error",
              "model comparison will be integrated after",
              "Stage 01 is validated."
            )
          )
        )
      ),


      shiny::tabPanel(
        "03 Parameter Uncertainty",

        shiny::br(),

        shiny::div(
          class = "section-card",

          shiny::h4(
            "03 Parameter Uncertainty"
          ),

          shiny::p(
            "Validated backend integration pending."
          )
        )
      ),


      shiny::tabPanel(
        "04 GOF",

        shiny::br(),

        shiny::div(
          class = "section-card",

          shiny::h4(
            "04 Goodness of Fit"
          ),

          shiny::p(
            "Validated backend integration pending."
          )
        )
      ),


      shiny::tabPanel(
        "05 ETA / Shrinkage",

        shiny::br(),

        shiny::div(
          class = "section-card",

          shiny::h4(
            "05 ETA / Shrinkage"
          ),

          shiny::p(
            "Validated backend integration pending."
          )
        )
      ),


      shiny::tabPanel(
        "06 VPC",

        shiny::br(),

        shiny::div(
          class = "section-card",

          shiny::h4("06 VPC"),

          shiny::p(
            "Validated backend integration pending."
          )
        )
      ),


      shiny::tabPanel(
        "07 Bootstrap",

        shiny::br(),

        shiny::div(
          class = "section-card",

          shiny::h4(
            "07 Bootstrap"
          ),

          shiny::p(
            "Validated backend integration pending."
          )
        )
      ),


      shiny::tabPanel(
        "08 NPDE",

        shiny::br(),

        shiny::div(
          class = "section-card",

          shiny::h4("08 NPDE"),

          shiny::p(
            "Validated backend integration pending."
          )
        )
      ),


      shiny::tabPanel(
        "09 SCM",

        shiny::br(),

        shiny::div(
          class = "section-card",

          shiny::h4("09 SCM"),

          shiny::p(
            "Validated backend integration pending."
          )
        )
      ),


      shiny::tabPanel(
        "10 Qualification / ETA Export",

        shiny::br(),

        shiny::div(
          class = "section-card",

          shiny::h4(
            "10 Qualification / ETA Export"
          ),

          shiny::p(
            "Validated backend integration pending."
          )
        )
      )
    )
  )
}


classical_poppk_server <- function(id) {

  shiny::moduleServer(
    id,
    function(
      input,
      output,
      session
    ) {

      # Protected shell only.
      # Stage-specific backend logic is added incrementally.
    }
  )
}
