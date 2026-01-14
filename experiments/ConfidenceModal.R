show_confidence_modal <- function(ns) {
  showModal(
    modalDialog(
      title = "Decision Confidence",
      p("How confident are you in this decision?"),
      sliderInput(
        ns("confidence"),
        NULL,
        min = 0, max = 5, value = 3, step = 1,
        ticks = FALSE
      ),
      helpText("0 = Not confident at all • 5 = Very confident"),
      footer = actionButton(ns("confirm_confidence"), "Confirm"),
      easyClose = FALSE
    )
  )
}
