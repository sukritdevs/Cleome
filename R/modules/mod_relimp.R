
    output$gate_msg <- renderUI({
      if (is.null(rv$data))
        div(class = "alert alert-info", icon("info-circle"),
            " Import data in Import first.")
    })

    fit_result  <- reactiveVal(NULL)
    fit_error   <- reactiveVal(NULL)
    fit_running <- reactiveVal(FALSE)
