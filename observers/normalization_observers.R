uploaded_data_is_normalized <- function() {
  isTRUE(attr(objects$uploaded_omicsData, "data_info")$norm_info$is_normalized)
}

# show batch-correction plots only when batch correction has been applied
observeEvent(c(
  input$top_page,
  attributes(objects$omicsData)$data_info$batch_info$is_bc,
  attributes(objects$omicsData_2)$data_info$batch_info$is_bc
), {
  has_batch_correction <- isTRUE(attributes(objects$omicsData)$data_info$batch_info$is_bc) ||
    isTRUE(attributes(objects$omicsData_2)$data_info$batch_info$is_bc)
  toggle(selector = 'div[value="batchdata_mainpanel"]', condition = has_batch_correction)
}, ignoreInit = FALSE)

# toggle display of spans panel if they are in pep/pro land and have chosen to use spans
observeEvent(c(input$top_page, input$spans_or_manual, input$batch_correction_id), {
  req(input$top_page == "normalization_tab" && !is.null(objects$omicsData))
  #browser()

  uploaded_is_normalized <- uploaded_data_is_normalized()
  toggle("normalization_sidebar", condition = !uploaded_is_normalized)
  revals$warnings_normalize$already_normalized <- if (uploaded_is_normalized) {
    messageBox(type = "info", "The uploaded data was marked as already normalized. Further normalization is disabled.")
  } else {
    NULL
  }
  if (uploaded_is_normalized) return()

  is_peppro <- inherits(objects$omicsData, c("pepData", "proData"))
  spans_allowed <- !identical(input$batch_correction_id, "EigenMS")
  using_spans <- input$spans_or_manual == "spans" & is_peppro & spans_allowed

  # show appropriate buttons/panels depending on whether spans is being (or can be) used
  toggle("spans_or_manual", anim = T, condition = is_peppro && spans_allowed)
  toggleState("spans_or_manual", condition = is_peppro && spans_allowed)
  toggle(selector = 'div[value="use_spans"]', condition = using_spans)
  toggle("inspect_norm_tooltip", condition = !using_spans)
  toggle("use_selected_spans", condition = using_spans)
  toggle("apply_normalization_tooltip", condition = using_spans)
  
  if(get_data_norm(objects$omicsData)){
    updateButton(session,"apply_normalization_tooltip", label = "Update normalization")
  } else {
    updateButton(session,"apply_normalization_tooltip", label = "Apply normalization")
  }

  if (using_spans) {
    updateCollapse(session, "spans_submenu", open = "use_spans")
  } else {
    updateCollapse(session, "spans_submenu", open = "choose_params")
  }
  #
})

# open dialog which allows user to specify spans parameters
observeEvent(input$spans_params, {
  los <- if (length(revals$spans_params[["los"]]) > 0) paste(revals$spans_params[["los"]], collapse = ";") else "0.05;0.1;0.2;0.3"
  ppp <- if (length(revals$spans_params[["ppp"]]) > 0) paste(revals$spans_params[["ppp"]], collapse = ";") else "0.1;0.25;0.50;0.75"
  rip <- if (length(revals$spans_params[["rip"]]) > 0) paste(revals$spans_params[["rip"]], collapse = ";") else "0.1;0.15;0.2;0.25"

  # create inputs which are disabled if the corresponding subset function is not selected in the sidebar
  cond_los <- "los" %in% input$spans_which_subset_fn
  cond_ppp_rip <- "ppp_rip" %in% input$spans_which_subset_fn
  cond_ppp <- ("ppp" %in% input$spans_which_subset_fn) & cond_ppp_rip
  cond_rip <- ("rip" %in% input$spans_which_subset_fn) & cond_ppp_rip

  tag_los <- if (cond_los) textInput("spans_los", "Top order statistics Percentage (los)", value = los) else div(class = "grey_text", disabled(textInput("spans_los", "Top order statistics Percentage (los)", value = los)))
  tag_ppp <- if (cond_ppp) textInput("spans_ppp", "Percentage present (ppp)", value = ppp) else div(class = "grey_text", disabled(textInput("spans_ppp", "Percentage present (ppp)", value = ppp)))
  tag_rip <- if (cond_rip) textInput("spans_rip", "Rank invariance p-value (rip)", value = rip) else div(class = "grey_text", disabled(textInput("spans_rip", "Rank invariance p-value (rip)", value = rip)))
  tag_ppp_rip <- if (cond_ppp_rip) uiOutput("spans_ppp_rip") else div(class = "grey_text", uiOutput("spans_ppp_rip"))

  showModal(
    modalDialog(
      tagList(
        tag_los,
        tag_ppp,
        tag_rip,
        tag_ppp_rip
      ),
      size = "l"
    )
  )
})

# dynamically render ppp_rip values
output$spans_ppp_rip <- renderUI({
  ppp_rip_text <- sprintf(
    "<b>ppp_rip values (based off element-wise combination of ppp and rip):<b/><br>%s",
    revals$spans_params[["ppp_rip"]] %>% lapply(function(el) {
      sprintf("(%s, %s)", el[1], el[2])
    }) %>% paste(collapse = " | ")
  )
  HTML(ppp_rip_text)
})

# assemble spans parameter list
observe({
  if (any(is.null(input$spans_los), is.null(input$spans_ppp), is.null(input$spans_rip))) {
    revals$spans_params <- NULL
    return(NULL)
  }

  los <- strsplit(input$spans_los, ";")[[1]] %>% as.numeric()
  ppp <- strsplit(input$spans_ppp, ";")[[1]] %>% as.numeric()
  rip <- strsplit(input$spans_rip, ";")[[1]] %>% as.numeric()

  # ppp_rip will be the sequential pairs from ppp and rip.  If one is longer, the 'extra elements will not be combined'
  inds <- seq_len(min(length(ppp), length(rip)))
  ppp_rip <- lapply(inds, function(i) c(ppp[i], rip[i])) %>% purrr::map(as.numeric)

  params <- list("los" = los, "ppp" = ppp, "rip" = rip, "ppp_rip" = ppp_rip)
  params <- params[intersect(input$spans_which_subset_fn, c("los", "ppp", "rip", "ppp_rip"))]

  isolate(revals$spans_params <- params)
})

# warn of bad or empty parameters
observe({
  req(input$top_page == "normalization_tab")
  isolate(revals$warnings_normalize$empty_params <<- NULL)
  isolate(revals$warnings_normalize$bad_params <<- NULL)

  subset_fn <- intersect(c("los", "ppp", "rip", "ppp_rip"), input$spans_which_subset_fn)

  if (!is.null(revals$spans_params)) {
    has_elements <- sapply(subset_fn, function(el) {
      length(revals$spans_params[[el]]) > 0
    })

    are_valid <- sapply(subset_fn, function(el) {
      revals$spans_params[[el]] %>%
        unlist() %>%
        sapply(function(x) {
          isTRUE(x >= 0 & x <= 1)
        }) %>%
        {
          length(.) > 0 & all(.)
        }
    })

    if (sum(!has_elements) > 0) {
      warn_empty <- sprintf("The following subset functions did not have parameters specified:  %s", paste(subset_fn[which(!has_elements)], collapse = ", "))
      isolate(revals$warnings_normalize$empty_params <<- sprintf("<p style = 'color:red'>%s</p>", warn_empty))
    }

    if (sum(!are_valid) > 0) {
      warn_invalid_params <- sprintf("The following elements had invalid parameters specified:  %s", paste0(subset_fn[which(!are_valid)], collapse = ", "))
      isolate(revals$warnings_normalize$bad_params <<- sprintf("<p style = 'color:red'>%s</p>", warn_invalid_params))
    }
  }
})

# when spans is done, lead the user to the next collapse panel and show the plot/table
observeEvent(objects$spans_res, {
  updateCollapse(session, "spans_submenu", open = "choose_params", close = "use_spans")
  updateCollapse(session, "normalization_mainpanel", open = "spans_mainpanel")
})

# perform spans procedure.
# If params are not specified, revals$spans_params will be null and spans_procedure will run with default values.
observeEvent(input$execute_spans, {
  req(inherits(objects$omicsData, c("pepData", "proData")))
  req(!uploaded_data_is_normalized())
  req(!identical(input$batch_correction_id, "EigenMS"))

  revals$warnings_normalize$bad_spans <- NULL

  shinyjs::show("spans_busy", anim = T)
  shinyjs::disable("execute_spans")
  on.exit({
    shinyjs::enable("execute_spans")
    shinyjs::hide("spans_busy", anim = T)
  })

  objects$spans_res <- tryCatch(
    {
      spans_procedure(objects$omicsData, subset_fn = input$spans_which_subset_fn, norm_fn = input$spans_which_norm_fn, params = revals$spans_params)
    },
    error = function(e) {
      msg <- paste0("Something went wrong computing spans.  <br> System error:  ", e)
      message(msg)
      revals$warnings_normalize$bad_spans <<- messageBox(type = "error", msg)
      NULL
    }
  )
})


# disable or enable 'use_selected_spans' if a table row is selected
observeEvent(c(input$spans_table_rows_selected, objects$spans_res), {
  cond <- all(!is.null(objects$spans_res), length(input$spans_table_rows_selected) > 0)

  toggleState("use_selected_spans", condition = cond)
})

# update the parameter selections with those of the selected row
observeEvent(input$use_selected_spans, {
  ### updating tons of inputs
  req(!is.null(objects$spans_res) && input$use_selected_spans > 0)

  ind <- input$spans_table_rows_selected
  row <- objects$spans_res[ind, ]

  subset_fn <- row$subset_method
  norm_fn <- row$normalization_method
  params <- strsplit(row$parameters, ";")[[1]]

  updatePickerInput(session, "subset_fn", selected = subset_fn)
  updatePickerInput(session, "norm_fn", selected = norm_fn)

  if (subset_fn == "los") {
    updateNumericInput(session, "los", value = as.numeric(params))
  }
  else if (subset_fn == "ppp") {
    updateNumericInput(session, "ppp", value = as.numeric(params))
  }
  else if (subset_fn == "rip") {
    updateNumericInput(session, "rip", value = as.numeric(params))
  }
  else if (subset_fn == "ppp_rip") {
    updateNumericInput(session, "ppp", value = as.numeric(params[1]))
    updateNumericInput(session, "rip", value = as.numeric(params[1]))
  }
})

# disable non-relevant inputs depending on the subset function used
observeEvent(input$subset_fn, {
  param_ids <- c("los", "ppp", "rip")

  choices <- list(
    "los" = "los",
    "ppp" = "ppp",
    "rip" = "rip",
    "ppp_rip" = c("ppp", "rip"),
    "all" = "__NONE__",
    "complete" = "__NONE__"
  )

  # Toggle axes and coloring options depending on plot type
  lapply(param_ids, function(inputid) {
    toggleState(inputid, condition = inputid %in% choices[[input$subset_fn]])
    toggleCssClass(class = "grey_text", condition = !(inputid %in% choices[[input$subset_fn]]), selector = sprintf("label[for='%s']", inputid))
  })
})



# apply normalize_global with current params to objects$omicsData
observeEvent(c(input$apply_normalization, input$apply_normalization_modal), {
  req(input$top_page == "normalization_tab", any(c(input$apply_normalization, input$apply_normalization_modal) > 0))
  req(!uploaded_data_is_normalized())
  ####
  removeModal()

  show("ok_normalization")
  
  tryCatch(
    {
      # construct parameters
      if (input$subset_fn %in% c("all", "complete")) {
        params <- NULL
      }
      else if (input$subset_fn == "los") {
        params <- list(los = input$los)
      }
      else if (input$subset_fn == "ppp") {
        params <- list(ppp = input$ppp)
      }
      else if (input$subset_fn == "rip") {
        params <- list(rip = input$rip)
      }
      else if (input$subset_fn == "ppp_rip") {
        params <- list(ppp_rip = list(ppp = input$ppp, rip = input$rip))
      }
      
      # __SHINYTEST__
      if(isTRUE(getOption("shiny.testmode"))) {
        .omicsData_prenorm <- objects$omicsData
        exportTestValues(
          omicsData_prenorm = .omicsData_prenorm 
        ) 
      }
      
      .tmp_obj <- normalize_global(objects$omicsData,
        subset_fn = input$subset_fn,
        norm_fn = input$norm_fn,
        backtransform = as.logical(input$backtransform),
        params = params,
        apply_norm = TRUE
      )
      
      if (!is.null(objects$omicsData_2)) {
        .tmp_obj_2 <- normalize_global(objects$omicsData_2,
          subset_fn = input$subset_fn,
          norm_fn = input$norm_fn,
          backtransform = as.logical(input$backtransform),
          params = params,
          apply_norm = TRUE
        )
        
        # set the fdata_cnames to be the same to allow combination
        sample_idx = match(colnames(dplyr::select(.tmp_obj_2$e_data, -one_of(get_edata_cname(.tmp_obj_2)))), .tmp_obj_2$f_data[,get_fdata_cname(.tmp_obj_2)])
        colnames(.tmp_obj_2$e_data)[-which(colnames(.tmp_obj_2$e_data) == get_edata_cname(.tmp_obj_2))] <- .tmp_obj_2$f_data[sample_idx, get_fdata_cname(.tmp_obj)]
        
        group_sample_idx = match(
          attr(.tmp_obj_2, "group_DF")[,get_fdata_cname(.tmp_obj_2)], 
          .tmp_obj_2$f_data[,get_fdata_cname(.tmp_obj_2)]
        )
        attr(.tmp_obj_2, "group_DF")[,get_fdata_cname(.tmp_obj_2)] <- .tmp_obj_2$f_data[group_sample_idx, get_fdata_cname(.tmp_obj)]
        attr(.tmp_obj_2, "cnames")$fdata_cname <- colnames(attr(.tmp_obj_2, "group_DF"))[1] <- get_fdata_cname(.tmp_obj)
        
        .tmp_obj <- pmartR::combine_omicsData(
          .tmp_obj,
          .tmp_obj_2,
          retain_groups = TRUE,
          retain_filters = TRUE
        )
        attributes(.tmp_obj)[['data_info']][['is_combined']] <- TRUE
        
        objects$omicsData_2 <- .tmp_obj_2
      }
      
      # __SHINYTEST__
      exportTestValues(
        omicsData_norm = .tmp_obj
      )
      
      objects$omicsData <- .tmp_obj
      
      updateCollapse(session, "normalization_sidebar", close = "normalize_global_sidebar")
      
      # success modal if all is well
      showModal(
        modalDialog(
          {
            fluidRow(
              column(10,
                align = "center", offset = 1,
                tags$h4(sprintf(
                  "Your data has been normalized using subset function: (%s) with parameters: (%s) and normalization function: (%s)",
                  input$subset_fn, paste(unlist(ifelse(is.null(params), "None", params)), collapse = " | "), input$norm_fn
                )),
                hr(),
                uiOutput("normalization_dismiss_UI"),
                #actionButton("normalization_dismiss", "Review results", width = "75%"),
                uiOutput("goto_stats")
                )
            )
          },
          footer = NULL
        )
      )
      # be nice and open the plot panel for them
      updateCollapse(session, "normalization_mainpanel", open = "normdata_mainpanel")
      
      enable("reset_normalization")
    },
    error = function(e) {
      msg <- paste0("Something went wrong normalizing your data.  <br> System error:  ", e)
      message(msg)
      revals$warnings_normalize$bad_norm_obj1 <<- messageBox(type = "error", msg)
    }
  )
})

# reset normalization; really only needed where no normalization desired
observeEvent(input$reset_normalization, {
  disable("reset_normalization")
  ## If not using reference normalized isobaric, make sure to render as pepdata
  makeobject(use_iso = (inherits(objects$omicsData, "isobaricpepData") && 
                          !is.null(get_isobaric_norm(objects$omicsData))))
  refnorm()
  makegroup()
  apply_filt()
  
  hide("ok_normalization")
  updateCollapse(session, "normalization_sidebar", open = "normalize_global_sidebar")
})

# dismiss and move to next tabs
observeEvent(input$normalization_dismiss, removeModal())
observeEvent(input$batch_dismiss, removeModal())
observeEvent(input$goto_statistics, {
  updateTabsetPanel(session, "top_page", selected = "statistics_tab")
  removeModal()
})
observeEvent(input$goto_pepstats, {
  updateTabsetPanel(session, "top_page", selected = "peptide_statistics_tab")
  removeModal()
})

# get a p_value for the KW test on the normalization parameters chosen (taken from spans_procedure)
# make various plots summarizing the proposed normalization method
observeEvent(input$inspect_norm, {
  req(!is.null(objects$omicsData))
  req(!uploaded_data_is_normalized())

  # disable button while working...
  disable("inspect_norm")
  show("analyze_batch_busy")
  on.exit({
    enable("inspect_norm")
    hide("analyze_batch_busy")
  })
  
  # initialize parameters
  params <- switch(
    input$subset_fn,
     all = NULL,
     complete = NULL,
     los = list(los = input$los),
     ppp = list(ppp = input$ppp),
     rip = list(rip = input$rip),
     ppp_rip = list(ppp_rip = list(ppp = input$ppp, rip = input$rip))
    )

  # clear warnings
  revals$warnings_normalize$bad_inspection_obj1 <- revals$warnings_normalize$bad_inspection_obj2 <- NULL
  
  # inspect_norm() returns a 4 element list of p_location, p_scale, loc_boxplot, scale_boxplot, norm_modal_ba_plots
  res_1 <- tryCatch(
    {
      inspect_norm(objects$omicsData, subset_fn = input$subset_fn, 
                   norm_fn = input$norm_fn, params = params, backtransform = input$backtransform == "TRUE")
    },
    error = function(e) {
      msg <- paste0("Something went wrong inspecting your omicsData object.  <br> System error:  ", e)
      message(msg)
      revals$warnings_normalize$bad_inspection_obj1 <<- messageBox(type = "error", msg)
      NULL
    }
  )

  if (!is.null(objects$omicsData_2)) {
    res_2 <- tryCatch(
      {
        inspect_norm(objects$omicsData_2, subset_fn = input$subset_fn, norm_fn = input$norm_fn, params = params, backtransform = input$backtransform == "TRUE")
      },
      error = function(e) {
        msg <- paste0("Something went wrong inspecting your second omicsData object.  <br> System error:  ", e)
        message(msg)
        revals$warnings_normalize$bad_inspection_obj2 <<- messageBox(type = "error", msg)
        NULL
      }
    )

    extra_text <- sprintf(" (%s)", omic_1_name())
  
    n_features_msg_2 <- tags$b(tags$h4(paste0(
      "Number of features used in normalization calculations: ",
      res_2$n_features,  " (", round(res_2$prop_features) *100, "%)"
    )))

    location_msg_2 <-
      tags$b(tags$h4(
        sprintf(
          "P-value from Kruskal-Wallis test on location parameters (%s):  %s",
          omic_2_name(),
          round(res_2$p_location, 3)
        )
      ))
    scale_msg_2 <-
      if (!is.null(res_2$p_scale))
        tags$b(tags$h4(
          sprintf(
            "P-value from Kruskal-Wallis test on scale parameters (%s):  %s",
            omic_2_name(),
            round(res_2$p_scale, 3)
          )
        ))
    else
      NULL
  }
  else {
    location_msg_2 <- scale_msg_2 <- n_features_msg_2 <- NULL
    res_2 <- NULL
    extra_text <- ""
  }

  if (!is.null(res_1)) {
    
    # store plots
    plots$loc_boxplot <- res_1$loc_boxplot
    plots$scale_boxplot <- res_1$scale_boxplot
    plots$loc_boxplot_2 <- res_2$loc_boxplot
    plots$scale_boxplot_2 <- res_2$scale_boxplot
    plots$norm_modal_ba_plots <- res_1$norm_modal_ba_plots
    plots$norm_modal_ba_plots_2 <- res_2$norm_modal_ba_plots

    # tags displaying p-values and n_features
    location_msg <- tags$b(tags$h4(sprintf("P-value from Kruskal-Wallis test on location parameters%s:  %s", extra_text, round(res_1$p_location, 3))))
    scale_msg <- if (!is.null(res_1$p_scale)) 
      tags$b(tags$h4(
        sprintf("P-value from Kruskal-Wallis test on scale parameters%s:  %s", 
                extra_text, round(res_1$p_scale, 3))
        )
        ) else NULL
    n_features_msg <- tags$b(tags$h4(paste0(
      "Number of features used in normalization calculations: ",
      res_1$n_features,  " (", round(res_1$prop_features *100), "%)"
      )))
    
    
    text <- ifelse(get_data_norm(objects$omicsData), "Update", "Apply")
    
    # conditional message/button name depending on if we have a low p-value or low n features used in norm
    cond1 <- any(c(res_1$p_location, res_1$p_scale, res_2$p_location, res_2$p_scale) < 0.05)
    cond2 <- res_1$prop_features < .1
    
    cond1_msg <- paste0("Low p-values suggest your normalization factors are ",
                        "related to a variable of interest.")
    
    cond2_msg <- paste0("Less than 10% of all features are used in the selected ",
                        "subset method.")
    
    closer <- "This may skew your results, consider choosing another method."
    
    if (cond1 && cond2) {
      
      proceed_msg <- tagList(tags$b(style = "color:red", 
                                    paste(cond1_msg, 
                                          "Additionally,", 
                                          tolower(cond2_msg),
                                          closer
                                          )
                                    ), hr())
      
      button_name <- paste(text, " normalization anyway", collapse ="")
    } else if (cond1){
      
      proceed_msg <- tagList(tags$b(style = "color:red", paste(cond1_msg, closer)), hr())
      button_name <- paste(text, " normalization anyway", collapse ="")
      
    } else if (cond2) {
      
      proceed_msg <- tagList(tags$b(style = "color:red", paste(cond2_msg, closer)), hr())
      button_name <- paste(text, " normalization anyway", collapse ="")
      
    }
    else {
      button_name <- paste(text, " normalization", collapse = "")
      proceed_msg <- NULL
    }

    combine_msg <- if (two_lipids() || two_metab()) {
      HTML(messageBox(type = 'info', "After normalization, both datasets will be combined into a single object for subsequent tabs.  Navigating to previous tabs will display the combined data for the first object."))
    } else NULL

    # display the modal which will warns of low p-values and gives option to apply normalization
    showModal(
      modalDialog(
        location_msg,
        scale_msg,
        n_features_msg,
        location_msg_2,
        scale_msg_2,
        n_features_msg_2,
        hr(),
        proceed_msg,
        radioGroupButtons("norm_modal_plot_select", "Show me plots of:",
          choices = c("Before and after normalization" = "ba", "Boxplots of normalization factors by group" = "fac")
        ),
        uiOutput("norm_modal_mainplot"),
        combine_msg,
        footer = tagList(
          div(
            style = "float:left",
            bsButton("apply_normalization_modal", button_name, style = "primary")
          ),
          modalButton("Choose another normalization")
        ),
        size = "l"
      )
    )
  }
})

observeEvent(input$apply_bc_method,{
  req(input$top_page == "normalization_tab")
  req(!is.null(objects$omicsData))
  req(!is.null(input$batch_correction_id))

  # disable button while working...
  disable("apply_bc_method")
  show("analyze_batch_busy")
  on.exit({
    hide("analyze_batch_busy")
  })
  
  tryCatch({
    # __SHINYTEST__
    .omicsData_prebatch <- objects$omicsData
    .omicsData_2_prebatch <- objects$omicsData_2
    if(isTRUE(getOption("shiny.testmode"))) {
      exportTestValues(
        omicsData_prebatch = .omicsData_prebatch 
      ) 
    }
    
    apply_batch_correction <- function(omics_data) {
      switch(
        input$batch_correction_id,
        ComBat = malbacR::bc_combat(omics_data),
        EigenMS = malbacR::bc_eigenMS(omics_data),
        stop("Unsupported batch correction method")
      )
    }

    .tmp_obj <- apply_batch_correction(.omicsData_prebatch)

    .tmp_obj_2 <- if (!is.null(.omicsData_2_prebatch)) {
      apply_batch_correction(.omicsData_2_prebatch)
    } else {
      NULL
    }
  
    # __SHINYTEST__
    exportTestValues(
      omicsData_batch = .tmp_obj
    )
    
    objects$omicsData_prebatch <- .omicsData_prebatch
    objects$omicsData_2_prebatch <- .omicsData_2_prebatch
    objects$omicsData <- .tmp_obj
    objects$omicsData_2 <- .tmp_obj_2
    #updateCollapse(session, "normalization_sidebar", close = "batch_correction_sidebar")
    
    # success modal if all is well
    showModal(
      modalDialog(
        {
          fluidRow(
            column(10,
                   align = "center", offset = 1,
                   tags$h4(sprintf(
                     "Your data has been corrected for batch effects")),
                   hr(),
                   actionButton("batch_dismiss", "Review results", width = "75%"),
                   uiOutput("goto_stats")
            )
          )
        },
        footer = NULL
      )
    )
    
    # be nice and open the plot panel for them
    updateCollapse(session, "normalization_mainpanel", open = "batchdata_mainpanel")
    updateCollapse(session, "normalization_mainpanel", close = "normdata_mainpanel")
    
    # 
    # enable("reset_batch_correction")
    },
    error = function(e) {
      msg <- paste0("Something went wrong when applying batch correction to your data.  <br> System error:  ", e)
      message(msg)
        enable("apply_bc_method")
      revals$warnings_normalize$bad_norm_obj1 <<- messageBox(type = "error", msg)
      }
    )
})

observeEvent(c(input$top_page, attributes(objects$omicsData)$data_info$norm_info$is_normalized),{
  req(objects$omicsData)
  req(input$top_page == "normalization_tab")
  
  #browser()
  
  enable_logic = TRUE
  if(!is.null(input$batch_correction_id) && input$batch_correction_id == "EigenMS"){enable_logic = FALSE}
  #disable("inspect_norm")
  #disable("apply_normalization")
  togglestate_add_tooltip(session,"inspect_norm_tooltip",enable_logic,ttext_[["EIGENMS_NORM_DISABLED"]])
  togglestate_add_tooltip(session,"apply_normalization_tooltip",enable_logic,ttext_[["EIGENMS_NORM_DISABLED"]])
  
}, priority = -10)

observeEvent(c(
  revals$grouping_revision,
  input$top_page,
  input$batch_correction_id,
  objects$filters$molfilt,
  input$molfilt_usebatch,
  input$molfilt_usegroups,
  attributes(objects$omicsData)$data_info$norm_info$is_normalized,
  attributes(objects$omicsData)$data_info$batch_info$is_bc
),{
  
  req(objects$omicsData)
  req(input$top_page == "normalization_tab")
  # assume that this will be disabled and people won't be using batch correction
  enable_logic = FALSE
  batch_method <- input$batch_correction_id
  has_molecule_filter <- !is.null(objects$filters$molfilt)
  is_batch_corrected <- isTRUE(attributes(objects$omicsData)$data_info$batch_info$is_bc)
  is_normalized <- isTRUE(attributes(objects$omicsData)$data_info$norm_info$is_normalized)

  # however if we have batch correction that is not null and molecule filter was added we set button to be enabled
  if(!is.null(batch_method) && batch_method != "None" && has_molecule_filter){enable_logic = TRUE}
  # if batch correction has already been ran we disable it again
  if(is_batch_corrected){enable_logic = FALSE}
  # we also disable the button if combat has been selected but the data has not been normalized yet
  if(!is_normalized && identical(batch_method, "ComBat")){enable_logic = FALSE}

  togglestate_add_tooltip(session,"apply_bc_method_tooltip",enable_logic,ttext_[["APPLY_BC_METHOD_DISABLED"]])
},priority = 10)
