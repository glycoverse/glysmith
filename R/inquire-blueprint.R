#' Create a Blueprint using Natural Language
#'
#' `r lifecycle::badge("experimental")`
#' Ask a Large Language Model (LLM) to create a blueprint for glycomics or glycoproteomics data analysis.
#' DeepSeek is used by default for backward compatibility. Other `ellmer`
#' providers can be selected with `provider`, `model`, and provider-specific
#' API key configuration.
#'
#' @details
#' LLMs can be unstable. If you get an error, try again with another description.
#' Make sure to examine the returned blueprint carefully to ensure it's what you want.
#' Generated plans can include sibling routes with [fork()] and side routes with [br()].
#' If the LLM needs required information to proceed, it may ask clarifying questions
#' interactively and then retry with your answers.
#' After a blueprint is generated, the description is printed and, in interactive
#' sessions, you can press ENTER to accept it or type new requirements to refine
#' the blueprint. This review step can repeat until you accept the plan.
#'
#' Here are some examples that works:
#'
#' - "I want to know what pathways are enriched for my differentially expressed glycoforms."
#' - "I want a heatmap and a pca plot. I have already performed preprocessing myself."
#' - "I have a glycomics dataset. I want to calculate derived traits and perform DEA on them."
#'
#' @param description A description of what you want to analysis.
#' @param exp Optional. A [glyexp::GlycomicSE()] or
#'   [glyexp::GlycoproteomicSE()] object that provides more context to the LLM.
#' @param group_col The column name of the group variable in `colData(exp)`.
#'   Defaults to `"group"`.
#' @param max_retries Maximum number of retries when the AI output is invalid. Default to 3.
#' @param model Model to use. Defaults to `getOption("glysmith.ai_model")`,
#'   or "deepseek-chat" for DeepSeek and the provider default for other providers.
#' @param provider AI provider passed to `ellmer`. One of "deepseek",
#'   "openai", "anthropic", "gemini", "openrouter", or "openai_compatible".
#'   Defaults to `getOption("glysmith.ai_provider", "deepseek")`.
#' @param api_key API key for the selected provider. If `NULL`, the provider
#'   specific environment variable is used. Defaults to
#'   `getOption("glysmith.ai_api_key")`.
#' @param base_url Optional base URL for custom or OpenAI-compatible endpoints.
#'   Defaults to `getOption("glysmith.ai_base_url")`.
#'
#' @export
inquire_blueprint <- function(
  description,
  exp = NULL,
  group_col = "group",
  model = getOption("glysmith.ai_model", NULL),
  max_retries = 3,
  provider = getOption("glysmith.ai_provider", "deepseek"),
  api_key = getOption("glysmith.ai_api_key", NULL),
  base_url = getOption("glysmith.ai_base_url", NULL)
) {
  checkmate::assert_string(description)
  if (!is.null(exp)) {
    .assert_data_container(exp)
  }
  checkmate::assert_string(group_col)
  checkmate::assert_string(model, null.ok = TRUE)
  checkmate::assert_count(max_retries)
  provider <- .normalize_ai_provider(provider)
  checkmate::assert_string(api_key, null.ok = TRUE)
  checkmate::assert_string(base_url, null.ok = TRUE)
  rlang::check_installed("ellmer")

  model <- .resolve_ai_model(provider, model)
  api_key <- .get_api_key(provider = provider, api_key = api_key)
  system_prompt <- .inquire_blueprint_sys_prompt()

  chat <- .create_ai_chat(
    system_prompt = system_prompt,
    api_key = api_key,
    provider = provider,
    model = model,
    base_url = base_url
  )

  # Initial prompt with dataset info
  exp_info <- .generate_exp_info(exp, group_col)
  current_prompt <- paste0(exp_info, "\n", "Requirements: ", description)

  # Track Q&A history for passing to modify_blueprint during review
  qa_history <- character(0)

  retry_count <- 0L
  question_count <- 0L
  max_questions <- 20L
  show_retry_feedback <- FALSE

  # Print fun fact only once at the start
  .print_ai_thinking(
    api_key,
    provider = provider,
    model = model,
    base_url = base_url
  )

  repeat {
    if (show_retry_feedback) {
      cli::cli_text("\n")
      cli::cli_alert_info(
        "Attempt {retry_count}/{max_retries}: Retrying with feedback..."
      )
      cli::cli_text("\n")
      show_retry_feedback <- FALSE
    }

    # Call AI
    output <- as.character(chat$chat(current_prompt))
    result <- .process_blueprint_response(output)

    if (!is.null(result$question)) {
      question_count <- question_count + 1L
      if (question_count > max_questions) {
        cli::cli_abort(c(
          "Failed to generate a valid blueprint after {max_questions} questions.",
          "x" = "The LLM keeps requesting more information.",
          "i" = "Please provide more details in the description and try again."
        ))
      }
      answer <- .ask_single_question(result$question)
      current_prompt <- paste0(current_prompt, "\nAnswer: ", answer)
      # Track Q&A for modify_blueprint
      qa_history <- c(
        qa_history,
        paste0("Q: ", result$question),
        paste0("A: ", answer)
      )
      next
    }

    if (result$valid) {
      return(.review_blueprint(
        result$blueprint,
        explanation = result$explanation,
        qa_history = qa_history,
        exp = exp,
        group_col = group_col,
        model = model,
        provider = provider,
        api_key = api_key,
        base_url = base_url,
        max_retries = max_retries
      ))
    }

    # Handle failure
    error_msg <- result$error
    if (retry_count < max_retries) {
      retry_count <- retry_count + 1L
      show_retry_feedback <- TRUE
      current_prompt <- paste0(
        "The previous blueprint was invalid:\n",
        error_msg,
        "\n",
        "Please fix the output and return a JSON object with `steps` (or `question`)."
      )
    } else {
      cli::cli_abort(c(
        "Failed to generate a valid blueprint after {max_retries} retries.",
        "x" = "Last error: {error_msg}",
        "i" = "Please try a different description or inspect the AI output."
      ))
    }
  }
}

.process_blueprint_response <- function(output) {
  output_clean <- stringr::str_trim(output)
  json_text <- .extract_json_output(output_clean)

  if (is.null(json_text)) {
    return(list(
      valid = FALSE,
      error = "Invalid JSON output. Return a JSON object with `steps` (array of strings) or `question` (single string)."
    ))
  }

  parsed <- tryCatch(
    jsonlite::fromJSON(json_text),
    error = function(e) e
  )
  if (inherits(parsed, "error")) {
    normalized_json <- .normalize_windows_paths(json_text)
    if (!identical(normalized_json, json_text)) {
      parsed <- tryCatch(
        jsonlite::fromJSON(normalized_json),
        error = function(e) e
      )
    }
  }
  if (inherits(parsed, "error")) {
    return(list(
      valid = FALSE,
      error = paste("Invalid JSON output:", conditionMessage(parsed))
    ))
  }
  if (!is.list(parsed)) {
    return(list(
      valid = FALSE,
      error = "Invalid JSON output. Expected a JSON object."
    ))
  }

  # Check for single question format (new style)
  question <- parsed$question %||% NULL
  if (!is.null(question)) {
    if (!is.character(question) || length(question) == 0 || !nzchar(question)) {
      return(list(
        valid = FALSE,
        error = "Clarification question requested but none provided."
      ))
    }
    return(list(
      valid = FALSE,
      question = question,
      error = "Clarification requested."
    ))
  }

  steps <- parsed$steps %||% character(0)
  if (!is.character(steps)) {
    return(list(
      valid = FALSE,
      error = "Invalid JSON output. `steps` must be an array of strings."
    ))
  }
  steps <- stringr::str_trim(steps)

  if (!length(steps) || anyNA(steps) || any(!nzchar(steps))) {
    return(list(
      valid = FALSE,
      error = "The output is empty. Please provide steps in the JSON `steps` array."
    ))
  }

  explanation <- parsed$explanation %||% NULL
  if (!is.null(explanation)) {
    explanation <- as.character(explanation)
  }

  # Try parsing and validation
  tryCatch(
    {
      step_objects <- purrr::map(steps, function(step_str) {
        expr <- .parse_step_expr(step_str)
        .build_ai_route(expr)
      })

      bp <- if (
        length(step_objects) == 1L &&
          inherits(step_objects[[1L]], "glysmith_blueprint")
      ) {
        step_objects[[1L]]
      } else {
        do.call(blueprint, step_objects)
      }

      # If we get here, everything is valid
      list(valid = TRUE, blueprint = bp, explanation = explanation)
    },
    error = function(e) {
      list(valid = FALSE, error = paste("Error:", conditionMessage(e)))
    }
  )
}

.extract_json_output <- function(output) {
  output <- stringr::str_trim(output)
  if (!nzchar(output)) {
    return(NULL)
  }

  fence_match <- stringr::str_match(
    output,
    "(?s)```(?:json)?\\s*(\\{.*\\})\\s*```"
  )
  if (!is.na(fence_match[1, 2])) {
    return(stringr::str_trim(fence_match[1, 2]))
  }

  start_loc <- stringr::str_locate(output, "\\{")[1]
  end_locs <- stringr::str_locate_all(output, "\\}")[[1]]
  if (is.na(start_loc) || nrow(end_locs) == 0) {
    return(NULL)
  }

  end_loc <- end_locs[nrow(end_locs), 2]
  json_text <- substr(output, start_loc, end_loc)
  json_text <- stringr::str_trim(json_text)
  if (!nzchar(json_text)) {
    return(NULL)
  }
  json_text
}

.build_ai_route <- function(expr) {
  # Let the constructors apply their usual rules for trailing and empty entries.
  if (rlang::is_missing(expr)) {
    return(rlang::missing_arg())
  }
  if (!is.call(expr) || !is.symbol(expr[[1L]])) {
    cli::cli_abort(
      "Invalid format. Expected a step, blueprint, fork or br call."
    )
  }
  name <- as.character(expr[[1L]])
  if (name == "(" && length(expr) == 2L) {
    return(.build_ai_route(expr[[2L]]))
  }
  if (
    !name %in% c("blueprint", "fork", "br") &&
      !(startsWith(name, "step_") && name %in% getNamespaceExports("glysmith"))
  ) {
    cli::cli_abort("Invalid format. Unknown step: {name}.")
  }
  # R parses native pipes into ordinary calls. Match the same formals used
  # by hand-written routes before building the allowed route/literal values.
  ns <- environment(blueprint)
  constructor <- get(name, envir = ns, inherits = FALSE)
  if (startsWith(name, "step_")) {
    keys <- rlang::names2(as.list(expr)[-1L])
    invalid <- setdiff(
      keys[nzchar(keys)],
      setdiff(names(formals(constructor)), "...")
    )
    if (length(invalid)) {
      cli::cli_abort("Unknown step argument {.arg {invalid}} in {.fn {name}}.")
    }
  }
  args <- as.list(match.call(constructor, expr))[-1L]
  keys <- rlang::names2(args)
  values <- lapply(seq_along(args), function(i) {
    upstream <- keys[i] == ".upstream"
    if (upstream && !is.null(args[[i]]) && is.atomic(args[[i]])) {
      cli::cli_abort(
        "The first positional argument must be an upstream route. Name all analysis options."
      )
    }
    if (upstream && is.null(args[[i]])) {
      return(NULL)
    }
    if (
      name %in%
        c("blueprint", "fork") ||
        upstream ||
        (name == "br" && keys[i] == "route")
    ) {
      return(.build_ai_route(args[[i]]))
    }
    if (name %in% c("step_filter_row", "step_filter_col") && keys[i] == "") {
      .check_ai_filter_predicate(args[[i]])
      return(args[[i]])
    }
    # Keep validated literal calls intact for the step's displayed signature.
    .check_ai_literal(args[[i]])
    args[[i]]
  })
  names(values) <- names(args)
  do.call(name, values, envir = ns)
}

.check_ai_literal <- function(x) {
  if (is.null(x) || is.atomic(x)) {
    return(invisible())
  }
  if (
    is.call(x) &&
      is.symbol(x[[1L]]) &&
      as.character(x[[1L]]) %in% c("c", "list", "-", "+")
  ) {
    lapply(as.list(x)[-1L], .check_ai_literal)
    return(invisible())
  }
  cli::cli_abort("Use literal step arguments in generated blueprints.")
}

.check_ai_filter_predicate <- function(x) {
  if (is.null(x) || is.atomic(x)) {
    return(invisible())
  }
  if (is.symbol(x) && !rlang::is_missing(x)) {
    name <- as.character(x)
    if (!startsWith(name, ".") || name %in% c(".variable", ".sample")) {
      return(invisible())
    }
  }
  # Generated filters can compare annotation columns to literal values.
  # Validate the whole expression before tidy evaluation captures the dots.
  allowed <- c(
    "(",
    "==",
    "!=",
    "<",
    "<=",
    ">",
    ">=",
    "%in%",
    "&",
    "|",
    "!",
    "is.na",
    "c",
    "+",
    "-"
  )
  if (is.call(x) && is.symbol(x[[1L]]) && as.character(x[[1L]]) %in% allowed) {
    args <- as.list(x)[-1L]
    if (
      !any(nzchar(rlang::names2(args))) &&
        !(rlang::is_call(x, "!") && rlang::is_call(x[[2L]], "!"))
    ) {
      lapply(args, .check_ai_filter_predicate)
      return(invisible())
    }
  }
  cli::cli_abort(
    "Use column names, literal values and simple comparisons in generated filter predicates."
  )
}

.tree_prompt <- function() {
  paste(
    "Each independent entry starts on the input experiment. Connect steps with the native R pipe |> and use the exact documented name of each analysis option. Supply only options supported by the selected method.",
    "Use upstream |> fork(a, b |> c) to give both branches the same upstream output. Branch fragments inherit this connection.",
    "Use upstream |> br(name = 'label', route = a) for a side route and continue piping from the same upstream output. Forks and terminal plots end their route.",
    "For step_filter_row() and step_filter_col(), use unnamed predicates with bare column names, simple comparisons, %in%, is.na(), & or |. Pass NULL before predicates when the filter starts a route. In a pipe, the preceding step supplies that argument.",
    "DEA produces a fit. For limma, t-test, Wilcoxon, ANOVA, ANCOVA, Kruskal-Wallis or linear models, use step_filter_sig_vars() to obtain an experiment for a heatmap. Select a term for a multi-term linear model.",
    "Use step_filter_calls() for SAM or EBAM, step_filter_pattern() for pattern hunter, and step_filter_cluster() for k-means, hierarchical clustering or SOM. A set test supports step_bubble() and reports significance at the set level.",
    "Connect ORA or GSEA directly to a two-group limma, t-test or Wilcoxon fit with protein identifiers. Run step_biosynthesis_network() once on the whole experiment with glycan structures."
  )
}

.parse_step_expr <- function(step_str) {
  tryCatch(
    rlang::parse_expr(step_str),
    error = function(e) {
      msg <- conditionMessage(e)
      if (
        !grepl(
          "used without hex digits|unrecognized escape",
          msg,
          ignore.case = TRUE
        )
      ) {
        stop(e)
      }
      fixed_step <- .normalize_windows_paths(step_str)
      rlang::parse_expr(fixed_step)
    }
  )
}

.normalize_windows_paths <- function(text) {
  pattern <- "(['\"])([A-Za-z]:\\\\[^'\"]*|\\\\\\\\[^'\"]*)(\\1)"
  stringr::str_replace_all(text, pattern, function(match) {
    quote <- stringr::str_sub(match, 1, 1)
    path <- stringr::str_sub(match, 2, -2)
    normalized <- .normalize_windows_path(path)
    paste0(quote, normalized, quote)
  })
}

.normalize_windows_path <- function(path) {
  if (!stringr::str_detect(path, "\\\\")) {
    return(path)
  }
  parts <- stringr::str_split(path, "\\\\")[[1]]
  parts <- parts[parts != ""]
  if (length(parts) == 0) {
    return(path)
  }
  normalized <- as.character(do.call(fs::path, as.list(parts)))
  if (stringr::str_starts(path, "\\\\")) {
    normalized <- paste0("//", normalized)
  }
  normalized
}

.inquire_blueprint_sys_prompt <- function() {
  step_descriptions <- .generate_step_descriptions()

  prompt <- paste(
    "You are a professional omics data scientist and glycobiologist.",
    "Your job is to create a blueprint for glycomics or glycoproteomics data analysis.",
    "\n",
    "A blueprint is a tree of analytical routes.",
    "A step is a function call with arguments.",
    "Use step arguments with caution: prefer default values unless they are necessary.",
    .tree_prompt(),
    "Each step includes a USAGE section that has the highest priority. Follow it even if other text differs.",
    "\n",
    "Available analytical steps include:",
    step_descriptions,
    "\n",
    "When in doubt, ASK! Clarifying questions lead to better analysis plans.",
    "You are ENCOURAGED to ask as many questions as possible to understand the user's request.",
    "You need to ask at least 5 questions to understand the user's request.",
    "If the user's request is vague, unclear, or appears to be a greeting, ask what they want to accomplish.",
    "NEEDLESS steps like PCA, heatmap, correlation, derived traits, or motif analysis are NOT necessary by default.",
    "Only include a step if the user explicitly requests it or if it's clearly required for their stated goal.",
    "If unclear, ask: 'What analysis do you want to perform?' rather than assuming.",
    "Less is more: do not add steps that are not explicitly requested or necessary.",
    "Keep the blueprint focused and avoid adding extra steps just because they seem useful.",
    "A minimal 5 step blueprint is better than a complex 15+ step one.",
    "\n",
    "ASK ONE SIMPLE, ATOMIC QUESTION AT A TIME.",
    "An atomic question has ONE concept and ONE answer.",
    "SPLIT compound questions into separate questions:",
    "- BAD: 'Do you have batch information? If yes, what is the column name?'",
    "- GOOD: Q1='Do you have batch information?' Q2='What is the column name for batch information?'",
    "\n",
    "After receiving the user's answer, the conversation continues and you can ask another question or return the blueprint when ready.",
    "Only return the blueprint when you have enough information.",
    "Do NOT ask for the column name of groups.",
    "Return a JSON object with a single `question` field: {\"question\": \"Your question here\"}",
    "\n",
    "Example flow:",
    "1. {\"question\": \"Do you want to perform preprocessing?\"}",
    "2. (User answers \"yes\")",
    "3. {\"question\": \"Do you have batch information?\"}",
    "4. (User answers \"yes\")",
    "5. {\"question\": \"What is the column name for batch information?\"}",
    "6. (User answers \"batch_id\")",
    "7. {\"explanation\": \"Preprocess with batch correction.\", \"steps\": [...]}",
    "\n",
    "If you think all information is provided, return a JSON object with:",
    "- `explanation`: a BRIEF description (1-3 sentences).",
    "- `steps`: an array of strings, one independent entry route per string.",
    "Do not include any extra text outside JSON.",
    "\n",
    "Example output 1:",
    "{\"explanation\":\"Preprocess, then run PCA and DEA.\",\"steps\":[\"step_preprocess() |> fork(step_pca(), step_dea_limma() |> step_filter_sig_vars() |> step_heatmap())\"]}",
    "",
    "Example output 2 (Branching):",
    "{\"explanation\":\"Compare two DEA methods after preprocessing.\",\"steps\":[\"step_preprocess() |> br(name = 'limma', route = step_dea_limma() |> step_volcano()) |> br(name = 'ttest', route = step_dea_ttest() |> step_volcano())\"]}",
    "",
    "Example output 3 (Single question):",
    "{\"question\":\"What is your group column?\"}",
    sep = "\n"
  )
  prompt
}

.generate_exp_info <- function(exp, group_col) {
  if (is.null(exp)) {
    return("")
  }

  glycan_type <- .get_glycan_type(exp)
  exp_type <- .get_exp_type(exp)
  sample_info <- .get_sample_info(exp)
  var_info <- .get_var_info(exp)
  n_samples <- nrow(sample_info)
  n_variables <- nrow(var_info)
  has_structure <- "glycan_structure" %in% colnames(var_info)
  n_groups <- length(unique(sample_info[[group_col]]))

  # Generate summaries for sample_info and var_info
  sample_info_summary <- .summarize_tibble(
    sample_info,
    "sample_info",
    group_col
  )
  var_info_summary <- .summarize_tibble(var_info, "var_info")

  paste0(
    "\nDataset information:\n",
    "- Number of samples: ",
    n_samples,
    "\n",
    "- Number of variables (glycans/glycopeptides): ",
    n_variables,
    "\n",
    "- Glycan type: ",
    glycan_type,
    "\n",
    "- Experiment type: ",
    exp_type,
    "\n",
    "- Glycan structure available: ",
    if (has_structure) "Yes" else "No",
    "\n",
    "- Number of groups: ",
    n_groups,
    "\n",
    sample_info_summary,
    "\n",
    var_info_summary,
    "\n"
  )
}

#' Summarize a tibble/data.frame for LLM context
#' @noRd
.summarize_tibble <- function(tbl, name, highlight_col = NULL) {
  if (is.null(tbl) || nrow(tbl) == 0) {
    return(paste0("- ", name, ": (empty)"))
  }

  # Graph-backed rowData list columns can fail during pillar formatting.
  # Keep their names and classes in the prompt without formatting the graphs.
  preview <- utils::head(tbl, 5L)
  preview <- lapply(preview, function(x) {
    if (!is.list(x)) {
      return(x)
    }
    rep_len(paste0("<", class(x)[[1]], ">"), length(x))
  }) |>
    tibble::as_tibble(.name_repair = "minimal")

  # Use dplyr::glimpse for compact summary
  # Capture output and add highlighting for group column
  glimpse_output <- utils::capture.output(dplyr::glimpse(preview))

  # Remove header lines from glimpse (e.g., "Rows: 100", "Columns: 2")
  glimpse_output <- glimpse_output[-c(1, 2)]

  # Add group column highlight if specified
  if (!is.null(highlight_col)) {
    # Match pattern like "$ group <chr>" from glimpse output
    pattern <- paste0("\\$ ", highlight_col, " <")
    replacement <- paste0("$ ", highlight_col, " [GROUP COLUMN] <")
    glimpse_output <- stringr::str_replace(glimpse_output, pattern, replacement)
  }

  # Prepend tibble name and indent all lines
  header <- paste0(
    "- ",
    name,
    " (",
    nrow(tbl),
    " rows, ",
    ncol(tbl),
    " columns)"
  )
  indented <- paste0("    ", glimpse_output, collapse = "\n")
  paste0(header, "\n", indented)
}

.generate_step_descriptions <- function() {
  steps <- all_steps()
  rd_db <- .get_rd_database()
  step_prompts <- .step_ai_prompts()

  desc_list <- purrr::map_chr(steps, function(step_obj) {
    # Extract function name from signature: step_xxx(...) -> step_xxx
    func_name <- stringr::str_extract(step_obj$signature, "^[a-z0-9_]+")

    # Defaults if documentation not found
    title <- step_obj$label
    desc_text <- "No description available."
    params_text <- "  - PARAMETER: Not available."
    ai_text <- ""

    if (!is.null(rd_db)) {
      # Try to find the Rd file for this function
      # First try direct match
      rd <- rd_db[[paste0(func_name, ".Rd")]]

      # If not found, look through aliases
      if (is.null(rd)) {
        for (rd_name in names(rd_db)) {
          aliases <- .get_rd_tag_values(rd_db[[rd_name]], "\\alias")
          if (func_name %in% aliases) {
            rd <- rd_db[[rd_name]]
            break
          }
        }
      }

      if (!is.null(rd)) {
        title <- .get_rd_tag_text(rd, "\\title")
        description <- .get_rd_tag_text(rd, "\\description")
        details <- .get_rd_tag_text(rd, "\\details")
        desc_text <- paste(description, details)
        # Clean up newlines and excessive spaces
        desc_text <- stringr::str_squish(desc_text)

        # Extract arguments
        args <- .get_rd_arguments(rd)
        # Filter out "..." and arguments that shouldn't be touched by LLM usually
        args <- args[!names(args) %in% c(".upstream", "...", "signature")]
        args <- .filter_inquire_blueprint_args(func_name, args)

        if (length(args) > 0) {
          # Format parameters
          params_lines <- purrr::imap_chr(args, function(desc, name) {
            paste0("    - `", name, "`: ", stringr::str_squish(desc))
          })
          params_text <- paste0(
            "  - PARAMETER:\n",
            paste(params_lines, collapse = "\n")
          )
        } else {
          params_text <- "  - PARAMETER: None."
        }
      }
    }
    ai_text <- step_prompts[[func_name]] %||% ""

    # Construct the block
    # - `step_name`
    #   - USAGE: ...
    #   - FUNCTION: title. description.
    #   - PARAMETER: ...

    block <- paste0(
      "- `",
      func_name,
      "`\n",
      if (nzchar(ai_text)) paste0("  - USAGE: ", ai_text, "\n") else "",
      "  - INPUT: ",
      paste(step_obj$connected$accepts, collapse = " or "),
      "\n",
      "  - OUTPUT: ",
      step_obj$connected$produces %||% "terminal",
      "\n",
      "  - FUNCTION: ",
      title,
      ". ",
      desc_text,
      "\n",
      if (nzchar(params_text)) paste0(params_text, "\n") else ""
    )
    block
  })

  paste(desc_list, collapse = "\n")
}

.filter_inquire_blueprint_args <- function(func_name, args) {
  if (length(args) == 0) {
    return(args)
  }
  constructor <- get(
    func_name,
    envir = environment(blueprint),
    inherits = FALSE
  )
  options <- setdiff(names(formals(constructor)), c(".upstream", "..."))
  args[intersect(options, names(args))]
}

#' Ask a single clarification question to the user
#' @noRd
.ask_single_question <- function(question) {
  checkmate::assert_string(question)
  if (!.is_interactive()) {
    cli::cli_abort(c(
      "LLM requires more information to continue.",
      "x" = "This prompt needs interactive input for clarification.",
      "i" = "Re-run with the missing details included in `description`."
    ))
  }
  cli::cli_h3(cli::style_bold(cli::col_blue("Question")))
  cli::cli_text(cli::style_italic(cli::col_silver(question)))
  prompt <- cli::style_bold(cli::col_green("Answer: "))
  answer <- readline(prompt = prompt)
  answer
}

#' Review a blueprint and optionally refine it with new requirements
#'
#' Prints the blueprint description, prompts for new requirements, and uses the
#' LLM to update the blueprint until the user accepts it.
#'
#' @param bp A `glysmith_blueprint` object.
#' @param explanation Optional description returned by the LLM.
#' @param qa_history Character vector of Q&A pairs from [inquire_blueprint()].
#' @param exp Optional experiment metadata passed to [modify_blueprint()].
#' @param group_col Group column name passed to [modify_blueprint()].
#' @param model Model name passed to [modify_blueprint()].
#' @param provider AI provider passed to [modify_blueprint()].
#' @param api_key API key passed to [modify_blueprint()].
#' @param base_url Base URL passed to [modify_blueprint()].
#' @param max_retries Maximum retries passed to [modify_blueprint()].
#'
#' @returns A confirmed `glysmith_blueprint` object.
#' @noRd
.review_blueprint <- function(
  bp,
  explanation,
  qa_history,
  exp,
  group_col,
  model,
  provider = getOption("glysmith.ai_provider", "deepseek"),
  api_key = getOption("glysmith.ai_api_key", NULL),
  base_url = getOption("glysmith.ai_base_url", NULL),
  max_retries
) {
  checkmate::assert_class(bp, "glysmith_blueprint")
  if (!is.null(explanation) && nzchar(explanation)) {
    .print_blueprint_explanation(explanation)
  }
  if (!.is_interactive()) {
    return(bp)
  }

  repeat {
    response <- .ask_blueprint_review()
    response <- stringr::str_trim(response)
    if (!nzchar(response)) {
      return(bp)
    }
    bp <- modify_blueprint(
      bp = bp,
      description = response,
      qa_history = qa_history,
      exp = exp,
      group_col = group_col,
      model = model,
      provider = provider,
      api_key = api_key,
      base_url = base_url,
      max_retries = max_retries
    )
  }
}

#' Ask the user to confirm or refine a blueprint
#'
#' This helper exists to keep the prompt and input on the same line (via
#' `readline(prompt = ...)`) and to make the interactive behavior testable.
#'
#' @returns User input string. Press ENTER (empty input) to accept.
#' @noRd
.ask_blueprint_review <- function() {
  cli::cli_h3(cli::style_bold(cli::col_blue("Review Blueprint")))
  prompt <- cli::style_bold(cli::col_green(
    "Looks good? Press ENTER to accept, or type new requirements: "
  ))
  response <- readline(prompt = prompt)
  cli::cli_text("\n")
  response
}

.print_blueprint_explanation <- function(explanation) {
  cli::cli_h3(cli::style_bold(cli::col_blue("Blueprint Description")))
  desc <- explanation
  desc_id <- cli::cli_ul(.close = FALSE)
  cli::cli_li(desc)
  cli::cli_end(desc_id)
}

.get_rd_database <- local({
  # Private cache environment for session-scoped caching
  cache <- new.env(parent = emptyenv())

  function() {
    # Check cache first
    if (exists("rd_db", envir = cache, inherits = FALSE)) {
      return(cache$rd_db)
    }

    # A development checkout can coexist with an older installed help database.
    man_path <- system.file("man", package = "glysmith")
    if (nzchar(man_path) && dir.exists(man_path)) {
      files <- list.files(man_path, pattern = "\\.Rd$", full.names = TRUE)
      rd_db <- rlang::set_names(lapply(files, tools::parse_Rd), basename(files))
    } else {
      rd_db <- tryCatch(tools::Rd_db("glysmith"), error = function(e) NULL)
    }

    # Store in cache for subsequent calls
    cache$rd_db <- rd_db
    rd_db
  }
})

.get_rd_tag <- function(rd, tag) {
  # Find all elements with matching Rd_tag
  tags <- purrr::map_chr(rd, function(x) attr(x, "Rd_tag") %||% "")
  ## Handling nested tags? Usually toplevel is enough for title/desc/alias
  # If tag not found at top level, maybe we don't search deep for now
  rd[tags == tag]
}

.get_rd_tag_values <- function(rd, tag) {
  # Get the values (as character) of a tag
  # e.g. for \alias{step_pca} -> "step_pca"
  elements <- .get_rd_tag(rd, tag)
  purrr::map_chr(elements, function(x) as.character(x))
}

.parse_rd_content <- function(x) {
  if (is.list(x)) {
    paste(purrr::map_chr(x, .parse_rd_content), collapse = "")
  } else {
    as.character(x)
  }
}

.clean_rd_text <- function(text) {
  text <- stringr::str_replace_all(text, "\\\\link\\{(.*?)\\}", "\\1")
  text <- stringr::str_replace_all(text, "\\\\code\\{(.*?)\\}", "`\\1`")
  text <- stringr::str_replace_all(text, "\\\\emph\\{(.*?)\\}", "*\\1*")
  text <- stringr::str_replace_all(text, "\\\\[a-zA-Z]+\\{(.*?)\\}", "\\1")
  text
}

.get_rd_tag_text <- function(rd, tag) {
  elements <- .get_rd_tag(rd, tag)
  if (length(elements) == 0) {
    return("")
  }
  # Concatenate all matching elements (usually just one for title/desc)
  text <- paste(purrr::map_chr(elements, .parse_rd_content), collapse = " ")
  .clean_rd_text(text)
}

.get_rd_section_text <- function(rd, section_title) {
  sections <- rd[purrr::map_lgl(rd, function(x) {
    attr(x, "Rd_tag") == "\\section"
  })]
  if (length(sections) == 0) {
    return("")
  }
  for (section in sections) {
    if (length(section) < 2) {
      next
    }
    title <- stringr::str_squish(.parse_rd_content(section[[1]]))
    if (
      !identical(
        stringr::str_to_lower(title),
        stringr::str_to_lower(section_title)
      )
    ) {
      next
    }
    text <- .parse_rd_content(section[[2]])
    return(.clean_rd_text(text))
  }
  ""
}

.get_rd_arguments <- function(rd) {
  args_tag <- .get_rd_tag(rd, "\\arguments")
  if (length(args_tag) == 0) {
    return(character(0))
  }

  # \arguments is a list of \item{name}{desc}
  # Actually it's a list where some elements are \item and some are newlines
  args_list <- args_tag[[1]] # The content of \arguments

  items <- list()
  for (i in seq_along(args_list)) {
    el <- args_list[[i]]
    tag_attr <- attr(el, "Rd_tag")
    if (!is.null(tag_attr) && tag_attr == "\\item") {
      # \item{name}{desc}
      arg_name <- .parse_rd_content(el[[1]])
      arg_desc <- .parse_rd_content(el[[2]])
      # Remove newlines for cleaner text
      arg_name <- stringr::str_trim(arg_name)
      arg_name <- stringr::str_replace_all(
        arg_name,
        "\\\\[a-zA-Z]+\\{(.*?)\\}",
        "\\1"
      )
      arg_desc <- stringr::str_replace_all(arg_desc, "\\n", " ")
      arg_desc <- stringr::str_replace_all(
        arg_desc,
        "\\\\link\\{(.*?)\\}",
        "\\1"
      )
      arg_desc <- stringr::str_replace_all(
        arg_desc,
        "\\\\code\\{(.*?)\\}",
        "`\\1`"
      )
      arg_desc <- stringr::str_replace_all(
        arg_desc,
        "\\\\[a-zA-Z]+\\{(.*?)\\}",
        "\\1"
      )
      for (key in trimws(strsplit(arg_name, ",", fixed = TRUE)[[1L]])) {
        items[[key]] <- arg_desc
      }
    }
  }
  items
}
