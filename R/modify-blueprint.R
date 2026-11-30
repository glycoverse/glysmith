#' Modify a Blueprint using Natural Language
#'
#' `r lifecycle::badge("experimental")`
#' Ask a Large Language Model (LLM) to modify an existing blueprint for glycomics
#' or glycoproteomics data analysis. DeepSeek is used by default for backward
#' compatibility. Other `ellmer` providers can be selected with `provider`,
#' `model`, and provider-specific API key configuration.
#'
#' @details
#' LLMs can be unstable. If you get an error, try again with another description.
#' Make sure to examine the returned blueprint carefully to ensure it's what you want.
#' This function is a companion of [inquire_blueprint()].
#' If the LLM needs required information to proceed, it may ask clarifying questions
#' interactively and then retry with your answers.
#'
#' @param bp A `glysmith_blueprint` object.
#' @param description A description of how you want to modify the blueprint.
#' @param qa_history Character vector of Q&A pairs from [inquire_blueprint()].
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
modify_blueprint <- function(
  bp,
  description,
  qa_history = NULL,
  exp = NULL,
  group_col = "group",
  model = getOption("glysmith.ai_model", NULL),
  max_retries = 3,
  provider = getOption("glysmith.ai_provider", "deepseek"),
  api_key = getOption("glysmith.ai_api_key", NULL),
  base_url = getOption("glysmith.ai_base_url", NULL)
) {
  checkmate::assert_class(bp, "glysmith_blueprint")
  .assert_blueprint(bp)
  checkmate::assert_string(description)
  checkmate::assert_character(qa_history, null.ok = TRUE)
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
  system_prompt <- .modify_blueprint_sys_prompt()

  chat <- .create_ai_chat(
    system_prompt = system_prompt,
    api_key = api_key,
    provider = provider,
    model = model,
    base_url = base_url
  )

  exp_info <- .generate_exp_info(exp, group_col)
  bp_info <- .format_blueprint_for_prompt(bp)

  # Include Q&A history if available
  qa_context <- ""
  if (!is.null(qa_history) && length(qa_history) > 0) {
    qa_context <- paste0(
      "\n\nPREVIOUS Q&A CONTEXT (already answered, do not ask again):\n",
      paste(qa_history, collapse = "\n"),
      "\n"
    )
  }

  current_prompt <- paste0(
    exp_info,
    "\n",
    qa_context,
    "Current blueprint:\n",
    bp_info,
    "\n",
    "Modification request: ",
    description
  )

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
      next
    }

    if (result$valid) {
      if (!is.null(result$explanation) && nzchar(result$explanation)) {
        .print_blueprint_explanation(result$explanation)
      }
      return(result$blueprint)
    }

    error_msg <- result$error
    if (retry_count < max_retries) {
      retry_count <- retry_count + 1L
      show_retry_feedback <- TRUE
      current_prompt <- paste0(
        "The previous blueprint was invalid:\n",
        error_msg,
        "\n",
        "Please fix the output and return a JSON object with `steps` (or `questions`)."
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

.modify_blueprint_sys_prompt <- function() {
  step_descriptions <- .generate_step_descriptions()

  prompt <- paste(
    "You are a professional omics data scientist and glycobiologist.",
    "Your job is to modify an existing blueprint for glycomics or glycoproteomics data analysis.",
    "A blueprint is a tree of analytical routes.",
    "You will receive a current blueprint and a modification request.",
    "Return a full updated blueprint, not a diff or patch.",
    "If no changes are needed, return the original blueprint.",
    .tree_prompt(),
    "\n",
    "IMPORTANT: The user has already answered questions about their experiment (shown in PREVIOUS Q&A CONTEXT).",
    "Do NOT ask questions that have already been answered in that context!",
    "For example, if the user already answered 'no' to batch information, do not ask about batch information again.",
    "\n",
    "If essential information is missing and cannot be inferred from the context or modification request,",
    "ask the user for clarification instead of guessing.",
    "\n",
    "ASK ONE SIMPLE, ATOMIC QUESTION AT A TIME.",
    "An atomic question has ONE concept and ONE answer.",
    "SPLIT compound questions into separate questions:",
    "- BAD: 'Do you have batch information? If yes, what is the column name?'",
    "- GOOD: Q1='Do you have batch information?' Q2='What is the column name for batch information?'",
    "\n",
    "After receiving the user's answer, the conversation continues and you can ask another question or return the modified blueprint when ready.",
    "Only return the blueprint when you have enough information.",
    "Return a JSON object with a single `question` field: {\"question\": \"Your question here\"}",
    "\n",
    "Example flow:",
    "1. {\"question\": \"Do you want to add batch correction?\"}",
    "2. (User answers \"yes\")",
    "3. {\"question\": \"What is the batch column?\"}",
    "4. (User answers \"batch_col\")",
    "5. {\"explanation\": \"Added batch correction.\", \"steps\": [...]}",
    "Available analytical steps include:\n",
    step_descriptions,
    "\n",
    "Return format:",
    "Return ONLY a JSON object with:",
    "- `explanation`: a BRIEF description (1-3 sentences) of the updated blueprint.",
    "- `steps`: an array of strings, one complete route beginning with step_start() per entry.",
    "Do not include any extra text outside JSON.",
    "Example output:",
    "{\"explanation\":\"Plot PCA and a heatmap after preprocessing.\",\"steps\":[\"step_start() |> step_preprocess() |> fork(step_pca(), step_heatmap())\"]}",
    sep = "\n"
  )
  prompt
}

.format_blueprint_for_prompt <- function(bp) {
  .assert_blueprint(bp)
  render <- function(x, piped = FALSE) {
    if (inherits(x, "glysmith_start")) {
      return("step_start()")
    }
    if (inherits(x, "glysmith_step")) {
      return(paste(x$signature, collapse = " "))
    }
    if (inherits(x, "glysmith_sequence")) {
      steps <- .sequence_items(x)
      parts <- vapply(
        seq_along(steps),
        function(i) render(steps[[i]], piped = i > 1L),
        ""
      )
      return(paste(parts, collapse = " |> "))
    }
    if (inherits(x, "glysmith_branch")) {
      return(paste0(
        "br(name = ",
        encodeString(x$name, quote = '"'),
        ", route = ",
        render(x$route),
        ")"
      ))
    }
    children <- vapply(x, render, "")
    labels <- names(x)
    if (!is.null(labels)) {
      labelled <- nzchar(labels)
      children[labelled] <- paste0(
        encodeString(labels[labelled], quote = '"'),
        " = ",
        children[labelled]
      )
    }
    if (inherits(x, "glysmith_fork")) {
      if (!piped) {
        children <- c("NULL", children)
      }
      return(paste0("fork(", paste(children, collapse = ", "), ")"))
    }
    paste0("blueprint(", paste(children, collapse = ", "), ")")
  }
  render(bp)
}
