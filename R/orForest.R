#' Odds Ratio Table and Forest Plot for Logistic Regression Models
#'
#' @description
#' Takes a fitted logistic regression model and returns a tidy table of
#' odds ratios with Wald-type confidence intervals, along with a forest plot
#' visualizing the odds ratios and their confidence intervals.
#'
#' Model coefficients (including interaction terms) are exponentiated to obtain
#' odds ratios. Interaction effects are either detected automatically based on
#' the internal coefficient naming convention (":"), or specified manually by
#' the user.
#'
#' @details
#' This function assumes the fitted model was created using
#' \code{glm(..., family = binomial)}, so that coefficients are interpreted on
#' the log-odds scale. Confidence intervals are constructed using the Wald
#' approximation on the log-odds scale and then exponentiated.
#'
#' Interaction terms specified in the model formula using \code{*} are internally
#' represented by \code{:} in the fitted model object. Automatic detection of
#' interaction terms therefore relies on the presence of \code{:} in the
#' coefficient names.
#'
#' @param model A fitted logistic regression model (typically from
#'   \code{glm()} with \code{family = binomial}).
#' @param level Numeric confidence level for the interval. Default is \code{0.95}.
#' @param drop_intercept Logical; should the intercept term be removed from the
#'   output table and forest plot? Default is \code{TRUE}.
#' @param interaction_terms Optional character vector of coefficient names to be
#'   treated as interaction terms. If \code{NULL}, interaction terms are detected
#'   automatically.
#'
#' @return
#' A list with two elements:
#' \describe{
#'   \item{table}{A data frame containing odds ratios, confidence intervals,
#'   p-values, and an indicator for whether each term is an interaction.}
#'   \item{plot}{A \code{ggplot2} object showing a forest plot of odds ratios and
#'   confidence intervals.}
#' }
#'
#' @examples
#' \dontrun{
#' data(mtcars)
#' mtcars$am <- factor(mtcars$am)
#'
#' fit <- glm(
#'   am ~ wt * hp,
#'   data = mtcars,
#'   family = binomial
#' )
#'
#' res <- or_forest(fit)
#' res$table
#' res$plot
#' }
#'
#' @export
#'

or_forest <- function(model,
                      level = 0.95,
                      drop_intercept = TRUE,
                      interaction_terms = NULL) {

  #extracts coefficient table from the fitted model
  #summary(model)$coefficients returns a matrix with rows = terms
  #and columns that contain Estimate, Std. Error, and p values
  sum_obj <- summary(model)$coefficients
  beta <- sum_obj[, "Estimate"]   #log-odds coefficients
  se   <- sum_obj[, "Std. Error"] #standard errors of coefficients
  pval <- sum_obj[, "Pr(>|z|)"]   #Wald test p values
  term_names <- rownames(sum_obj)

  #computing Wald CIs on the log-odds scale
  alpha <- 1 - level
  z_crit <- stats::qnorm(1 - alpha / 2)

  lower_logit <- beta - z_crit * se
  upper_logit <- beta + z_crit * se

  #converting log-odds results into odds ratios results by
  #exponentiating beta and CIs
  odds_ratio <- exp(beta)
  ci_low <- exp(lower_logit)
  ci_high <- exp(upper_logit)

  #identifying interaction terms
  #in R model matrices, interactions appear with ":" in coefficient names
  #users can optionally override the detection by providing interaction_terms
  if (is.null(interaction_terms)) {
    is_interaction <- grepl(":", term_names)
  } else {
    is_interaction <- term_names %in% interaction_terms
  }

  #labels each coefficient as "main" or "interaction" for the table/plot
  term_type <- ifelse(is_interaction, "interaction", "main")

  #assembling the results table
  results <- data.frame(
    term = term_names,
    odds_ratio = odds_ratio,
    ci_low = ci_low,
    ci_high = ci_high,
    p_value = pval,
    term_type = term_type,
    stringsAsFactors = FALSE
  )

  #removing the intercept because it's rarely interpreted as an OR
  if (drop_intercept){
    results <- results[results$term != "(Intercept)", , drop = FALSE]
  }

  #reordering terms so the plot goes in same order as table
  results$term <- factor(results$term, levels = rev(results$term))

  #creation of the forest plot
  #plotting OR on a log10 scale with a reference line at OR=1
  #error bars show the CIs; points show the OR estimate
  forest_plot <- ggplot2::ggplot(
    results,
    ggplot2::aes(x = odds_ratio, y = term)
  ) +
    ggplot2::geom_vline(xintercept = 1, linetype = "dashed") +
    ggplot2::geom_errorbarh(
      ggplot2::aes(xmin = ci_low, xmax = ci_high, colour = term_type),
      height = 0.2
    ) +
    ggplot2::geom_point(ggplot2::aes(colour = term_type)) +
    ggplot2::scale_x_log10() +
    ggplot2::labs(
      x = "Odds Ratio (log scale)",
      y = NULL,
      colour = "Term type",
      title = paste0("Odds Ratios and", round(100*level), "% Confidence Intervals"
    )) +
    ggplot2::theme_bw()

  #finally returns both outputs into a single object
  list(
    table = results,
    plot = forest_plot
  )
}
