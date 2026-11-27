prevalence <- function (obs = NULL, model = NULL, event = 1, na.rm = TRUE) {
  # version 1.5 (25 Nov 2026)

  #model_classes_implemented <- c("glm", "gam", "gbm", "randomForest", "bart")
  #if (any(class(obs) %in% model_classes_implemented))  model <- obs  # (in case the user provides unnamed model argument)

  if (!is.null(model)) {
    if (!is.null(obs)) warning("Argument 'obs' ignored in favour of 'model'.")
    obs <- modEvA::mod2obspred(model, obs.only = TRUE)[ , "obs"]
  }

  else if (!is.null(obs)) {
      if (!is.atomic(obs)) stop("'obs' must be an atomic vector or factor.")
      obs <- unlist(obs)
  }

  else stop ("you must provide either 'obs' or 'model'")

  if (!(event %in% obs)) warning("'event' is not among of the values of 'obs'.")
  if(na.rm) obs <- obs[is.finite(obs)]
  sum(obs == event) / length(obs)
}
