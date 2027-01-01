Design <- setClass(Class = "Design",
                   slots = c(method = 'character',
                             criteria = 'character',
                             criteria_estimator = 'character',
                             classify_type = 'character',
                             classify = 'numeric',
                             classify_alpha = 'numeric',
                             classify_decision = 'character',
                             sprt_alpha = 'numeric',
                             sprt_beta = 'numeric',
                             sprt_lower = 'numeric',
                             sprt_upper = 'numeric',
                             sprt_ab = 'numeric',
                             sprt_type = 'character',
                             delta_thetas = 'numeric',
                             min_SEM = 'numeric',
                             met_SEM = 'logical',
                             met_delta_thetas = 'logical',
                             met_classify = 'logical',
                             min_items = 'integer',
                             max_items = 'integer',
                             items_not_scored = 'integer',
                             stop_now = 'logical',
                             exposure = 'numeric',
                             exposure_type = 'character',
                             weights = 'numeric',
                             KL_delta = 'numeric',
                             start_item = 'integer',
                             preCAT_max_items = 'integer',
                             preCAT_min_items = 'integer',
                             preCAT_criteria = 'character',
                             preCAT_method = 'character',
                             preCAT_response_var = 'logical',
                             CAT_criteria = 'character',
                             CAT_method = 'character',
                             max_time = 'numeric',
                             use_content = 'logical',
                             content = 'factor',
                             content_prop = 'numeric',
                             content_prop_empirical = 'numeric',
                             constraints = 'list',
                             excluded = 'integer',
                             customNextItem = 'function',
                             has.customStop = 'logical',
                             customStop = 'function',
                             customStop_only = 'logical',
                             test_properties = 'data.frame',
                             person_properties = 'data.frame',
                             Update.thetas = 'function',
                             constr_fun = 'function',
                             stage = 'integer',
                             allow_constrain_breaks = 'logical',
                             shadow = 'list'),
                   validity = function(object) return(TRUE)
)

setMethod("initialize", signature(.Object = "Design"),
          function(.Object, method, criteria, nfact, design,
                   start_item, preCAT, nitems){
              Update_thetas <- function(design, person, test){
                  responses2 <- person$responses
                  responses2[design@items_not_scored] <- NA
                  if(person$score){
                      method <- design@method
                      if(last_item(person$items_answered) %in% design@items_not_scored)
                          method <- 'fixed'
                      if(method == 'ML')
                          if(length(unique(na.omit(responses2))) < 2L) 
                              method <- 'MAP'
                      if(method != 'fixed'){
                          if(all(is.na(responses2))){
                              person$Update_thetas(person$thetas,
                                                   person$thetas_SE_history[nrow(person$thetas_SE_history),])
                          } else {
                              suppressWarnings(tmp <- mirt::fscores(test@mo, method=method, response.pattern=responses2,
                                                              theta_lim=test@fscores_args$theta_lim,
                                                              MI = test@fscores_args$MI, quadpts = test@quadpts, 
                                                              mean = test@fscores_args$mean, cov = test@fscores_args$cov,
                                                              QMC=test@fscores_args$QMC, max_theta=test@fscores_args$max_theta,
                                                              custom_den=test@fscores_args$custom_den,
                                                              start = person$thetas, verbose=FALSE))
                              fact_names <- mirt::extract.mirt(test@mo, 'factorNames')
                              if(all(is.finite(tmp[,fact_names, drop=FALSE]))){
                                  person$Update_thetas(tmp[,fact_names, drop=FALSE],
                                                       tmp[,paste0('SE_', fact_names), drop=FALSE])
                              } else {
                                  person$Update_thetas(person$thetas,
                                                       person$thetas_SE_history[nrow(person$thetas_SE_history),])
                              }
                          }
                      } else {
                          person$Update_thetas(person$thetas,
                                               person$thetas_SE_history[nrow(person$thetas_SE_history),])
                      }
                  }
                  invisible()
              }
              
              .Object@method <- method
              .Object@criteria <- criteria
              .Object@criteria_estimator <- 'MAP'
              .Object@classify_type <- 'none'
              .Object@classify_decision <- 'no decision'
              if(criteria %in% c('Drule', 'Trule', 'Erule', 'Wrule', 'Arule')){
                  .Object@criteria_estimator <- 'ML'
              } else if(criteria %in% c('DPrule', 'TPrule', 'EPrule', 'WPrule',
                                        'MEPV', 'APrule')){
                  .Object@criteria_estimator <- 'MAP'
              }
              .Object@CAT_criteria <- criteria
              .Object@CAT_method <- method
              .Object@start_item <- as.integer(start_item)
              if(!all(is.nan(start_item)) && all(.Object@start_item != 1) && criteria == 'seq' && 
                 is.null(design$customNextItem))
                  stop('start_item must equal 1 with seq criteria', call.=FALSE)
              if(nfact > 1L && 
                     !any(criteria %in% c('Drule', 'Trule', 'Wrule', 'KL', 'KLn',
                                          'Erule', 'seq', 'random', 'Arule', 'APrule',
                                          'DPrule', 'TPrule', 'EPrule', 'WPrule')))
                  stop('Selected criteria not valid for multidimensional tests', call.=FALSE)
              .Object@min_SEM <- .3
              .Object@met_SEM <- rep(FALSE, nfact)
              .Object@met_delta_thetas <- rep(FALSE, nfact)
              .Object@met_classify <- rep(FALSE, nfact)
              .Object@weights <- rep(1, nfact)
              .Object@min_items <- 1L
              .Object@max_items <- nitems
              .Object@max_time <- Inf
              .Object@stop_now <- FALSE
              .Object@delta_thetas <- rep(0, nfact)
              .Object@preCAT_min_items <- 0L
              .Object@preCAT_max_items <- 0L
              .Object@preCAT_response_var <- FALSE
              .Object@KL_delta <- 0.1
              .Object@use_content <- FALSE
              .Object@content_prop_empirical <- 1
              .Object@classify <- NaN
              .Object@classify_alpha <- .05
              .Object@exposure <- rep(1, nitems)
              .Object@exposure_type <- 'none'
              .Object@constraints <- list()
              .Object@items_not_scored <- integer(0L)
              .Object@test_properties <- data.frame()
              .Object@person_properties <- data.frame()
              .Object@Update.thetas <- Update_thetas
              .Object@stage <- 2L
              .Object@allow_constrain_breaks <- FALSE
              .Object@sprt_alpha <- .05
              .Object@sprt_beta <- .05
              .Object@sprt_type <- 'composite'
              .Object@has.customStop <- FALSE
              .Object@customStop_only <- FALSE
              if(length(design)){
                  dnames <- names(design)
                  gnames <- design_input_names()
                  if(!all(dnames %in% gnames))
                      stop('The following inputs to design are invalid: ',
                           paste0(dnames[!(dnames %in% gnames)], ' '), call.=FALSE)
                  .Object@shadow <- shadowSetup(design, criteria=criteria, preCAT=preCAT,
                                                nitems=nitems)
                  if(!is.null(design$content) && length(design$content) != nitems &&
                     useShadow(.Object))
                      stop('content vector length not equal to number of items', call.=FALSE)
                  if(!is.null(design$content))
                      .Object@content <- factor(design$content)
                  # content_prop is not required when shadow tests use content_bounds
                  if(!is.null(design$content) && is.null(.Object@shadow$content_bounds)){
                      # content is balanced by the shadow tests rather than the heuristic
                      .Object@use_content <- !useShadow(.Object)
                      if(!mirt:::closeEnough(sum(design$content_prop)-1, -1e-6, 1e-6))
                          stop('content_prop does not sum to 1', call.=FALSE)
                      tmp <- design$content_prop
                      lvls <- levels(.Object@content)
                      if(is.null(names(tmp)) || !setequal(names(tmp), lvls) || anyDuplicated(names(tmp)))
                          stop('content_prop must be a named vector with one element for each unique ',
                               'value in content: ', paste0(lvls, collapse = ', '), call.=FALSE)
                      tmp <- tmp[match(lvls, names(tmp))]
                      .Object@content_prop <- tmp
                      tmp[1L:length(tmp)] <- 0
                      .Object@content_prop_empirical <- tmp
                  }
                  if(!is.null(design$KL_delta))
                      .Object@KL_delta <- design$KL_delta
                  if(!is.null(design$weights)) 
                      .Object@weights <- design$weights
                  if(!is.null(design$min_SEM))
                      .Object@min_SEM <- design$min_SEM
                  if(!is.null(design$delta_thetas))
                      .Object@delta_thetas <- design$delta_thetas
                  if(!is.null(design$min_items))
                      .Object@min_items <- as.integer(design$min_items)
                  if(!is.null(design$max_items))
                      .Object@max_items <- as.integer(design$max_items)
                  # the constraints are only guaranteed to hold for the complete shadow test
                  if(useShadow(.Object) && is.null(design$min_items))
                      .Object@min_items <- .Object@max_items
                  if(!is.null(design$classify)){
                      .Object@classify_type <- 'CI'
                      .Object@classify <- design$classify
                  }
                  if(!is.null(design$sprt_lower) || !is.null(design$sprt_upper)){
                      if(is.null(design$sprt_lower) || is.null(design$sprt_upper))
                          stop('sprt_lower and sprt_upper must both be supplied', call.=FALSE)
                      if(!(length(design$sprt_lower) %in% c(1L, nfact)) ||
                         !(length(design$sprt_upper) %in% c(1L, nfact)))
                          stop('sprt_lower and sprt_upper must be of length 1 or nfact', call.=FALSE)
                      .Object@classify_type <- 'SPRT'
                      .Object@sprt_lower <- design$sprt_lower
                      .Object@sprt_upper <- design$sprt_upper
                  }
                  if(!is.null(design$sprt_alpha))
                      .Object@sprt_alpha <- design$sprt_alpha
                  if(!is.null(design$sprt_beta))
                      .Object@sprt_beta <- design$sprt_beta
                  if(!is.null(design$sprt_type)){
                      if(length(design$sprt_type) != 1L || 
                         !(design$sprt_type %in% c('composite', 'dimension')))
                          stop('sprt_type must be either \'composite\' or \'dimension\'', call.=FALSE)
                      .Object@sprt_type <- design$sprt_type
                  }
                  if(!is.null(design$constr_fun))
                      .Object@constr_fun <- design$constr_fun
                  if(!is.null(design$max_time))
                      .Object@max_time <- design$max_time
                  if(!is.null(design$customUpdateThetas))
                      .Object@Update.thetas <- design$customUpdateThetas
                  if(!is.null(design$allow_constrain_breaks))
                      .Object@allow_constrain_breaks <- design$allow_constrain_breaks
                  if(!is.null(design$test_properties)){
                      .Object@test_properties <- design$test_properties
                      if(nrow(.Object@test_properties) != nitems)
                          stop('test_properties input does not have the same number of rows as items', 
                               call.=FALSE)
                  }
                  if(!is.null(design$person_properties))
                      .Object@person_properties <- design$person_properties
                  if(!is.null(design$classify_CI)){
                      if(design$classify_CI > 1 || design$classify_CI < 0)
                          stop('classify_CI criteria must be between 0 and 1', call.=FALSE)
                      .Object@classify_alpha <- (1 - design$classify_CI)/2
                  }
                  if(!is.null(design$exposure)){
                      if(length(design$exposure) != nitems)
                          stop('exposure vector length not equal to number of items', call.=FALSE)
                      exposure_type <- ifelse(all(design$exposure <= 1 & design$exposure >= 0), 
                                              'SH', 'sample')
                      exposure <- if(exposure_type == 'SH') design$exposure 
                      else as.integer(design$exposure)
                      if(exposure_type == 'sample')
                          if(!all(exposure == design$exposure & exposure >= 1)) 
                              stop('sampling exposure method does not contain integer 
                                   values greater than or equal to 1', call.=FALSE)
                      .Object@exposure <- exposure
                      .Object@exposure_type <- exposure_type
                  }
                  if(!is.null(design$constraints))
                      if(!all(names(design$constraints) %in% 
                              c("independent", "unordered", "ordered", "not_scored", "excluded")))
                          stop('Named element in constraints list not supported', call.=FALSE)
                  if(!is.null(design$constraints$excluded)){
                      .Object@excluded <- as.integer(design$constraints$excluded)
                      design$constraints$excluded <- NULL
                      # excluded items can never be administered, so the bank is smaller
                      .Object@max_items <- min(.Object@max_items,
                                               nitems - length(unique(.Object@excluded)))
                      # a numeric start_item can not be an excluded item. The default
                      # (start_item = 1) moves to the first item that is not excluded
                      is_excluded <- !is.nan(start_item) & start_item %in% .Object@excluded
                      if(any(is_excluded)){
                          if(!all(start_item[is_excluded] == 1L))
                              stop('start_item can not be an item in constraints$excluded',
                                   call.=FALSE)
                          available <- setdiff(seq_len(nitems), .Object@excluded)
                          if(!length(available))
                              stop('All items have been excluded', call.=FALSE)
                          .Object@start_item[is_excluded] <- as.integer(min(available))
                      }
                  }
                  if(!is.null(design$constraints)){
                      if(any(names(design$constraints) == 'not_scored')){
                          .Object@items_not_scored <- 
                              as.integer(design$constraints$not_scored)
                          design$constraints$not_scored <- NULL
                      }
                      nms <- names(design$constraints)
                      design$constraints[nms == 'unordered'] <- 
                          lapply(design$constraints[nms == 'unordered'], 
                             function(x) sample(x, length(x)))
                      nms[nms == 'unordered'] <- 'ordered'
                      names(design$constraints) <- nms
                      .Object@constraints <- design$constraints
                      for(i in seq_len(length(start_item))){
                          if(is.nan(start_item[i])) next
                          pick <- sapply(design$constraints, 
                                         function(x, si) any(x == si),
                                         si=start_item[i])
                          if(any(pick) && 'independent' %in% names(pick)[pick])
                              stop('The first item can not be used in an \'independent\' constraint. 
                              Consider removing the items that will not be used from the test.', 
                                   call.=FALSE)
                      }
                  }
                  if(!is.null(design$customNextItem)){
                      .Object@customNextItem <- design$customNextItem
                      .Object@CAT_criteria <- 'custom'
                      .Object@criteria <- 'custom'
                  }
                  if(!is.null(design[["customStop"]])){
                      .Object@has.customStop <- TRUE
                      .Object@customStop <- design[["customStop"]]
                  }
                  if(!is.null(design$customStop_only)){
                      if(!is.logical(design$customStop_only) || length(design$customStop_only) != 1L ||
                         is.na(design$customStop_only))
                          stop('customStop_only must be a single logical value', call.=FALSE)
                      if(design$customStop_only && is.null(design[["customStop"]]))
                          stop('customStop_only = TRUE requires a customStop function', call.=FALSE)
                      .Object@customStop_only <- design$customStop_only
                  }
              }
              .Object@sprt_ab <- c(log(.Object@sprt_beta/(1 - .Object@sprt_alpha)), 
                                   log((1 - .Object@sprt_beta)/.Object@sprt_alpha))
              if(.Object@use_content && criteria == 'seq')
                  stop('content designs are not supported for seq criteria', call.=FALSE)
              if(length(.Object@min_SEM) != 1L && length(.Object@min_SEM) != nfact)
                  stop('min_SEM criteria is not a suitable length', call.=FALSE)
              if(length(preCAT)){
                  if(!is.null(design$customNextItem))
                      stop('preCAT input not supported when customNextItem function supplied',
                           call.=FALSE)
                  dnames <- names(preCAT)
                  gnames <- c('min_items', 'max_items', 'criteria', 'method', 'response_variance')
                  if(!all(dnames %in% gnames))
                      stop('The following inputs to preCAT are invalid: ',
                           paste0(dnames[!(dnames %in% gnames)], ' '), call.=FALSE)
                  if(is.null(preCAT$max_items))
                      stop('preCAT max_items must be specified', call.=FALSE)
                  else .Object@preCAT_max_items <- as.integer(preCAT$max_items)
                  if(!is.null(preCAT$min_items))
                      .Object@preCAT_min_items <- as.integer(preCAT$min_items)
                  if(is.null(preCAT$method))
                      .Object@preCAT_method <- 'MAP'
                  else .Object@preCAT_method <- preCAT$method
                  if(is.null(preCAT$criteria))
                      .Object@preCAT_criteria <- 'random'
                  else .Object@preCAT_criteria <- preCAT$criteria
                  if(!is.null(preCAT$response_variance)) 
                      .Object@preCAT_response_var <- preCAT$response_variance
                  if(.Object@preCAT_min_items > .Object@preCAT_max_items)
                      stop('preCAT_min_items > preCAT_max_items', call.=FALSE)
                  .Object@criteria <- .Object@preCAT_criteria
                  .Object@method <- .Object@preCAT_method
                  .Object@stage <- 1L
              }
              .Object
          }
)

setGeneric('Update.stop_now', function(.Object, ...) standardGeneric("Update.stop_now"))

setMethod("Update.stop_now", signature(.Object = "Design"),
          function(.Object, person, test){
              nanswered <- sum(!is.na(person$items_answered))
              if(person$score){
                  if(nanswered >= .Object@min_items){
                      diff <- person$thetas_SE_history[nrow(person$thetas_SE_history), ]
                      diff[is.na(diff)] <- Inf
                      if(.Object@classify_type != 'none'){
                          if(.Object@classify_type == 'SPRT'){
                              if(.Object@sprt_type == 'dimension' && test@nfact > 1L){
                                  # separate SPRT for each dimension, varying only that dimension
                                  # while the remaining dimensions are fixed at their current
                                  # estimates. Decisions are retained once made
                                  lower <- rep_len(.Object@sprt_lower, test@nfact)
                                  upper <- rep_len(.Object@sprt_upper, test@nfact)
                                  decision <- person$classify_decision
                                  for(d in which(!.Object@met_classify)){
                                      Theta0 <- Theta1 <- matrix(person$thetas, 1L, test@nfact)
                                      Theta0[1L, d] <- lower[d]
                                      Theta1[1L, d] <- upper[d]
                                      LL_diff <- 
                                          personLogLik(person=person, test=test, Theta=Theta1,
                                                       not_scored=.Object@items_not_scored) - 
                                          personLogLik(person=person, test=test, Theta=Theta0,
                                                       not_scored=.Object@items_not_scored)
                                      if(.Object@stage > 1L && LL_diff < .Object@sprt_ab[1L]){
                                          .Object@met_classify[d] <- TRUE
                                          decision[d] <- 'below cutoff'
                                      } else if(.Object@stage > 1L && LL_diff > .Object@sprt_ab[2L]){
                                          .Object@met_classify[d] <- TRUE
                                          decision[d] <- 'above cutoff'
                                      }
                                  }
                                  person$classify_decision <- decision
                                  if(all(.Object@met_classify)){
                                      .Object@stop_now <- TRUE
                                      person$terminated_early <- TRUE
                                  }
                              } else {
                                  # hypothesized points in the (possibly multidimensional) theta space
                                  LL0 <- personLogLik(person=person, test=test, 
                                                      Theta=matrix(.Object@sprt_lower, 1L, test@nfact),
                                                      not_scored=.Object@items_not_scored)
                                  LL1 <- personLogLik(person=person, test=test, 
                                                      Theta=matrix(.Object@sprt_upper, 1L, test@nfact),
                                                      not_scored=.Object@items_not_scored)
                                  LL_diff <- LL1 - LL0
                                  if(.Object@stage > 1L &&
                                     (LL_diff < .Object@sprt_ab[1L] || LL_diff > .Object@sprt_ab[2L])){
                                      .Object@stop_now <- TRUE
                                      .Object@met_classify <- TRUE
                                      decision <- ifelse(LL_diff < .Object@sprt_ab[1L], 'below cutoff', 'no decision')
                                      decision <- ifelse(LL_diff > .Object@sprt_ab[2L], 'above cutoff', decision)
                                      person$classify_decision <- decision
                                      person$terminated_early <- TRUE
                                  }
                              }
                          } else if(.Object@classify_type == 'CI'){
                              z <- -abs(person$thetas - .Object@classify) / diff
                              .Object@met_classify <- as.vector(z < qnorm(.Object@classify_alpha))
                              if(.Object@stage > 1L && all(.Object@met_classify)){
                                  sig <- z < qnorm(.Object@classify_alpha)
                                  direction <- ifelse((person$thetas - .Object@classify) > 0, 
                                                      'above cutoff', 'below cutoff')
                                  direction[!sig] <- 'no decision'
                                  .Object@stop_now <- TRUE
                                  person$classify_decision <- as.character(direction)
                                  person$terminated_early <- TRUE
                              }
                          }
                      } else {
                          .Object@met_SEM <- diff < .Object@min_SEM
                          if(.Object@stage > 1L && !any(is.nan(diff)) && all(.Object@met_SEM)){ 
                              .Object@stop_now <- TRUE
                              person$terminated_early <- TRUE
                          }
                      }
                      diff2 <- abs(person$thetas_history[nrow(person$thetas_history),] - 
                                       person$thetas_history[nrow(person$thetas_history)-1L,])
                      .Object@met_delta_thetas <- as.vector(diff2 < .Object@delta_thetas)
                      # the estimates are not updated after a not_scored item, so the
                      # (zero) change in theta is not informative
                      if(last_item(person$items_answered) %in% .Object@items_not_scored)
                          .Object@met_delta_thetas[] <- FALSE
                      if(.Object@stage > 1L && all(.Object@met_delta_thetas)){
                          .Object@stop_now <- TRUE
                          person$terminated_early <- TRUE
                      }
                  }
              }
              if(.Object@stage > 1L && nanswered >= .Object@max_items) 
                  .Object@stop_now <- TRUE
              available <- availableItems(person=person, design=.Object)
              if(.Object@max_time <= sum(person$item_time)) .Object@stop_now <- TRUE
              # customStop as an additional stopping rule (default)
              if(.Object@has.customStop && !.Object@customStop_only &&
                 nanswered >= .Object@min_items && !.Object@stop_now){
                  if(callCustomStop(.Object, person=person, test=test)){
                      .Object@stop_now <- TRUE
                      person$terminated_early <- TRUE
                  }
              }
              # don't stop if in the middle of an (un)order constraint
              if(!.Object@allow_constrain_breaks){
                  last_item_loc <- max(which(!is.na(person$items_answered)))
                  last_item <- person$items_answered[last_item_loc]
                  # only (un)ordered sets matter here; unordered sets are stored as 'ordered'
                  ordered_sets <- .Object@constraints[names(.Object@constraints) == 'ordered']
                  for(set in ordered_sets){
                      if(!is.na(nextOrdered(set, last=last_item, available=available)))
                          .Object@stop_now <- FALSE
                  }
              }
              # nothing left to administer (e.g., due to excluded or independent items)
              if(!any(available)) .Object@stop_now <- TRUE
              # customStop as the only stopping rule (stop regardless once the item bank is exhausted)
              if(.Object@has.customStop && .Object@customStop_only)
                  .Object@stop_now <- callCustomStop(.Object, person=person, test=test) || !any(available)
              .Object
          }
)

setGeneric('Next.stage', function(.Object, ...) standardGeneric("Next.stage"))

setMethod("Next.stage", signature(.Object = "Design"),
          function(.Object, person, test, item){
              if(.Object@stage < 2L){
                  if(item >= .Object@preCAT_min_items){
                      if(.Object@preCAT_response_var){
                          suppressWarnings(tmp <- try(mirt::fscores(test@mo, method='ML', 
                                                              max_theta=Inf,
                                                              start=person$thetas,
                                                              response.pattern=person$responses), 
                                                      silent=TRUE))
                          if(all(is.finite(na.omit(tmp[1L, ])))){
                              .Object@criteria <- .Object@CAT_criteria
                              .Object@method <- .Object@CAT_method
                              .Object@min_items <- .Object@min_items + item
                              .Object@max_items <- min(c(.Object@max_items + item,
                                                         test@length - length(unique(.Object@excluded))))
                              .Object@stage <- 2L
                              return(.Object)
                          }
                      }
                      if(item >= .Object@preCAT_max_items){
                          .Object@criteria <- .Object@CAT_criteria
                          .Object@method <- .Object@CAT_method
                          .Object@min_items <- .Object@min_items + item
                          .Object@max_items <- min(c(.Object@max_items + item,
                                                         test@length - length(unique(.Object@excluded))))
                          .Object@stage <- 2L
                          return(.Object)
                      }
                  }
            }
        .Object
        }
)


callCustomStop <- function(design, person, test){
    ret <- design@customStop(person=person, design=design, test=test)
    if(!is.logical(ret) || length(ret) != 1L || is.na(ret))
        stop('customStop() must return a single TRUE or FALSE value', call.=FALSE)
    ret
}
