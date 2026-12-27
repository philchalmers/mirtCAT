# Shadow testing (van der Linden & Reese, 1998; van der Linden, 2005). Before each item is
# selected a complete test of length max_items is assembled which contains all items
# administered so far, satisfies every constraint, and maximizes the sum of the selection
# criteria over the remaining items. The best free item in this test is administered.

# parse the design$shadow input. Returns an empty list when shadow testing is not used
shadowSetup <- function(design, criteria, preCAT, nitems){
    shadow <- design$shadow
    if(is.null(shadow) || identical(shadow, FALSE)) return(list())
    if(isTRUE(shadow)) shadow <- list()
    if(!is.list(shadow))
        stop('shadow must be TRUE, FALSE, or a list', call.=FALSE)
    if(length(shadow) && (is.null(names(shadow)) ||
                          !all(names(shadow) %in% c('content_bounds', 'exposure_max'))))
        stop('shadow list only supports the named elements content_bounds and exposure_max',
             call.=FALSE)
    if(is.null(design$max_items))
        stop('Shadow testing requires the test length to be specified in max_items', call.=FALSE)
    if(criteria == 'seq')
        stop('Shadow testing requires an adaptive selection criteria', call.=FALSE)
    if(!is.null(design$customNextItem))
        stop('Shadow testing can not be combined with customNextItem', call.=FALSE)
    if(isTRUE(design$customStop_only))
        stop('Shadow testing can not be combined with customStop_only', call.=FALSE)
    if(length(preCAT))
        stop('Shadow testing can not be combined with preCAT', call.=FALSE)
    if(design$max_items > nitems - length(unique(design$constraints$excluded)))
        stop('max_items is larger than the number of available items', call.=FALSE)
    if(!is.null(shadow$content_bounds)){
        if(is.null(design$content))
            stop('content_bounds requires the content input', call.=FALSE)
        bounds <- as.matrix(shadow$content_bounds)
        lvls <- levels(factor(design$content))
        if(!is.numeric(bounds) || ncol(bounds) != 2L || anyNA(bounds) ||
           any(bounds[,1L] > bounds[,2L]))
            stop('content_bounds must have two numeric columns containing the minimum and ',
                 'maximum number of items', call.=FALSE)
        if(is.null(rownames(bounds)) || anyDuplicated(rownames(bounds)) ||
           !setequal(rownames(bounds), lvls))
            stop('content_bounds must have one named row for each unique value in content: ',
                 paste0(lvls, collapse = ', '), call.=FALSE)
        shadow$content_bounds <- bounds[lvls, , drop=FALSE]
    }
    r <- shadow$exposure_max
    if(!is.null(r)){
        if(!is.numeric(r) || length(r) != 1L || is.na(r) || r <= 0 || r > 1)
            stop('exposure_max must be a single value between 0 and 1', call.=FALSE)
        if(!is.null(design$exposure) && all(design$exposure <= 1))
            stop('exposure_max can not be combined with exposure probabilities', call.=FALSE)
        if(r * (nitems - length(unique(design$constraints$excluded))) < design$max_items)
            stop('exposure_max is too small: at least max_items divided by the number of ',
                 'available items is required', call.=FALSE)
    }
    shadow$active <- TRUE
    shadow$has_constr_fun <- !is.null(design$constr_fun)
    shadow
}

useShadow <- function(design) isTRUE(design@shadow$active)

# running totals across examinees, used to update the item eligibility probabilities
shadowCounter <- function(nitems){
    counter <- new.env(parent = emptyenv())
    counter$administered <- counter$eligible <- numeric(nitems)
    counter
}

# item-eligibility probabilities (van der Linden & Veldkamp, 2004)
eligibilityProb <- function(design, nitems){
    if(design@exposure_type == 'SH') return(design@exposure)
    r <- design@shadow$exposure_max
    counter <- design@shadow$counter
    if(is.null(r) || is.null(counter)) return(rep(1, nitems))
    ret <- rep(1, nitems)
    pick <- counter$administered > 0
    ret[pick] <- pmin(1, r * counter$eligible[pick] / counter$administered[pick])
    ret
}

# eligibility is decided once per examinee, before the first item is selected
drawEligibility <- function(person, design, nitems){
    if(length(person$shadow)) return(invisible())
    prob <- eligibilityProb(design, nitems)
    eligible <- rep(TRUE, nitems)
    if(any(prob < 1)){
        u <- runif(nitems)
        # (un)ordered sets are administered together, so they share the same draw
        for(set in design@constraints[names(design@constraints) == 'ordered'])
            u[set] <- u[set[1L]]
        eligible <- u < prob
    }
    person$shadow <- list(eligible=eligible, eligibility_prob=prob, relaxed=FALSE, tests=list())
    invisible()
}

updateShadowCounter <- function(person, design){
    counter <- design@shadow$counter
    if(is.null(counter)) return(invisible())
    items <- as.integer(na.omit(person$items_answered))
    counter$administered[items] <- counter$administered[items] + 1
    # all items count as eligible when the eligibility constraints had to be dropped
    counter$eligible <- counter$eligible + (person$shadow$eligible | person$shadow$relaxed)
    invisible()
}

# constraints over the complete item bank, one row per constraint
shadowConstraints <- function(person, design, test){
    nitems <- test@length
    lhs <- list(rep(1, nitems))
    dirs <- '=='
    rhs <- design@max_items
    add <- function(items, dir, value, coef = 1){
        row <- numeric(nitems)
        row[items] <- coef
        lhs[[length(lhs) + 1L]] <<- row
        dirs <<- c(dirs, dir)
        rhs <<- c(rhs, value)
    }
    if(length(design@content)){
        bounds <- design@shadow$content_bounds
        if(is.null(bounds)){
            n <- design@content_prop * design@max_items
            bounds <- cbind(floor(n + 1e-8), ceiling(n - 1e-8))
        }
        for(i in seq_len(nrow(bounds))){
            pick <- which(design@content == levels(design@content)[i])
            add(pick, '>=', bounds[i, 1L])
            add(pick, '<=', bounds[i, 2L])
        }
    }
    for(i in seq_along(design@constraints)){
        set <- design@constraints[[i]]
        if(names(design@constraints)[i] == 'independent'){
            add(set, '<=', 1)
        } else {
            # sets are selected all together or not at all
            set <- setdiff(set, design@excluded)
            for(j in set[-1L]) add(c(set[1L], j), '==', 0, coef=c(1, -1))
        }
    }
    lhs <- do.call(rbind, lhs)
    if(design@shadow$has_constr_fun){
        user <- design@constr_fun(person=person, test=test, design=design)
        if(ncol(user) != nitems + 2L)
            stop('constr_fun() does not have nitem + 2 columns', call.=FALSE)
        lhs <- rbind(lhs, unname(as.matrix(user[, 1L:nitems, drop=FALSE])))
        dirs <- c(dirs, as.character(user[, nitems + 1L]))
        rhs <- c(rhs, user[, nitems + 2L])
    }
    list(lhs=lhs, dirs=dirs, rhs=rhs)
}

# returns the free items in the optimal shadow test, or NULL if no test exists.
# Only the free items are passed to the solver; administered items move to the rhs
solveShadow <- function(objective, constraints, administered, free, ...){
    rhs <- constraints$rhs - rowSums(constraints$lhs[, administered, drop=FALSE])
    lhs <- constraints$lhs[, free, drop=FALSE]
    dirs <- constraints$dirs
    empty <- rowSums(lhs != 0) == 0
    ok <- ifelse(dirs %in% c('<=', '<'), rhs >= 0, ifelse(dirs %in% c('>=', '>'), rhs <= 0, rhs == 0))
    if(!all(ok[empty])) return(NULL)
    if(!length(free)) return(integer(0L))
    # the number of free items is fixed, therefore shifting and scaling the objective does not
    # change the solution. This avoids tolerance problems in the solver
    objective[!is.finite(objective)] <- min(objective[is.finite(objective)], 0)
    objective <- objective - min(objective)
    if(max(objective) > 0) objective <- objective / max(objective)
    out <- lp(direction = 'max', objective, const.mat=lhs[!empty, , drop=FALSE],
              const.dir=dirs[!empty], const.rhs=rhs[!empty], all.bin=TRUE, ...)
    if(out$status != 0L) return(NULL)
    free[out$solution > .5]
}

shadowError <- function()
    stop('No shadow test satisfies all of the constraints. Check max_items, content, ',
         'constraints, and constr_fun', call.=FALSE)

findNextShadowItem <- function(person, test, design, subset = NULL, all_index = FALSE,
                               objective = NULL, ...){
    nitems <- test@length
    administered <- as.integer(na.omit(person$items_answered))
    if(length(administered) >= design@max_items) return(NA_integer_)
    drawEligibility(person, design=design, nitems=nitems)
    available <- availableItems(person=person, design=design)
    if(!is.null(subset)) available[-subset] <- FALSE
    if(is.null(objective)){
        objective <- numeric(nitems)
        objective[available] <- if(design@criteria == 'random') runif(sum(available))
            else findNextCATItem(person=person, test=test, design=design, start=FALSE,
                                 subset=which(available), values=TRUE)
    }
    constraints <- shadowConstraints(person=person, design=design, test=test)
    solve_for <- function(free)
        solveShadow(objective[free], constraints=constraints, administered=administered,
                    free=free, ...)
    state <- person$shadow
    items <- if(state$relaxed) NULL else solve_for(which(available & state$eligible))
    if(is.null(items) && (state$relaxed || !all(state$eligible))){
        # ineligible items are allowed when no shadow test exists without them
        state$relaxed <- TRUE
        items <- solve_for(which(available))
    }
    if(is.null(items)) shadowError()
    state$tests[[length(administered) + 1L]] <- sort(c(administered, items))
    person$shadow <- state
    items <- items[order(objective[items], decreasing=TRUE)]
    if(all_index) return(items)
    n <- if(design@exposure_type == 'sample')
        min(design@exposure[length(administered) + 1L], length(items)) else 1L
    item <- if(n > 1L) items[sample.int(n, 1L)] else items[1L]
    as.integer(constrainItem(item, person=person, design=design))
}

# first item for the nth examinee, using the criteria supplied to start_item
startShadowItem <- function(person, test, design, n = 1L){
    design@criteria <- design@shadow$start_criteria[n]
    findNextCATItem(person=person, test=test, design=design, start=FALSE)
}

# confirm that a shadow test exists before the session begins. Item exposure is not
# considered because these constraints can be dropped
checkShadow <- function(person, design, test, start_item){
    constraints <- shadowConstraints(person=person, design=design, test=test)
    for(item in unique(start_item)){
        item <- item[!is.na(item)]
        free <- setdiff(seq_len(test@length), c(design@excluded, item))
        items <- solveShadow(numeric(length(free)), constraints=constraints,
                             administered=item, free=free)
        if(is.null(items)) shadowError()
    }
    invisible()
}
