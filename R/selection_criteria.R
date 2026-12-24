# each function returns a numeric vector of values, length == nrow(possible_patterns)

MI <- function(which_not_answered, person, test, thetas){
    .Call('ComputeCriteria', test@EIs, person$thetas, which_not_answered, 
          1, 0, person$info_thetas)
}

MEI <- function(which_not_answered, possible_patterns, person, test, row_loc, thetas){
    # expected information: sum_k P_jk(theta) * I_j(theta | responses + (item j = k)),
    # where each possible_patterns row adds one response category k for one item j
    P <- numeric(nrow(possible_patterns))
    for(i in which_not_answered){
        p <- probtrace(test@EIs[[i]], person$thetas)
        P[row_loc == i] <- p
    }
    new_thetas <- possible_pattern_thetas(possible_patterns=possible_patterns, test=test)[ ,'F1', drop=FALSE]
    infos <- numeric(nrow(possible_patterns))
    for(r in seq_len(nrow(possible_patterns)))
        infos[r] <- iteminfo(test@EIs[[ row_loc[r] ]], Theta=new_thetas[r, , drop=FALSE])
    crit <- sapply(which_not_answered, function(i) sum(P[row_loc == i] * infos[row_loc == i]))
    crit
}

MEPV <- function(which_not_answered, possible_patterns, person, test, design, row_loc, thetas){
    P <- numeric(nrow(possible_patterns))
    for(i in which_not_answered){
        p <- probtrace(test@EIs[[i]], person$thetas)
        P[row_loc == i] <- p
    }
    acovstmp <- getAcovs(possible_patterns, thetas=person$thetas, 
                         method = 'EAP', test=test, design=design)
    acovs <- weighted_mat(P=P, mat=acovstmp, row_loc=row_loc, 
                          which_not_answered=which_not_answered)
    crit <- do.call(c, acovs)
    crit
}

MLWI <- function(which_not_answered, person, test, design, thetas, prior = FALSE){
    Theta <- test@ThetaGrid
    LL <- personLogLik(person=person, test=test, Theta=Theta,
                       not_scored=design@items_not_scored)
    Is <- matrix(NA, nrow(Theta), length(which_not_answered))
    for(i in seq_len(nrow(Theta)))
        Is[i, ] <- .Call('ComputeCriteria', test@EIs, Theta[i, ,drop=FALSE], which_not_answered, 
                    1, 0, person$info_thetas)
    Is <- log(Is) + LL
    if(prior) Is <- Is + log(test@density)
    crit <- apply(exp(Is), 2, function(y, x) integrate.xy(x, y), x = Theta)
    crit
}

InfoMats <- function(which_not_answered, person, test, thetas){
    .Call('ComputeCriteriaMats', test@EIs, person$thetas, which_not_answered, 
          person$info_thetas)
}

Drule <- function(which_not_answered, person, test, thetas, prior = FALSE){
    prior_info <- person$info_thetas + if(prior) person$info_thetas_cov else 0
    .Call('ComputeCriteria', test@EIs, person$thetas, which_not_answered, 
                              2, 0, prior_info)
}

Trule <- function(which_not_answered, person, test, design, thetas, prior = FALSE){
    prior_info <- person$info_thetas + if(prior) person$info_thetas_cov else 0
    .Call('ComputeCriteria', test@EIs, person$thetas, which_not_answered, 
          3, design@weights, prior_info)
}

Arule <- function(which_not_answered, person, test, design, thetas, prior = FALSE){
    prior_info <- person$info_thetas + if(prior) person$info_thetas_cov else 0
    .Call('ComputeCriteria', test@EIs, person$thetas, which_not_answered, 
          4, design@weights, prior_info)
}

Wrule <- function(which_not_answered, person, test, design, thetas, prior = FALSE){
    prior_info <- person$info_thetas + if(prior) person$info_thetas_cov else 0
    .Call('ComputeCriteria', test@EIs, person$thetas, which_not_answered, 
          5, design@weights, prior_info)
}

Erule <- function(which_not_answered, person, test, thetas, prior = FALSE){
    prior_info <- person$info_thetas + if(prior) person$info_thetas_cov else 0
    .Call('ComputeCriteria', test@EIs, person$thetas, which_not_answered, 
          6, 0, prior_info)
}

KL <- function(which_not_answered, person, test, delta, thetas, thetas2 = NULL){
    info <- numeric(length(which_not_answered))
    if(is.null(thetas2)){
        for(i in seq_len(length(which_not_answered))){
            ii <- test@EIs[[which_not_answered[i]]]
            p0 <- probtrace(ii, thetas - delta)
            p1 <- probtrace(ii, thetas + delta)
            info[i] <- sum(p1 * (log(p1) - log(p0)))
        }
    } else {
        info <- matrix(0, nrow(thetas2), length(which_not_answered))
        for(i in seq_len(length(which_not_answered))){
            ii <- test@EIs[[which_not_answered[i]]]
            p0 <- probtrace(ii, thetas2)
            p1 <- probtrace(ii, thetas)
            info[,i] <- rowSums(t(p1[1L,] * t(matrix(log(p1), nrow(thetas2), length(p1), byrow=TRUE)
                                          - log(p0))))
        }
    }    
    return(info)
}

IKL <- function(which_not_answered, possible_patterns, person, test, row_loc, delta,
                den=FALSE, thetas){
    Theta <- matrix(seq(as.vector(person$thetas-delta), 
                        as.vector(person$thetas+delta), length.out=test@quadpts))
    LL <- vector('list', nrow(possible_patterns))
    ll <- log(mirt:::computeItemtrace(pars = test@mo@ParObjects$pars,
                                      Theta=Theta, 
                                      itemloc = test@mo@Model$itemloc,
                                      CUSTOM.IND=test@mo@Internals$CUSTOM.IND))
    for(i in seq_len(nrow(possible_patterns))){
        pick <- !is.na(possible_patterns[i,])
        tmp <- test@itemloc2[pick] + possible_patterns[i, pick]
        LL[[i]] <- exp(rowSums(ll[,tmp, drop=FALSE]))
    }
    KLcrit <- KL(which_not_answered=which_not_answered, person=person, 
                 test=test, thetas=thetas, thetas2=Theta, delta=NA)
    dd <- if(den){
        mirt:::mirt_dmvnorm(Theta, test@gp$gmeans, test@gp$gcov)
    } else 1
    # KLcrit has one column (over the Theta grid) per element of which_not_answered
    for(j in seq_along(which_not_answered)){
        pick <- row_loc == which_not_answered[j]
        LL[pick] <- lapply(LL[pick], function(x, C, dd)
            return(x * C * dd), C=KLcrit[, j], dd=dd)
    }
    infos <- weighted_mat(mat=LL, row_loc=row_loc, which_not_answered=which_not_answered)
    crit <- do.call(c, lapply(infos, function(y, x) integrate.xy(x, y), x=Theta))
    return(crit)
}