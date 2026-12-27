context('shadow-simulation')

test_that('shadow tests meet all constraints with little loss in precision', {
    set.seed(1234)
    nitems <- 300
    nfact <- 3
    n <- 200
    # three-dimensional between-item structure, where the items in domain B are the most 
    # discriminating and are therefore overused without content constraints
    dim <- rep(1:nfact, length.out=nitems)
    content <- sample(c('A', 'B', 'C', 'D'), nitems, TRUE)
    a <- matrix(0, nitems, nfact)
    a[cbind(1:nitems, dim)] <- rlnorm(nitems, ifelse(content == 'B', .5, .1), .25)
    colnames(a) <- paste0('a', 1:nfact)
    sigma <- matrix(.5, nfact, nfact)
    diag(sigma) <- 1
    mod <- generate.mirt_object(data.frame(a, d=rnorm(nitems, 0, 1.2)), '2PL',
                                latent_covariance=sigma)
    enemies <- split(sample(nitems, 40), rep(1:10, each=4))
    names(enemies) <- rep('independent', 10)
    Theta <- mirt:::mirt_rmvnorm(n, sigma=sigma)
    pats <- generate_pattern(mod, Theta=Theta)
    bounds <- rbind(A=c(5, 6), B=c(2, 4), C=c(5, 6), D=c(5, 6))

    summarise <- function(res){
        items <- lapply(res, function(x) x$items_answered)
        rates <- tabulate(unlist(items), nitems)/n
        violated <- sapply(items, function(x){
            counts <- table(factor(content[x], rownames(bounds)))
            any(counts < bounds[,1] | counts > bounds[,2]) ||
                any(sapply(enemies, function(e) sum(x %in% e) > 1))
        })
        est <- t(sapply(res, function(x) as.vector(x$thetas)))
        c(violated=mean(violated), RMSE=sqrt(mean((est - Theta)^2)),
          bias=max(abs(colMeans(est - Theta))),
          max_rate=max(rates), unused=mean(rates == 0),
          relaxed=mean(sapply(res, function(x) isTRUE(x$shadow$relaxed))))
    }
    run <- function(...){
        time <- system.time(res <- mirtCAT(mo=mod, local_pattern=pats, criteria='DPrule', 
                                           start_item='DPrule', design=list(max_items=20, ...)))
        c(summarise(res), sec_per_test=time[[3]]/n)
    }
    out <- rbind(
        unconstrained = run(min_items=20),
        constrained = run(content=content, constraints=enemies, shadow=list(content_bounds=bounds)),
        exposure = run(content=content, constraints=enemies,
                       shadow=list(content_bounds=bounds, exposure_max=.25)),
        random = {
            res <- mirtCAT(mo=mod, local_pattern=pats, criteria='random',
                           design=list(max_items=20, content=content, constraints=enemies,
                                       shadow=list(content_bounds=bounds)))
            c(summarise(res), NA)
        })
    print(round(out, 3))
    expect_true(out['unconstrained', 'violated'] > .5)
    expect_true(all(out[-1, 'violated'] == 0))
    expect_equal(out['exposure', 'relaxed'], 0)
    # largest rate over all items, allowing for simulation error in each
    limit <- .25 + qnorm(1 - .01/nitems) * sqrt(.25*.75/n)
    expect_true(out['exposure', 'max_rate'] < limit)
    expect_true(out['constrained', 'max_rate'] > .5)
    expect_true(out['constrained', 'RMSE'] < 1.1*out['unconstrained', 'RMSE'])
    expect_true(out['exposure', 'RMSE'] < out['random', 'RMSE'])
    expect_true(all(out[, 'bias'] < .1))
})
