context('simulation-recovery')

# 2PL bank with difficulties spread over the range of the trait
make_bank <- function(nitems){
    a <- rlnorm(nitems, .2, .3)
    b <- runif(nitems, -3, 3)
    generate.mirt_object(data.frame(a1 = a, d = -a * b), '2PL')
}

test_that('trait estimates are recovered and min_SEM is calibrated', {
    set.seed(1234)
    mod <- make_bank(150)
    Theta <- matrix(rnorm(500))
    pats <- generate_pattern(mod, Theta = Theta)
    res <- mirtCAT(mo = mod, local_pattern = pats, criteria = 'MI', start_item = 'MI',
                   method = 'EAP', design = list(min_SEM = .3))
    est <- sapply(res, function(x) as.numeric(x$thetas))
    SE <- sapply(res, function(x) x$thetas_SE_history[nrow(x$thetas_SE_history), 1])
    expect_true(all(SE < .3))
    expect_true(abs(mean(est - Theta)) < .05)
    # the reported standard errors describe the actual estimation error
    expect_equal(sqrt(mean((est - Theta)^2)) / sqrt(mean(SE^2)), 1, tolerance = .1)
})

test_that('SPRT error rates are close to their nominal values', {
    set.seed(4321)
    mod <- make_bank(200)
    n <- 300
    Theta <- matrix(rep(c(-.5, .5), each = n))
    pats <- generate_pattern(mod, Theta = Theta)
    res <- mirtCAT(mo = mod, local_pattern = pats, criteria = 'MI', start_item = 'MI',
                   design = list(sprt_lower = -.5, sprt_upper = .5, 
                                 sprt_alpha = .05, sprt_beta = .05))
    decision <- sapply(res, function(x) x$classification)
    # nominal rate of .05, plus three simulation standard errors
    limit <- .05 + 3 * sqrt(.05 * .95 / n)
    expect_true(mean(decision[1:n] != 'below cutoff') < limit)
    expect_true(mean(decision[n + 1:n] != 'above cutoff') < limit)
})
