context('fix-mirt-parname')

test_that('generate.mirt_object() does not use the deprecated name column', {
    pars <- data.frame(a1 = seq(.8, 1.7, length.out = 10), a2 = seq(1.5, .6, length.out = 10),
                       d = seq(-1, 1, length.out = 10), g = seq(.1, .19, length.out = 10))
    sigma <- matrix(c(1.2, .3, .3, .8), 2)
    # mirt only warns about the column once per session, so also check in a fresh session
    rscript <- file.path(R.home('bin'), 'Rscript')
    code <- paste0("suppressMessages(library(mirtCAT)); options(warn = 2); ",
                   "mo <- generate.mirt_object(data.frame(a1 = 1:3, d = 0), '2PL'); cat('completed')")
    script <- tempfile(fileext = '.R')
    writeLines(c(paste0('.libPaths(', paste0(deparse(.libPaths()), collapse=''), ')'), code), script)
    out <- suppressWarnings(system2(rscript, c('--vanilla', shQuote(script)), stdout = TRUE, stderr = TRUE))
    expect_true(any(grepl('completed', out)), info = paste(out, collapse = '\n'))

    mo <- generate.mirt_object(pars, '3PL', latent_means = c(.5, -.5), latent_covariance = sigma)
    cfs <- coef(mo, simplify = TRUE)
    expect_equal(unname(cfs$items[, c('a1', 'a2', 'd', 'g')]), unname(as.matrix(pars)), tolerance = 1e-6)
    expect_equal(as.numeric(cfs$means), c(.5, -.5))
    expect_equal(unname(cfs$cov[lower.tri(cfs$cov, TRUE)]), sigma[lower.tri(sigma, TRUE)])
})
