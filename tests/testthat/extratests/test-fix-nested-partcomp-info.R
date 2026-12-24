context('fix-nested-partcomp-info')

# all item information matrices should agree with mirt
check_info <- function(mod, Thetas){
    for(i in seq_len(extract.mirt(mod, 'nitems'))){
        item <- extract.item(mod, i)
        for(r in seq_len(nrow(Thetas))){
            Theta <- Thetas[r, , drop=FALSE]
            expect_equal(as.numeric(mirtCAT:::FI(item, Theta)),
                         as.numeric(iteminfo(item, Theta, multidim_matrix = TRUE)),
                         tolerance = 1e-5)
        }
    }
}

test_that('nested-logit information is used in item selection', {
    dat <- SAT12
    dat[dat == 8] <- NA
    dat <- na.omit(dat)[, 1:12]
    key <- c(1,4,5,2,3,1,2,1,3,1,2,4)
    for(type in c('2PLNRM', '4PLNRM')){
        sv <- suppressMessages(mirt(dat, 1, type, key = key, pars = 'values'))
        mod <- suppressMessages(mirt(dat, 1, type, key = key, pars = sv, TOL = NaN))
        check_info(mod, matrix(c(-1.5, 0, 1)))
    }
    mod2 <- suppressMessages(mirt(dat, mirt.model('F1 = 1-12\n F2 = 1-6'), '3PLNRM', key = key, TOL = NaN))
    check_info(mod2, rbind(c(0, 0), c(-1, .5)))

    # previously selected 1, 2, 3, ...
    mod <- suppressMessages(suppressWarnings(
        mirt(dat, 1, '2PLNRM', key = key, verbose = FALSE, technical = list(NCYCLES = 15))))
    CATdesign <- mirtCAT(mo = mod, criteria = 'MI', design_elements = TRUE, start_item = 'MI')
    info <- sapply(1:12, function(i) iteminfo(extract.item(mod, i), 0))
    expect_equal(as.numeric(computeCriteria(CATdesign, criteria = 'MI')), info, tolerance = 1e-5)
    expect_equal(as.numeric(findNextItem(CATdesign)), which.max(info))
    expect_silent(computeCriteria(CATdesign, criteria = 'MI'))
})

test_that('partially compensatory information is used in item selection', {
    set.seed(1)
    nitems <- 12
    pars <- data.frame(a1 = rlnorm(nitems, .2, .3), a2 = rlnorm(nitems, .2, .3),
                       d1 = rnorm(nitems, 1), d2 = rnorm(nitems, 1), g = .15, u = .95)
    mod <- generate.mirt_object(pars, 'PC2PL')
    expect_equal(as.numeric(coef(mod)[[1]][, 'u']), .95, tolerance = 1e-6)
    check_info(mod, rbind(c(0, 0), c(-1, .5), c(2, 1)))

    pat <- generate_pattern(mod, Theta = matrix(c(0, 0), 1))
    for(crit in c('Drule', 'DPrule', 'Trule')){
        res <- mirtCAT(mo = mod, local_pattern = pat, criteria = crit, start_item = 1,
                       design = list(min_SEM = .01))
        # previously 1:12
        expect_false(identical(res$items_answered, 1:12))
        expect_setequal(res$items_answered, 1:12)
    }
})
