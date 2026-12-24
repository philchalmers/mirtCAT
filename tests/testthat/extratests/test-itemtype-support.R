context('itemtype-support')

quiet <- function(x) suppressMessages(suppressWarnings(x))

# expected information from numerical derivatives of the trace lines, which does not
# depend on the information functions in either package
num_info <- function(item, Theta, h = 1e-5){
    Theta <- matrix(Theta, 1L)
    P <- as.numeric(probtrace(item, Theta))
    dP <- sapply(seq_along(Theta), function(j){
        up <- down <- Theta
        up[j] <- up[j] + h
        down[j] <- down[j] - h
        as.numeric(probtrace(item, up) - probtrace(item, down)) / (2*h)
    })
    dP <- matrix(dP, length(P))
    t(dP) %*% (dP / P)
}

check_info <- function(mod, Thetas, label){
    for(i in seq_len(extract.mirt(mod, 'nitems'))){
        item <- extract.item(mod, i)
        for(r in seq_len(nrow(Thetas)))
            expect_equal(unname(mirtCAT:::FI(item, Thetas[r, ])),
                         unname(num_info(item, Thetas[r, ])), tolerance = 1e-5,
                         label = paste0(label, ' item ', i))
    }
}

# item bank with different item parameters, without estimating the model
build <- function(dat, model, itemtype, ...){
    sv <- quiet(mirt(dat, model, itemtype, pars = 'values', ...))
    d <- which(grepl('^(d|b)[0-9]*$', sv$parname) & sv$est)
    sv$value[d] <- sv$value[d] + rep(seq(-.4, .4, length.out = ncol(dat)),
                                     length.out = nrow(sv))[d]
    # spline coefficients all start at 1, which gives flat trace lines
    s <- sv$class == 'spline' & sv$est
    sv$value[s] <- rep(c(-1, -.3, .5, 1.5), length.out = sum(s))
    quiet(mirt(dat, model, itemtype, pars = sv, TOL = NaN, ...))
}

set.seed(4321)
nitems <- 6
Theta <- matrix(rnorm(500))
a <- matrix(seq(.8, 1.6, length.out = nitems))
dich <- simdata(a, matrix(seq(-1, 1, length.out = nitems)), itemtype = '2PL', Theta = Theta)
poly <- simdata(a, matrix(c(1.5, 0, -1.5), nitems, 3, byrow = TRUE), itemtype = 'graded',
                Theta = Theta)

dich_types <- c('Rasch', '1PL', '2PL', '3PL', '3PLu', '4PL', '5PL', 'CLL', 'PC1PL', 'PC2PL',
                'PC3PL', 'ideal', 'monospline', 'spline', 'btm', 'btmspline')
poly_types <- c('graded', 'grsm', 'grsmIRT', 'gpcm', 'gpcmIRT', 'rsm', 'nominal',
                'sequential', 'Tutz', 'gsequential', 'monopoly', 'ggum', 'mcm', '2PLNRM',
                'hcm', 'ghcm', 'alm', 'galm', 'sslm', 'gsslm', 'paralla', 'gparalla')

test_that('information and selection for every categorical itemtype', {
    for(type in c(dich_types, poly_types)){
        dat <- if(type %in% dich_types) dich else poly
        mod <- if(type == '2PLNRM') build(dat + 1, 1, type, key = rep(2, nitems))
            else build(dat, 1, type)
        check_info(mod, matrix(c(-1.3, .2, 1.1)), type)

        pat <- matrix(rep(0:1, length.out = nitems), 1)
        des <- quiet(mirtCAT(mo = mod, criteria = 'MI', start_item = 1, design_elements = TRUE,
                             design = list(min_SEM = .01)))
        for(i in 1:2) des <- quiet(updateDesign(des, new_item = i, new_response = pat[i]))
        th <- des$person$thetas
        info <- sapply(1:nitems, function(i) num_info(extract.item(mod, i), th))
        expect_equal(as.numeric(computeCriteria(des, 'MI')), info, tolerance = 1e-4, label = type)
        expect_equal(as.numeric(findNextItem(des)), (3:nitems)[which.max(info[3:nitems])],
                     label = type)

        # log-likelihood used by MLWI, MPWI, and the SPRT
        grid <- matrix(c(-1, .3, 1.2))
        LL <- rowSums(sapply(1:2, function(i)
            log(probtrace(extract.item(mod, i), grid)[, pat[i] + 1])))
        expect_equal(as.numeric(mirtCAT:::personLogLik(des$person, des$test, grid)), LL,
                     tolerance = 1e-6, label = type)

        for(crit in c('MEI', 'MEPV', 'MLWI', 'MPWI', 'KL', 'IKL', 'IKLP')){
            vals <- quiet(computeCriteria(des, crit, subset = 3:nitems))
            expect_true(all(is.finite(vals)), label = paste(type, crit))
            expect_true(any(vals != 0), label = paste(type, crit))
        }

        # nested-logit responses are supplied as the selected option, starting at 1
        res <- quiet(mirtCAT(mo = mod, local_pattern = pat + (type == '2PLNRM'), criteria = 'MI',
                             start_item = 'MI', design = list(min_SEM = .01)))
        expect_setequal(res$items_answered, 1:nitems)
    }
})

test_that('mixed item banks', {
    dat <- cbind(dich[, 1:4], poly[, 1:4])
    colnames(dat) <- paste0('I', 1:8)
    mod <- build(dat, 1, c('2PL', 'ideal', 'CLL', '3PL', 'grsm', 'graded', 'sequential', 'gpcm'))
    check_info(mod, matrix(c(-1, .5)), 'mixed')
    des <- mirtCAT(mo = mod, criteria = 'MI', start_item = 1, design_elements = TRUE)
    # item order differs from the bank order, and compiled and R trace lines are interleaved
    items <- c(7, 1, 3, 8)
    resp <- c(2, 1, 0, 3)
    for(i in 1:4) des <- quiet(updateDesign(des, new_item = items[i], new_response = resp[i]))
    grid <- matrix(c(-1, .3, 1.2))
    LL <- rowSums(sapply(1:4, function(i)
        log(probtrace(extract.item(mod, items[i]), grid)[, resp[i] + 1])))
    expect_equal(as.numeric(mirtCAT:::personLogLik(des$person, des$test, grid)), LL,
                 tolerance = 1e-6)
})

test_that('multidimensional items', {
    Thetas <- rbind(c(0, .1), c(-1, .5))
    model <- mirt.model('F1 = 1-6
                         F2 = 3-6')
    for(type in c('2PL', 'PC2PL', 'ideal', 'btm')){
        mod <- build(dich, model, type)
        check_info(mod, Thetas, type)
        des <- mirtCAT(mo = mod, criteria = 'Trule', design_elements = TRUE)
        vals <- computeCriteria(des, 'Trule')
        expect_true(all(is.finite(vals) & vals > 0), label = type)
    }
    for(type in c('graded', 'gpcm', 'nominal', 'sequential', 'gsequential', 'PCgraded', 'ggum', 'mcm',
                  'hcm')){
        mod <- build(poly, model, type)
        check_info(mod, Thetas, type)
        res <- quiet(mirtCAT(mo = mod, local_pattern = poly[1, , drop = FALSE], criteria = 'Drule',
                             design = list(min_SEM = .01)))
        expect_setequal(res$items_answered, 1:nitems)
    }

    # trait-specific scoring matrices
    mats <- rep(list(cbind(c(0, 1, 2, 3), c(0, 2, 1, 1))), nitems)
    mod <- build(poly, model, 'gpcm', item_args = list(gpcm_mats = mats))
    check_info(mod, Thetas, 'gpcm_mats')
})

test_that('unsupported items are errors', {
    err <- function(mod, msg)
        expect_error(mirtCAT(mo = mod, criteria = 'MI', design_elements = TRUE), msg)
    err(quiet(mirt(poly, 1, 'poisson', TOL = NaN)), 'fixed set of categories')
    err(quiet(mirt(poly, 1, 'ULL', TOL = NaN)), 'must be positive')
    err(quiet(mirt(dich, 1, 'lca', TOL = NaN)), 'must be continuous')
    P <- function(par, Theta, ncat){
        p <- plogis(par[1] * Theta[, 1] + par[2])
        cbind(1 - p, p)
    }
    myitem <- createItem('myitem', par = c(a = 1, b = 0), est = c(TRUE, TRUE), P = P)
    err(quiet(mirt(dich, 1, c(rep('2PL', 5), 'myitem'), TOL = NaN,
                   customItems = list(myitem = myitem))),
        "Item Item_6 \\(class 'custom'\\)")
})
