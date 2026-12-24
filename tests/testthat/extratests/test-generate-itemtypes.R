context('generate-itemtypes')

quiet <- function(x) suppressMessages(suppressWarnings(x))

# parameters of a mirt model in the format required by generate.mirt_object()
get_pars <- function(sv){
    sv <- sv[sv$item != 'GROUP', ]
    items <- unique(sv$item)
    nms <- unique(sv$parname)
    ret <- matrix(NA, length(items), length(nms), dimnames = list(NULL, nms))
    ret[cbind(match(sv$item, items), match(sv$parname, nms))] <- sv$value
    ret
}

# distinct parameters for each item, in a model constructed by mirt() itself
build <- function(dat, model, itemtype, ...){
    sv <- quiet(mirt(dat, model, itemtype, pars = 'values', ...))
    pick <- which(sv$est & sv$item != 'GROUP' & !(sv$parname %in% c('g', 'u')))
    sv$value[pick] <- sv$value[pick] + seq(-.15, .15, length.out = length(pick))
    sv$value[sv$parname == 'g' & sv$est] <- .2
    sv$value[sv$parname == 'u' & sv$est] <- .9
    list(mod = quiet(mirt(dat, model, itemtype, pars = sv, TOL = NaN, ...)), pars = get_pars(sv))
}

expect_same <- function(mod, mod2, Theta, label){
    expect_equal(extract.mirt(mod2, 'K'), extract.mirt(mod, 'K'), label = label)
    for(i in seq_len(extract.mirt(mod, 'nitems')))
        expect_equal(unname(probtrace(extract.item(mod2, i), Theta)),
                     unname(probtrace(extract.item(mod, i), Theta)), 
                     tolerance = 1e-8, label = paste(label, i))
}

set.seed(8765)
nitems <- 5
theta <- matrix(rnorm(500))
a <- matrix(seq(.8, 1.4, length.out = nitems))
dich <- simdata(a, matrix(seq(-1, 1, length.out = nitems)), itemtype = '2PL', Theta = theta)
poly <- simdata(a, matrix(c(1.5, 0, -1.5), nitems, 3, byrow = TRUE), itemtype = 'graded',
                Theta = theta)
Theta1 <- matrix(seq(-3, 3, length.out = 9))
key <- c(2, 0, 3, 1, 2)

dich_types <- c('Rasch', '1PL', '2PL', '3PL', '3PLu', '4PL', '5PL', 'CLL', 'PC1PL', 'PC2PL',
                'PC3PL', 'ideal', 'monospline', 'spline')
poly_types <- c('Rasch', 'graded', 'gpcm', 'gpcmIRT', 'nominal', 'sequential', 'Tutz', 
                'gsequential', 'monopoly', 'ggum', 'mcm', '2PLNRM', '3PLNRM', '3PLuNRM', '4PLNRM',
                'hcm', 'ghcm', 'alm', 'galm', 'sslm', 'gsslm', 'paralla', 'gparalla')
block_types <- c('grsm', 'grsmIRT', 'rsm')

test_that('objects match those from mirt() for every itemtype', {
    for(type in c(dich_types, paste0(c(poly_types, block_types), '+'))){
        dat <- if(grepl('\\+$', type)) poly else dich
        type <- sub('\\+$', '', type)
        k <- if(grepl('NRM|mcm', type)) key else NULL
        obj <- if(type %in% block_types) 
            build(dat, 1, type, item_args = list(grsm.block = 1:nitems, rsm.block = 1:nitems), key = k)
            else build(dat, 1, type, key = k)
        mod <- generate.mirt_object(obj$pars, type, key = k)
        expect_same(obj$mod, mod, Theta1, type)
        des <- mirtCAT(mo = mod, criteria = 'MI', design_elements = TRUE)
        expect_equal(length(computeCriteria(des, 'MI')), nitems, label = type)
    }
})

test_that('items that need K', {
    for(type in c('btm', 'btmspline', 'poisson', 'negbin', 'cmp')){
        K <- if(type %in% c('btm', 'btmspline')) 4L else 5L
        obj <- build(poly, 1, type)
        expect_error(generate.mirt_object(obj$pars, type), 'supply the K argument')
        expect_same(obj$mod, generate.mirt_object(obj$pars, type, K = K), Theta1, type)
    }
    P <- function(par, Theta, ncat){
        p <- plogis(par[1] * (Theta[, 1] - par[2]))
        cbind(1 - p, p)
    }
    item <- createItem('myitem', par = c(a = 1.3, b = .4), est = c(TRUE, TRUE), P = P)
    mod <- generate.mirt_object(data.frame(a1 = c(1, NA, NA), d = c(0, NA, NA), b = c(NA, NA, 1)),
                                c('2PL', 'myitem', 'myitem'), K = c(NA, 2, 2),
                                customItems = list(myitem = item))
    expect_equal(as.numeric(probtrace(extract.item(mod, 2), Theta1)[, 2]),
                 as.numeric(plogis(1.3 * (Theta1 - .4))))
    expect_equal(as.numeric(probtrace(extract.item(mod, 3), Theta1)[, 2]),
                 as.numeric(plogis(1.3 * (Theta1 - 1))))
})

test_that('mixed item banks and options', {
    # different numbers of categories, including within the same itemtype
    pars <- rbind(c(a1 = 1, d = .5, g = .2, d1 = NA, d2 = NA, d3 = NA, b1 = NA, b2 = NA, b = NA),
                  c(1.2, NA, NA, 1, 0, -1, NA, NA, NA),
                  c(.9, NA, NA, 1, -1, NA, NA, NA, NA),
                  c(1.1, NA, NA, NA, NA, NA, 1, -1, NA),
                  c(1.1, NA, NA, NA, NA, NA, 1, NA, NA),
                  c(NA, NA, NA, NA, NA, NA, NA, NA, -.4))
    mod <- generate.mirt_object(pars, c('3PL', 'graded', 'gpcm', 'grsm', 'grsm', 'CLL'),
                                min_category = c(0, 1, 0, 0, 0, 0))
    expect_equal(extract.mirt(mod, 'K'), c(2, 4, 3, 3, 2, 2))
    expect_equal(extract.mirt(mod, 'mins'), c(0, 1, 0, 0, 0, 0), check.attributes = FALSE)
    cfs <- coef(mod)
    expect_equal(cfs[[1]]['par', c('a1', 'd', 'g', 'u')], c(a1 = 1, d = .5, g = .2, u = 1))
    expect_equal(cfs[[4]]['par', c('b1', 'b2')], c(b1 = 1, b2 = -1))

    mats <- rep(list(cbind(c(0, 1, 2, 3), c(0, 2, 1, 1))), nitems)
    model <- mirt.model('F1 = 1-5\nF2 = 1-5')
    args <- list(gpcm_mats = mats)
    obj <- build(poly, model, 'gpcm', item_args = args)
    expect_same(obj$mod, generate.mirt_object(obj$pars, 'gpcm', item_args = args),
                cbind(Theta1, rev(Theta1) / 2), 'gpcm_mats')

    args <- list(monopoly.k = c(1, 2, 1, 2, 1))
    obj <- build(poly, 1, 'monopoly', item_args = args)
    expect_same(obj$mod, generate.mirt_object(obj$pars, 'monopoly', item_args = args), Theta1, 
                'monopoly.k')

    args <- list(Item_2 = list(link = 'cloglog', direction = 'backward'))
    obj <- build(poly, 1, 'sequential', item_args = args)
    names(args) <- 'Item.2'
    expect_same(obj$mod, generate.mirt_object(obj$pars, 'sequential', item_args = args), Theta1, 'link')

    args <- list(Item_1 = list(fun = 'ns', df = 5))
    obj <- build(dich, 1, 'spline', spline_args = args)
    names(args) <- 'Item.1'
    expect_same(obj$mod, generate.mirt_object(obj$pars, 'spline', spline_args = args), Theta1, 'spline')
})

test_that('multidimensional items', {
    model <- mirt.model('F1 = 1-5\nF2 = 3-5')
    Theta <- cbind(Theta1, rev(Theta1) / 2)
    for(type in c('2PL', 'PC2PL', 'ideal')){
        obj <- build(dich, model, type)
        expect_same(obj$mod, generate.mirt_object(obj$pars, type), Theta, type)
    }
    for(type in c('graded', 'gpcm', 'nominal', 'sequential', 'gsequential', 'PCgraded', 'ggum')){
        obj <- build(poly, model, type)
        expect_same(obj$mod, generate.mirt_object(obj$pars, type), Theta, type)
    }
    sigma <- matrix(c(1, .4, .4, 2), 2)
    mod <- generate.mirt_object(obj$pars, 'ggum', latent_means = c(.5, -.5), latent_covariance = sigma)
    expect_equal(unname(coef(mod, simplify = TRUE)$cov), sigma)
    expect_equal(unname(coef(mod, simplify = TRUE)$means), c(.5, -.5))
})

test_that('invalid inputs', {
    expect_error(generate.mirt_object(data.frame(a1 = 1:2, d1 = 1, d3 = -1), 'graded'),
                 'missing the following parameters: d2')
    expect_error(generate.mirt_object(data.frame(d = 0:1), '2PL'), 'missing the following parameters: a1')
    expect_error(generate.mirt_object(data.frame(a1 = 1:2, d = 0), 'nothing'), 'Unknown itemtype')
    expect_error(generate.mirt_object(data.frame(a1 = 1:2), 'lca'), 'not supported')
    expect_warning(generate.mirt_object(data.frame(a1 = 1:2, d = 0, z = 1), '2PL'), 'were ignored: z')
})

test_that('small item banks', {
    mod <- generate.mirt_object(data.frame(a1 = c(1, 2), d = 0, g = .1), '4PL')
    expect_equal(coef(mod)[[2]]['par', ], c(a1 = 2, d = 0, g = .1, u = 1))
    mod <- generate.mirt_object(data.frame(a1 = 1, d1 = 1, d2 = 0), 'graded')
    expect_equal(extract.mirt(mod, 'K'), 3)
})
