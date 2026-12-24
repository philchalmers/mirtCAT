context('fix-mei-criterion')

test_that('MEI criterion equals the expected information over the next response', {
    set.seed(1)
    nitems <- 20
    pars <- data.frame(a1 = rlnorm(nitems, .2, .3), d = rnorm(nitems))
    mod <- generate.mirt_object(pars, '2PL')
    CATdesign <- mirtCAT(mo = mod, criteria = 'MEI', design_elements = TRUE)
    CATdesign <- updateDesign(CATdesign, new_item = 1, new_response = 1)
    CATdesign <- updateDesign(CATdesign, new_item = 2, new_response = 0)
    CATdesign <- updateDesign(CATdesign, new_item = 3, new_response = 1)
    crit <- computeCriteria(CATdesign, criteria = 'MEI')

    resp <- CATdesign$person$responses
    theta <- CATdesign$person$thetas
    expected <- sapply(1:nitems, function(j){
        ii <- extract.item(mod, j)
        P <- probtrace(ii, theta)
        sum(sapply(0:1, function(k){
            r <- resp
            r[j] <- k
            th <- fscores(mod, response.pattern = r, method = 'EAP')[, 'F1']
            P[k + 1] * iteminfo(ii, matrix(th))
        }))
    })
    expect_equal(unname(crit[4:nitems]), expected[4:nitems], tolerance = 1e-4)
    expect_equal(findNextItem(CATdesign), (4:nitems)[which.max(expected[4:nitems])])

    # polytomous items
    set.seed(2)
    a <- matrix(rlnorm(10, .2, .3))
    d <- matrix(rnorm(10 * 3), 10)
    d <- t(apply(d, 1, sort, decreasing = TRUE))
    colnames(d) <- paste0('d', 1:3)
    mod2 <- generate.mirt_object(data.frame(a1 = a, d), 'graded')
    CATdesign <- mirtCAT(mo = mod2, criteria = 'MEI', design_elements = TRUE)
    CATdesign <- updateDesign(CATdesign, new_item = 1, new_response = 2)
    crit <- computeCriteria(CATdesign, criteria = 'MEI')
    resp <- CATdesign$person$responses
    theta <- CATdesign$person$thetas
    ii <- extract.item(mod2, 5)
    P <- probtrace(ii, theta)
    expected5 <- sum(sapply(0:3, function(k){
        r <- resp
        r[5] <- k
        th <- fscores(mod2, response.pattern = r, method = 'EAP')[, 'F1']
        P[k + 1] * iteminfo(ii, matrix(th))
    }))
    expect_equal(unname(crit[5]), expected5, tolerance = 1e-4)
})
