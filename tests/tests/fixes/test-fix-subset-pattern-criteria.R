context('fix-subset-pattern-criteria')

test_that('subset works with the MEI, MEPV, and IKL criteria', {
    set.seed(1)
    nitems <- 30
    pars <- data.frame(a1 = rlnorm(nitems, .2, .3), d = rnorm(nitems))
    mod <- generate.mirt_object(pars, '2PL')
    CATdesign <- mirtCAT(mo = mod, criteria = 'MI', design_elements = TRUE)
    CATdesign <- updateDesign(CATdesign, new_item = 1, new_response = 1)
    CATdesign <- updateDesign(CATdesign, new_item = 2, new_response = 0)
    for(crit in c('MEI', 'MEPV', 'IKL', 'IKLP', 'IKLn', 'IKLPn')){
        # previously: subscript out of bounds
        vals <- computeCriteria(CATdesign, criteria = crit, subset = 20:25)
        expect_equal(names(vals), as.character(20:25))
        # (MEI values are only invariant to the subset once MEI is computed per item;
        #  see the fix/mei-criterion branch)
        if(crit != 'MEI'){
            all_vals <- computeCriteria(CATdesign, criteria = crit)
            expect_equal(vals, all_vals[as.character(20:25)], tolerance = 1e-6)
        }
        nxt <- findNextItem(CATdesign, criteria = crit, subset = 20:25)
        expect_true(nxt %in% 20:25)
    }
})
