context('fix-items-in-bank')

test_that("extract.mirtCAT(person, 'items_in_bank') returns item locations", {
    set.seed(1)
    nitems <- 20
    pars <- data.frame(a1 = rlnorm(nitems, .2, .3), d = rnorm(nitems))
    mod <- generate.mirt_object(pars, '2PL')
    CATdesign <- mirtCAT(mo = mod, criteria = 'MI', design_elements = TRUE)
    CATdesign$person$valid_item[1:3] <- FALSE
    CATdesign <- updateDesign(CATdesign, new_item = 10, new_response = 1)
    # previously returned positions within the valid items (1, 2, ...)
    expect_equal(extract.mirtCAT(CATdesign$person, 'items_in_bank'), setdiff(4:20, 10))
})
