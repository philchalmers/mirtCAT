context('fix-met-delta-thetas')

test_that("extract.mirtCAT(design, 'met_delta_thetas') works", {
    set.seed(1)
    nitems <- 20
    pars <- data.frame(a1 = rlnorm(nitems, .2, .3), d = rnorm(nitems))
    mod <- generate.mirt_object(pars, '2PL')
    CATdesign <- mirtCAT(mo = mod, criteria = 'MI', design_elements = TRUE,
                         design = list(delta_thetas = 10))
    CATdesign <- updateDesign(CATdesign, new_item = 1, new_response = 1)
    # previously: no slot of name "met_delta_theta"
    expect_equal(extract.mirtCAT(CATdesign$design, 'met_delta_thetas'), TRUE)
    expect_equal(extract.mirtCAT(CATdesign$design, 'met_delta_theta'), TRUE)
})
