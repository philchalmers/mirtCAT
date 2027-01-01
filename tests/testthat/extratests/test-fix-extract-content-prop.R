context('fix-extract-content-prop')

test_that('documented design elements can be extracted', {
    set.seed(1)
    nitems <- 20
    mod <- generate.mirt_object(data.frame(a1=rlnorm(nitems, .2, .3), d=rnorm(nitems)), '2PL')
    prop <- c(A=.3, B=.7)
    CATdesign <- mirtCAT(mo=mod, criteria='MI', design_elements=TRUE,
                         design=list(content=rep(c('A', 'B'), each=10), content_prop=prop))
    # previously 'Extracted element could not be found'
    expect_equal(extract.mirtCAT(CATdesign$design, 'content_prop'), prop)

    for(what in c('items_not_scored', 'min_items', 'max_items', 'max_time', 'met_SEM', 
                  'met_delta_thetas', 'met_classify', 'exposure', 'content', 'content_prop', 
                  'test_properties', 'person_properties'))
        expect_error(extract.mirtCAT(CATdesign$design, what), NA, info=what)
})
