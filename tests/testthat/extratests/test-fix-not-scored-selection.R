context('fix-not-scored-selection')

test_that('responses to not_scored items do not influence item selection', {
    set.seed(1)
    pars <- data.frame(a1 = c(1, 1, 1, rlnorm(20, .2, .3)), d = c(0, 0, 0, rnorm(20)))
    mod <- generate.mirt_object(pars, '2PL')
    crit <- function(criteria, resp){
        x <- mirtCAT(mo = mod, criteria = criteria, design_elements = TRUE,
                     design = list(constraints = list(not_scored = 1:3)))
        for(i in seq_along(resp)) x <- updateDesign(x, new_item = i, new_response = resp[i])
        x <- updateDesign(x, new_item = 10, new_response = 1)
        computeCriteria(x, criteria = criteria)[as.character(4:23)]
    }
    # previously the criteria differed, e.g., MEI for item 7 was 0.32 or 0.86
    for(criteria in c('MEI', 'MEPV', 'IKL', 'IKLP', 'IKLn', 'IKLPn'))
        expect_equal(crit(criteria, c(0, 0, 0)), crit(criteria, c(1, 1, 1)), info = criteria)
    # and is the same as not having administered the items
    for(criteria in c('MEI', 'MEPV', 'IKL', 'IKLP'))
        expect_equal(crit(criteria, c(1, 1, 1)), crit(criteria, NULL), info = criteria)
})
