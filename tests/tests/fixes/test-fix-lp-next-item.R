context('fix-lp-next-item')

test_that('findNextItem() with an objective returns valid, unadministered items', {
    set.seed(1)
    nitems <- 40
    pars <- data.frame(a1 = rlnorm(nitems, .2, .3), d = rnorm(nitems))
    mod <- generate.mirt_object(pars, '2PL')
    constr_fun <- function(design, person, test){
        lhs <- matrix(0, 1, 40)
        lhs[1, ] <- 1
        data.frame(lhs, dirs = '>=', rhs = 5)
    }

    # negative objective (e.g., minimizing test length) previously returned item 1 again
    CATdesign <- mirtCAT(mo = mod, criteria = 'MI', design_elements = TRUE,
                         design = list(constr_fun = constr_fun))
    CATdesign <- updateDesign(CATdesign, new_item = 1, new_response = 1)
    obj <- -(1:nitems)/100
    expect_equal(findNextItem(CATdesign, objective = obj, all_index = TRUE), 1:5)
    expect_equal(findNextItem(CATdesign, objective = obj), 2L)

    # excluded items are never selected
    CATdesign <- mirtCAT(mo = mod, criteria = 'MI', design_elements = TRUE, start_item = 40,
                         design = list(constr_fun = constr_fun,
                                       constraints = list(excluded = 1:30)))
    obj <- computeCriteria(CATdesign, criteria = 'MI')
    sol <- findNextItem(CATdesign, objective = obj, all_index = TRUE)
    expect_false(any(sol %in% 1:30))
    nxt <- findNextItem(CATdesign, objective = obj)
    expect_true(nxt %in% 31:40)
    expect_equal(nxt, (31:40)[which.max(obj[31:40])])
})
