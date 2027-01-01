context('fix-start-item-constraint-sets')

test_that('start_item can belong to more than one constraint set', {
    set.seed(1)
    nitems <- 20
    mod <- generate.mirt_object(data.frame(a1=rlnorm(nitems, .2, .3), d=rnorm(nitems)), '2PL')
    pat <- generate_pattern(mod, Theta=matrix(0))
    run <- function(constraints)
        mirtCAT(mo=mod, local_pattern=pat, criteria='MI', start_item=5,
                design=list(max_items=6, constraints=constraints))
    # previously 'the condition has length > 1'
    res <- run(list(ordered=5:7, ordered=c(5, 10)))
    expect_equal(res$items_answered[1:3], 5:7)
    res <- run(list(ordered=5:7, unordered=c(1, 5)))
    expect_equal(res$items_answered[1L], 5L)

    # the independent sets are still checked, in any position
    msg <- 'can not be used in an \'independent\' constraint'
    expect_error(run(list(independent=c(5, 8), ordered=5:7)), msg)
    expect_error(run(list(ordered=5:7, independent=c(5, 8))), msg)
    expect_error(run(list(independent=c(5, 8), independent=c(5, 9))), msg)
    expect_error(run(list(independent=c(5, 8))), msg)
})
