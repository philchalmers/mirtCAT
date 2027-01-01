context('fix-native-registration')

test_that('the compiled routines are registered and only available through their symbols', {
    dll <- getLoadedDLLs()[['mirtCAT']]
    routines <- getDLLRegisteredRoutines(dll)$.Call
    expect_setequal(names(routines), c('ComputeCriteria', 'ComputeCriteriaMats', 'ItemInfo'))
    nargs <- vapply(routines, function(x) x$numParameters, integer(1L))
    expect_equal(nargs[['ComputeCriteria']], 6L)
    expect_equal(nargs[['ComputeCriteriaMats']], 4L)
    expect_equal(nargs[['ItemInfo']], 2L)
    # previously TRUE, which is what the CRAN note refers to
    expect_false(unclass(dll)$dynamicLookup)
    skip_if(is.null(unclass(dll)$forceSymbols))
    expect_true(unclass(dll)$forceSymbols)
})
