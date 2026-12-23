context('fix-random-constraints')

set.seed(1)
nitems <- 20
pars <- data.frame(a1 = rlnorm(nitems, .2, .3), d = rnorm(nitems))
mod <- generate.mirt_object(pars, '2PL')
pat <- generate_pattern(mod, Theta = matrix(0))
run <- function(constraints, criteria, ..., design = list())
    mirtCAT(mo = mod, local_pattern = pat, criteria = criteria,
            design = c(list(min_SEM = .001, constraints = constraints), design), ...)$items_answered

test_that('random selection respects independent and ordered sets', {
    for(seed in 1:15){
        set.seed(seed)
        items <- run(list(independent = 5:8, independent = c(5, 12), ordered = c(15, 13, 17)), 'random')
        expect_equal(sum(5:8 %in% items), 1L)
        expect_false(all(c(5, 12) %in% items))
        expect_equal(anyDuplicated(items), 0L)
        expect_equal(items[match(15, items) + 0:2], c(15, 13, 17))
    }
    # default preCAT criteria is random
    for(seed in 1:10){
        set.seed(seed)
        items <- run(list(independent = 2:9, ordered = 15:17), 'MI', preCAT = list(max_items = 8))
        expect_equal(sum(2:9 %in% items), 1L)
        expect_equal(items[match(15, items) + 0:2], 15:17)
    }
})

test_that('independent sets do not exhaust the bank', {
    # previously: 'Ran out of items to administer'
    items <- run(list(independent = 5:7), 'MI')
    expect_equal(length(items), nitems - 2L)
    expect_equal(sum(5:7 %in% items), 1L)
    # the constraint also applies to a selected starting item
    first <- run(list(), 'MI', start_item = 'MI')[1]
    items <- run(list(independent = c(first, 1:3)), 'MI', start_item = 'MI')
    expect_equal(items[1], first)
    expect_false(any(1:3 %in% items))
})

test_that('ordered sets do not repeat or use excluded items', {
    for(crit in c('MI', 'random')){
        set.seed(1)
        # starting within the set previously gave 6, 7, ..., 5, 6, 7
        items <- run(list(ordered = 5:7), crit, start_item = 6)
        expect_equal(items[1:2], 6:7)
        expect_equal(sort(items), 1:nitems)

        items <- run(list(ordered = 5:7, excluded = 6), crit)
        expect_equal(sort(items), setdiff(1:nitems, 6))
        expect_equal(items[match(5, items) + 1], 7)

        # stop at max_items when only excluded items remain in the set
        items <- run(list(ordered = 5:7, excluded = 7), crit, start_item = 6, design = list(max_items = 1))
        expect_equal(items, 6)
    }
})

test_that('customNextItem() still ignores independent sets', {
    nextItem <- function(person, design, test) min(extract.mirtCAT(person, 'items_in_bank'))
    items <- run(list(independent = 5:7), 'MI', design = list(customNextItem = nextItem))
    expect_equal(items, 1:nitems)
})

test_that('findNextItem() does not modify the pool until an item is administered', {
    CATdesign <- mirtCAT(mo = mod, criteria = 'random', design_elements = TRUE,
                         design = list(constraints = list(independent = 5:15)))
    CATdesign <- updateDesign(CATdesign, new_item = 1, new_response = 1)
    set.seed(1)
    for(i in 1:10) findNextItem(CATdesign)
    expect_equal(extract.mirtCAT(CATdesign$person, 'items_in_bank'), 2:nitems)
    CATdesign <- updateDesign(CATdesign, new_item = 5, new_response = 1)
    expect_false(findNextItem(CATdesign) %in% 5:15)
    expect_equal(extract.mirtCAT(CATdesign$person, 'items_in_bank'), c(2:4, 16:nitems))
})
