context('fix-redisplay-default')

test_that('checkbox and rankselect responses are kept when an item is displayed again', {
    build <- function(type, default){
        q <- list(Type=type, Rendered_Question='', Option.1='A', Option.2='B', Option.3='C')
        obj <- mirtCAT:::buildShinyElements(q, itemnames='Item.1', customTypes=list(),
                                            choiceNames=list(NULL), choiceValues=list(NULL),
                                            default=default)
        as.character(htmltools::tagList(obj$questions[[1L]]))
    }
    # previously none were checked
    html <- build('checkbox', c('A', 'C'))
    expect_equal(lengths(regmatches(html, gregexpr('checked="checked"', html))), 2L)
    expect_false(grepl('checked', build('checkbox', NULL)))

    # previously each box was given all of the rankings
    html <- build('rankselect', c('2', '3', '1'))
    sel <- regmatches(html, gregexpr('value="[0-9]" selected', html))[[1L]]
    expect_equal(sel, sprintf('value="%s" selected', c(2, 3, 1)))
})
