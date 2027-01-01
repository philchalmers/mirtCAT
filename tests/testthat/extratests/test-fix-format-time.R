context('fix-format-time')

test_that('times over one hour include the minutes label', {
    msg <- c('hour ', 'minutes ', 'seconds ', 'and ')
    fmt <- function(x) gsub('\\s+', ' ', mirtCAT:::formatTime(x, msg))
    # previously '1 hour and 5.' with a warning about the unused argument
    expect_warning(out <- fmt(3600 + 5*60 + 10), NA)
    expect_equal(out, '1 hour and 5 minutes .')
    expect_equal(fmt(2*3600), '2 hour and 0 minutes .')
    # unchanged below one hour
    expect_equal(fmt(3599), '59 minutes .')
    expect_equal(fmt(125), '2 minutes and 5 seconds ')
    expect_equal(fmt(0), '0 minutes and 0 seconds ')
})
