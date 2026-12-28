# Locate the browser used for shinyGUI$fullscreen. Only Chromium-based browsers are
# considered since these share the same kiosk flags and allow the last page to close the window
findKioskBrowser <- function(fullscreen, candidates = kioskBrowsers()){
    if(is.character(fullscreen)){
        if(!file.exists(fullscreen) || dir.exists(fullscreen))
            stop(sprintf('The shinyGUI$fullscreen browser cannot be located: %s', fullscreen),
                 call.=FALSE)
        return(normalizePath(fullscreen))
    }
    found <- candidates[nzchar(candidates) & file.exists(candidates)]
    if(!length(found))
        stop('shinyGUI$fullscreen requires Google Chrome, Microsoft Edge, or Chromium, but none ',
             'could be located. If one is installed then supply the path to its executable instead ',
             'of TRUE, otherwise omit fullscreen to use the default web browser', call.=FALSE)
    unname(found[1L])
}

kioskBrowsers <- function(){
    if(.Platform$OS.type == 'windows'){
        roots <- Sys.getenv(c('ProgramFiles', 'ProgramFiles(x86)', 'ProgramW6432', 'LOCALAPPDATA'))
        roots <- unique(roots[nzchar(roots)])
        c(file.path(roots, 'Google/Chrome/Application/chrome.exe'),
          file.path(roots, 'Microsoft/Edge/Application/msedge.exe'))
    } else if(Sys.info()[['sysname']] == 'Darwin'){
        apps <- c('Google Chrome', 'Microsoft Edge', 'Chromium')
        file.path('/Applications', paste0(apps, '.app'), 'Contents/MacOS', apps)
    } else {
        Sys.which(c('google-chrome', 'google-chrome-stable', 'microsoft-edge',
                    'microsoft-edge-stable', 'chromium', 'chromium-browser'))
    }
}

# A separate profile is required, otherwise a browser that is already running opens the
# address as an ordinary tab and ignores the kiosk flag
kioskArgs <- function(url, profile)
    c('--kiosk', paste0('--user-data-dir=', profile), '--no-first-run',
      '--no-default-browser-check', '--edge-kiosk-type=fullscreen', url)

# returns a function suitable for the launch.browser argument in shiny::runApp()
kioskLauncher <- function(browser, profile){
    force(browser) # otherwise a missing browser is only noticed once the app is running
    force(profile)
    function(url){
        message('Starting a full-screen session. To leave before the test is complete press ',
                if(Sys.info()[['sysname']] == 'Darwin') 'Cmd+Q' else 'Alt+F4')
        # system2() quotes the command itself, but not the arguments
        args <- list(command = browser, args = shQuote(kioskArgs(url, profile)),
                     stdout = FALSE, stderr = FALSE, wait = FALSE)
        # system2() otherwise asks Windows to start the program with a hidden window
        if(.Platform$OS.type == 'windows') args$invisible <- FALSE
        do.call(system2, args)
        invisible(NULL)
    }
}

# the browser may take a moment to release its files. Whatever remains is within tempdir(),
# and is therefore removed when the R session ends
removeKioskProfile <- function(profile, tries = 10L){
    for(i in seq_len(tries)){
        unlink(profile, recursive = TRUE, force = TRUE)
        if(!dir.exists(profile)) break
        Sys.sleep(.2)
    }
    invisible(NULL)
}

closeButton <- function(label)
    tags$button(id = 'mirtcat-close', type = 'button', class = 'btn btn-default',
                onclick = 'window.close()', label)
