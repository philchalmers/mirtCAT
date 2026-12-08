default_UI <- function(){

    sessionName <- 'MASTER'
    gui <- .MCE[[sessionName]]$shinyGUI

    # theme = '' uses the built-in mirtCAT style, 'classic' the plain Bootstrap look,
    # and anything else is passed to shinythemes::shinytheme()
    use_default_css <- gui$theme == ''
    theme <- if(!(gui$theme %in% c('', 'classic'))){
        if(requireNamespace("shinythemes", quietly = TRUE)){
            shinythemes::shinytheme(gui$theme)
        } else NULL
    } else NULL

    div(class = if(use_default_css) "mirtcat-app" else NULL,
        fluidPage(theme = theme,

        shiny::withMathJax(),

        tags$head(
            if(use_default_css) tags$style(HTML(default_css())) else NULL,
            tags$style(HTML(gui$css))
        ),

        #  Application title
        if(use_default_css){
            tagList(tags$head(tags$title(gui$title)),
                    div(class = "mirtcat-header", h1(gui$title)))
        } else headerPanel(gui$title),

        div(class = "mirtcat-body",
            sidebarPanel(
                h5(textOutput("currentTime")),
                h5(em(textOutput("itemTime"))),
                if(gui$author != '') h4("Authors:") else NULL,
                if(gui$author != '') h5(gui$author) else NULL,
                div(
                    if(gui$author != '') hr() else NULL,
                    helpText("\n", gui$instructions[1L]),
                    actionButton("Next", gui$instructions[2L])
                )
            ),

            mainPanel(
                div(class = "mirtcat-card",
                    htmlOutput("item_stem_html"),
                    uiOutput("Main")
                )
            )
        )

    )) #end bootstrapPage

}

default_css <- function(){
    file <- system.file("css", "mirtCAT.css", package = "mirtCAT")
    if(file == "") return("")
    paste0(readLines(file, warn = FALSE), collapse = "\n")
}
