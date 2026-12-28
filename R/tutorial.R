# Practice items presented before the test begins (preCAT$tutorial). These are kept separate from
# the item bank, therefore they do not require parameters and have no effect on the test itself

emptyTutorial <- function()
    data.frame(item = integer(0L), response = character(0L), correct = logical(0L), 
               attempts = integer(0L), seconds = numeric(0L), stringsAsFactors = FALSE)

tutorialSetup <- function(preCAT, shinyGUI, customTypes){
    df <- preCAT[['tutorial']]
    if(!is.data.frame(df) || !nrow(df))
        stop('tutorial must be a data.frame with at least one row', call.=FALSE)
    if(is.null(df$Question) || is.null(df$Type))
        stop('tutorial requires the columns Question and Type', call.=FALSE)
    nitems <- nrow(df)
    AnswerFuns <- preCAT[['tutorial_AnswerFuns']]
    if(is.null(AnswerFuns)) AnswerFuns <- vector('list', nitems)
    if(!is.list(AnswerFuns) || length(AnswerFuns) != nitems)
        stop('tutorial_AnswerFuns must be a list with one element for each row in tutorial', call.=FALSE)
    items <- setupItems(df=df, shinyGUI=shinyGUI['stem_default_format'], customTypes=customTypes,
                        Names=paste0('Practice.', seq_len(nitems)))
    answers <- if(is.null(items$item_answers)) as.list(rep(NA, nitems)) else unname(items$item_answers)
    scored <- vapply(AnswerFuns, is.function, logical(1L)) | !vapply(answers, anyNA, logical(1L))
    mastery <- items$df$Mastery
    mastery <- if(is.null(mastery)) rep(FALSE, nitems) else as.logical(mastery) %in% TRUE
    if(any(mastery & !scored))
        stop('tutorial items using Mastery require an answer. See row: ', 
             paste0(which(mastery & !scored), collapse=', '), call.=FALSE)
    feedback <- items$df$Feedback
    feedback <- if(is.null(feedback)) rep('', nitems) else ifelse(is.na(feedback), '', feedback)
    items$shinyGUI$stem_locations <- items$df$Stem
    gui <- ShinyGUI$new(questions=items$questions, df=items$df, shinyGUI=items$shinyGUI, 
                        adaptive=FALSE, CustomTypes=customTypes, Timer=items$Timer)
    list(gui=gui, answers=answers, AnswerFuns=AnswerFuns, scored=scored, mastery=mastery, 
         feedback=feedback, done=FALSE)
}

# Has the test itself yet to begin? Resumed sessions with administered items are past this point
inTutorial <- function(session)
    length(session$tutorial) > 0L && !session$tutorial$done && 
        all(is.na(session$person$items_answered))

# Page to display given the current click, or NULL once the test should begin. The stages are the 
# 'item', the 'feedback' to its response (if any), and the 'end' page after the last item
tutorialPage <- function(input, click, sessionName){
    session <- .MCE[[sessionName]]
    tut <- session$tutorial
    on.exit(session$tutorial <- tut)
    show <- function(message = NULL, response = NULL)
        tutorialItem(tut, sessionName=sessionName, message=message, response=response)
    begin <- function(item){
        tut$item <<- item
        tut$stage <<- if(item > length(tut$gui$questions)) 'end' else 'item'
        tut$click <<- click
        tut$shown <<- tut$item_shown <<- Sys.time()
        tut$attempts <<- 0L
        if(tut$stage == 'item') return(show())
        if(session$shinyGUI$begin_message != '') return(list(h5(session$shinyGUI$begin_message)))
        tut$done <<- TRUE
        NULL
    }
    
    # first page, or the first unanswered item when the session was resumed
    if(is.null(tut$stage)) return(begin(nrow(session$person$tutorial) + 1L))
    
    item <- tut$item
    since <- function(x) as.numeric(Sys.time() - x, units='secs')
    response <- if(tut$stage != 'end') tutorialResponse(input, tut) else NULL
    limit <- if(tut$stage == 'item') tut$gui$timer[item] else 0
    timed_out <- limit > 0 && since(tut$item_shown) >= limit - .05
    if(!timed_out && (click == tut$click || since(tut$shown) < session$shinyGUI$time_before_answer)){
        # not a (deliberate) click, so nothing changes
        tut$click <- click
        return(switch(tut$stage, item = show(response=response), 
                      feedback = show(message=tut$message, response=response),
                      end = list(h5(session$shinyGUI$begin_message))))
    }
    tut$click <- click
    tut$shown <- Sys.time()
    if(tut$stage == 'feedback') return(begin(item + 1L))
    if(tut$stage == 'end'){
        tut$done <- TRUE
        return(NULL)
    }
    
    type <- tut$gui$df$Type[item]
    duplicated_ranks <- type == 'rankselect' && anyDuplicated(response)
    if(!timed_out && (duplicated_ranks || (is.null(response) && type != 'none' &&
                                           tut$gui$df$Forced[item] == 'TRUE')))
        return(show(message=tutorialAlert(if(duplicated_ranks) 
            'Please provide unique rankings for each response.' else session$shinyGUI$response_msg),
            response=response))
    tut$attempts <- tut$attempts + 1L
    correct <- tutorialCorrect(response, tut)
    if(!timed_out && tut$mastery[item] && !correct)
        return(show(message=tutorialAlert(session$shinyGUI$incorrect), response=response))
    
    session$person$tutorial <- rbind(session$person$tutorial, 
        data.frame(item=item, correct=correct, attempts=tut$attempts, 
                   response=if(is.null(response)) NA_character_ else paste0(response, collapse='; '),
                   seconds=since(tut$item_shown), stringsAsFactors=FALSE)[names(emptyTutorial())])
    if(session$shinyGUI$temp_file != '') saveRDS(session$person, session$shinyGUI$temp_file)
    
    tut$message <- tutorialFeedback(correct, explanation=tut$feedback[item], 
                                    msg=session$shinyGUI$feedback_msg)
    if(is.null(tut$message)) return(begin(item + 1L))
    tut$stage <- 'feedback'
    show(message=tut$message, response=response)
}

# current response to the practice item, or NULL when there is none
tutorialResponse <- function(input, tut){
    item <- tut$item
    name <- paste0('Practice.', item)
    type <- tut$gui$df$Type[item]
    if(type == 'rankselect'){
        n <- length(tut$gui$questions[[item]])
        name <- c(name, if(n > 1L) paste0(name, '_', 2L:n))
    }
    ret <- unlist(lapply(name, function(x) isolate(input[[x]])))
    if(type != 'slider') ret <- as.character(ret)
    if(length(ret) < length(name) || (type != 'checkbox' && any(ret == ''))) return(NULL)
    ret
}

# NA if the item has no answer. All of the answers are required for checkboxes and, in their order, 
# for rankings, while the remaining types require one of the answers
tutorialCorrect <- function(response, tut){
    item <- tut$item
    if(!tut$scored[item]) return(NA)
    if(is.null(response)) return(FALSE)
    response <- as.character(response)
    if(is.function(tut$AnswerFuns[[item]]))
        return(isTRUE(as.logical(tut$AnswerFuns[[item]](response))))
    answers <- as.character(tut$answers[[item]])
    switch(tut$gui$df$Type[item], 
           checkbox = setequal(response, answers),
           rankselect = identical(response, answers),
           all(response %in% answers))
}

tutorialAlert <- function(msg) 
    HTML(paste0("<p class='mirtcat-alert' style='color:red;'><em>", msg, "</em></p>"))

# NULL when there is nothing to tell the respondent
tutorialFeedback <- function(correct, explanation, msg){
    verdict <- if(is.na(correct)) '' else msg[if(correct) 1L else 2L]
    if(verdict == '' && explanation == '') return(NULL)
    div(class = paste('mirtcat-feedback', if(!is.na(correct)) if(correct) 'correct' else 'incorrect'),
        if(verdict != '') tags$strong(verdict), HTML(explanation))
}

# The response is retained when an item is displayed again, though can not be passed to customTypes. 
# Nothing can be changed once the feedback is shown
tutorialItem <- function(tut, sessionName, message, response){
    item <- tut$item
    gui <- tut$gui
    question <- gui$questions[[item]]
    if(!is.null(response) && !(gui$df$Type[item] %in% names(gui$customTypes))){
        question <- buildShinyElements(questions=lapply(gui$df, function(x) x[item]), 
                                       itemnames=paste0('Practice.', item), customTypes=gui$customTypes,
                                       choiceNames=gui$choiceNames[item], 
                                       choiceValues=gui$choiceValues[item],
                                       default=response)$questions[[1L]]
    }
    if(tut$stage == 'feedback')
        question <- tags$fieldset(disabled=NA, style='pointer-events: none;', question)
    else if(gui$timer[item] > 0)
        invalidateLater(max(gui$timer[item] - as.numeric(Sys.time() - tut$item_shown, units='secs'), 
                            .05) * 1000)
    div(class='mirtcat-tutorial', stemContent(item, sessionName=sessionName, gui=gui), 
        gui$df$Rendered_Question[[item]], question, message)
}

# remaining time for practice items with a Timer
tutorialTime <- function(session){
    tut <- session$tutorial
    if(!identical(tut$stage, 'item') || tut$gui$timer[tut$item] <= 0) return(NULL)
    remaining <- tut$gui$timer[tut$item] - as.numeric(Sys.time() - tut$item_shown, units='secs')
    paste0(session$shinyGUI$itemtimer, 
           formatTime(as.integer(max(remaining, 0)), session$shinyGUI$timemsg))
}
