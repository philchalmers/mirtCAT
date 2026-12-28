# Detection of respondents leaving the test window (shinyGUI$window_switch)

emptySwitches <- function()
    data.frame(item = integer(0L), time = .POSIXct(numeric(0L)), seconds = numeric(0L),
               ended_test = logical(0L))

# Reports when the page loses the focus, and again once it returns along with the time away.
# document.hasFocus() remains true when clicking on content embedded within the page (e.g.,
# iframes and videos), while the short delay ignores momentary losses such as closing the window
switchScript <- function() tags$script(HTML("
(function(){
  if(window.mirtcatSwitches) return;
  window.mirtcatSwitches = true;
  var id = 0, start = null, reported = false;
  function away(){ return document.hidden || !document.hasFocus(); }
  function send(seconds){
    Shiny.setInputValue('mirtcat_switch', {id: id, seconds: seconds}, {priority: 'event'});
  }
  function check(){
    if(away()){
      if(start !== null) return;
      start = Date.now();
      setTimeout(function(){
        if(start === null || !away()) return;
        reported = true; id++;
        send(null);
      }, 250);
    } else if(start !== null){
      if(reported) send((Date.now() - start) / 1000);
      start = null; reported = false;
    }
  }
  window.addEventListener('blur', function(){ setTimeout(check, 0); });
  window.addEventListener('focus', check);
  document.addEventListener('visibilitychange', check);
})();"))

# Item currently being administered, or 0 when not within the items (which is the only period of 
# interest). A resumed session has previous items, but does not begin until the first click
liveItem <- function(session){
    if(session$resume_file || session$STOP || session$design@stop_now) return(0L)
    as.integer(last_item(session$person$items_answered))
}

# Update the session given a report from the page. Returns 'warn' or 'end' when the respondent
# should be warned or the test has just been ended, and 'none' otherwise
recordSwitch <- function(report, sessionName){
    session <- .MCE[[sessionName]]
    person <- session$person
    gui <- session$shinyGUI
    log <- person$window_switches
    if(!is.null(report$seconds)){
        # returned to the page. Not found if the window was left before the items began
        row <- match(report$id, session$switch_ids)
        if(is.na(row)) return('none')
        log$seconds[row] <- report$seconds
        action <- 'none'
    } else {
        item <- liveItem(session)
        if(item == 0L) return('none')
        ended <- gui$window_switch == 'end' && sum(!log$ended_test) >= gui$window_switch_max
        log <- rbind(log, data.frame(item=item, time=Sys.time(), 
                                     seconds=NA_real_, ended_test=ended))
        session$switch_ids[nrow(log)] <- report$id
        if(ended) session$design@stop_now <- TRUE
        action <- if(ended) 'end' else if(gui$window_switch == 'record') 'none' else 'warn'
    }
    person$window_switches <- log
    # the file has already been removed when returning after the test is over
    if(gui$temp_file != '' && !session$STOP) saveRDS(person, gui$temp_file)
    action
}
