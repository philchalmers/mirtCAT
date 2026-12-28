# Recording of copied, cut, pasted, and dropped text, where the latter two may also be 
# blocked (shinyGUI$clipboard)

emptyClipboard <- function()
    data.frame(item = integer(0L), time = .POSIXct(numeric(0L)), action = character(0L),
               blocked = logical(0L), characters = integer(0L), text = character(0L), stringsAsFactors = FALSE)

# Only text placed in an editable element is reported for paste and drop, as it otherwise has no
# effect. Long text is shortened, though the number of characters refers to the original
clipboardScript <- function(block) tags$script(HTML(sprintf("
(function(){
  if(window.mirtcatClipboard) return;
  window.mirtcatClipboard = true;
  var block = %s;
  function editable(x){
    return !!x && (x.isContentEditable || x.tagName === 'TEXTAREA' || x.tagName === 'INPUT');
  }
  function selected(x){
    if((x.tagName === 'TEXTAREA' || x.tagName === 'INPUT') && typeof x.selectionStart === 'number')
      return x.value.substring(x.selectionStart, x.selectionEnd);
    return window.getSelection().toString();
  }
  function send(action, text){
    if(!text) return;
    Shiny.setInputValue('mirtcat_clipboard', 
      {action: action, characters: text.length, text: text.substring(0, 10000)}, {priority: 'event'});
  }
  ['copy', 'cut'].forEach(function(action){
    document.addEventListener(action, function(e){ send(action, selected(e.target)); }, true);
  });
  function insert(e, data){
    if(!editable(e.target)) return;
    if(block){ e.preventDefault(); e.stopPropagation(); }
    send(e.type, data.getData('text'));
  }
  document.addEventListener('paste', function(e){ insert(e, e.clipboardData); }, true);
  document.addEventListener('drop', function(e){ insert(e, e.dataTransfer); }, true);
})();", if(block) 'true' else 'false')))

# Returns TRUE when the respondent should be told that the text was not inserted
recordClipboard <- function(report, sessionName){
    session <- .MCE[[sessionName]]
    item <- liveItem(session)
    if(item == 0L) return(FALSE)
    blocked <- session$shinyGUI$clipboard == 'block' && report$action %in% c('paste', 'drop')
    session$person$clipboard <- rbind(session$person$clipboard,
        data.frame(item=item, time=Sys.time(), action=report$action, blocked=blocked,
                   characters=as.integer(report$characters), text=report$text, 
                   stringsAsFactors=FALSE))
    if(session$shinyGUI$temp_file != '') saveRDS(session$person, session$shinyGUI$temp_file)
    blocked
}
