######################################################################
# Generic window creator for R 
# Dan Suthers, January 28, 2018 
# Linux option added Feburary 1, 2018 with help from Kyle Hart
# title: a string or null
# width, height: numeric or null 
# Oct  9 2024 DS added Usage comments 
# Oct  8 2026 DS edited Usage comments to add 2nd plot
# TODO: Windows options
######################################################################

new_window <- function(title=NULL, width=NULL, height=NULL){
  platform <- Sys.info()[[1]]
  if (platform =="Darwin") 
    quartz(title, width, height)
  else if (platform == "Linux") 
    x11(title=title, width=width, height=height)
  else 
    dev.new()
  return(dev.cur())
}

# Usage
# new_window("Demonstration", 10, 10)
# dev.list()       # to see active windows
# dev.cur()        # to see which is current
# plot(1:20, 20:1) # should go to current Window Demo
# dev.off()        # to close it (but not when R Studio is current); or
# dev.set(x)       # safer: return to window x, e.g. x=2 for R Studio
# plot(1:20, 1:20) # should be in R Studio

######################################################################
# Pau