######################################################################
# plot_degree_distributions
# Dan Suthers, February 24, 2018 
# 
# Given a network, plots unbinned and cumulative degree distributions, 
# with various metrics describing the network. Includes curve fitting
# for common distributions: power law, exponential and log-normal. 
# Returns a list of disexp, dislnorm, and displ objects. 
# Requires PoweRlaw-Utility.R 
# 
######################################################################
library(igraph)
library(poweRlaw)

plot_degree_distributions <- function(g, title, mode="all", geodesic=FALSE,
  legend1pos="topright", legend2pos="topright", legend3pos="bottomleft",
  lcex=1.0) {
  
  # Regular distribution with metrics 
  plot(degree_distribution(g, mode=mode), 
       main=paste0(title, " ", mode, "degree Log Log"),
       log="xy", xlab="k", ylab="p(k)")
  d <- degree(g, mode=mode)
  nwcc <- components(g, mode="weak")$no 
  nscc <- components(g, mode="strong")$no 
  legend(legend1pos, bty="n", cex=lcex, 
         c(paste("|V|=", vcount(g), " |E|=", ecount(g), sep=""),
           paste("k min: ", min(d)),
           paste("k mean: ", round(mean(d), digits=1)),
           paste("k max: ", max(d)), 
           paste("WCC:", nwcc, "SCC:", nscc),
           if (geodesic) {paste("Mean Geodesic: ", 
                                round(mean_distance(g), digits=2))},
           paste("Transitivity:", 
                 round(transitivity(g, type="global"), digits=4)),
           paste("Assortativity:", 
                 round(assortativity_degree(g), digits=4))
         ))
  
  # Fit to common degree distributions 
  g.disexp <- initialize_disexp(nonzero_degrees(g, mode=mode))
  g.dislnorm <- initialize_dislnorm(nonzero_degrees(g, mode=mode))
  g.displ <- initialize_displ(nonzero_degrees(g, mode=mode))
  
  # CDF with lines showing fit
  plot(g.displ, main=paste0(title, " ", mode, "degree CDF"),
       xlab="k", ylab="p(k)")
  # Plot the others first so lnorm is on top 
  lines(g.disexp, col="green", lwd=3)
  lines(g.displ, col="blue", lwd=3)
  lines(g.dislnorm, col="red", lwd=3)
  legend(legend2pos, bty="n", cex=lcex, 
         c(paste("exp: xmin =", g.disexp$getXmin()), 
           paste("lnorm: xmin =", g.dislnorm$getXmin()), 
           paste("pl: xmin =", g.displ$getXmin())), 
         col=c("green", "red", "blue"), 
         lty=1, lwd=3)
  legend(legend3pos, bty="n", cex=lcex, 
         c(paste("exp lambda =", round(g.disexp$pars, digits=2)), 
           paste("lnorm mu =", round(g.dislnorm$pars[[1]], digits=2), 
                 "sigma =", round(g.dislnorm$pars[[2]], digits=2)), 
           paste("pl gamma =", round(g.displ$pars, digits=2)))) 
  return(c(g.displ, g.disexp, g.dislnorm))
}

######################################################################
# Pau