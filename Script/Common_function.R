


# function set up a cycle spline gam model on a univariate variable
# basic set up for family model is Gaussian
extract_gam_plot <- function(explanatory_variable,
                             to_predict,
                             family_model = gaussian()){
  model     <- gam(to_predict ~ s(explanatory_variable,bs='cc',k=5),
                   method = 'REML',
                   family = family_model)
  
  false_plot <- tempfile()
  png(filename=false_plot)
  plot_info <- plot.gam(model)
  dev.off()
  unlink(false_plot)
  
  
  
  df <- data.frame(plot_info[[1]]$x,
                   plot_info[[1]]$se,
                   plot_info[[1]]$fit,
                   plot_info[[1]]$se+plot_info[[1]]$fit,
                   -plot_info[[1]]$se+plot_info[[1]]$fit)
  
  colnames(df)<- c('x','se','y','y_up','y_low')
  
  return(df)
}

# extract info on parameter n for the model 
extract_gam_plot_multi <- function(model,n){
  
  false_plot <- tempfile()
  png(filename=false_plot)
  layout(matrix(1:n, ncol = n))
  plot_info <- plot(model, scale = 0)
  layout(1)
  dev.off()
  unlink(false_plot)
  
  
  for (nbr_plot in 1:n) {
    print(nbr_plot)
    tmp <- data.frame(plot_info[[nbr_plot]]$x,
                      plot_info[[nbr_plot]]$se,
                      plot_info[[nbr_plot]]$fit,
                      plot_info[[nbr_plot]]$se+plot_info[[nbr_plot]]$fit,
                      -plot_info[[nbr_plot]]$se+plot_info[[nbr_plot]]$fit)
    
    colnames(tmp)<- c('x','se','y','y_up','y_low')
    
    assign(x=paste('df_',nbr_plot,sep=''),value=tmp)
  }
  
  
  list_df <- mget(ls(pattern="df_"))
  
  return(list_df)
}

# function for easy access to gam parameter
gam_coef <- function(a_gam){
  summary <- summary(a_gam)
  return(c(summary$s.table[4], # pvalue
           summary$dev.expl,
           summary$chi.sq,
           summary$r.sq))
}



Simple_Gam_plot <- function(gam_model, y_lab,x_lab,xlim_min,xlim_max){
  
  call_mod <- as.character(getCall(gam_model))
  
  data_set <- get(call_mod[3], envir = .GlobalEnv)
  
  
  
  split_call <- unlist(str_split(string = call_mod[2],pattern = ' '))
  
  predict_variable <- split_call[1]
  explanatory_variable <- str_sub(string = split_call[3] ,
                                  start = 3,
                                  end = str_length(split_call[3])-1)
  
  
  sm <- smooth_estimates(gam_model) %>%
    add_confint()
  
  
  eg1 <- na.omit(data.frame(data_set[explanatory_variable],
                            data_set[predict_variable]))
  
  colnames(eg1) <- c(explanatory_variable,predict_variable)
  
  
  eg1 <- eg1 %>%
    add_partial_residuals(gam_model)
  
  p_sx2 <- sm %>%
    filter(.smooth == paste('s(',explanatory_variable,')',sep='')) %>%
    ggplot() +
    geom_rug(aes(x = !!sym(explanatory_variable)),
             data = eg1,
             sides = "b", length = grid::unit(0.02, "npc")) +
    geom_ribbon(aes(ymin = .lower_ci, ymax = .upper_ci, x = !!sym(explanatory_variable)),
                alpha = 0.2) +
    geom_line(aes(x = !!sym(explanatory_variable), y = .estimate), lwd = 1.2) +
    labs(y = y_lab,x=x_lab)+
    theme_classic(base_size = 16)+
    xlim(xlim_min,xlim_max)
  
  
  return(p_sx2)
}



# from https://sebastiansauer.github.io/convert_logit2prob/
logit2prob <- function(logit){
  odds <- exp(logit)
  prob <- odds / (1 + odds)
  return(prob)
}


# color bar for graph
# function written by John Colby 
# https://stackoverflow.com/questions/9314658/colorbar-from-custom-colorramppalette
color.bar <- function(lut, min, max=-min, nticks=11, ticks=seq(min, max, len=nticks), title='') {
  scale = (length(lut)-1)/(max-min)
  
  #dev.new(width=1.75, height=5)
  plot(c(0,10), c(min,max), type='n', bty='n', xaxt='n', xlab='', yaxt='n', ylab='', main=title)
  axis(2, ticks, las=1)
  for (i in 1:(length(lut)-1)) {
    y = (i-1)/scale + min
    rect(0,y,10,y+1/scale, col=lut[i], border=NA)
  }
}


