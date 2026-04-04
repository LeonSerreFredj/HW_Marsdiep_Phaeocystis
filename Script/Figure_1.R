# Name              : Library
# Type              : Analysis
# Input             : tab_phae_tot_HW
# Output            : Figure 1
# Goal              : Produce time series of Pglobosa
# Author            : Leon Serre-Fredj
# R version         : 4.4.1
# Last modification : 01/04/2026
#______________________________________________________________________________________________

# concentration are modelled by R and then the figure is redrawed
# time series model ----
m_phaeo_TS <- gam(tab_phae.tot_cell ~ s(DOY,k=5,bs='cc') + s(year(tab_phae_tot_HW$merge_date),k=5,bs='tp'),
                  family_model = Gamma(link = "log"), # law for the model
                  data=tab_phae_tot_HW,method = 'REML')

df_extract <- extract_gam_plot_multi(model = m_phaeo_TS,n = 2)


# *Figure ----
x11()
plot(df_extract[[2]]$x,df_extract[[2]]$y,col='white',ylim=c(-8000,5800),xaxs="i",
     bty = "L",xlab='Years',ylab='Partial effect')

polygon(x = c(df_extract[[2]]$x,rev(df_extract[[2]]$x)),
        y =,c(df_extract[[2]]$y_up,rev(df_extract[[2]]$y_low)),
        col='grey',lwd=1.5)
lines(df_extract[[2]]$x,df_extract[[2]]$y,lwd=2)
abline(v=c(1995,2009),lwd=2,lty=2)

# save figure 
dev.copy(png,filename=here('output',"Figure_1.png"))
dev.off()