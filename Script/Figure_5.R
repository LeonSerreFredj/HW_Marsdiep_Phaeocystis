# Name              : Figure_5
# Type              : Analysis
# Input             : tab_phae_tot_HW_2
# Output            : Figure 5 & univariate Table 
# Goal              : Univariate GAM analysis for both period of [colony]
# Author            : Leon Serre-Fredj
# R version         : 4.4.1
# Last modification : 01/04/2026
#______________________________________________________________________________________________

# model fig----

tab_phae_tot_HW_2$isbefore <- year(tab_phae_tot_HW_2$merge_date) < 2001
tab_phae_tot_HW_2$isbefore <- as.factor(tab_phae_tot_HW_2$isbefore)

m_phaeo_T <- gam(conc_col ~
                   s(T,isbefore,k=5,bs='fs',m=2),
                 family_model = Gamma(link = "log"), # law for the model
                 bs='tp', # type of smoother
                 data=tab_phae_tot_HW_2,method = 'REML')


m_phaeo_P <- gam(conc_col ~ s(PO4,isbefore,k=5,bs='fs',m=2),
                 family_model = Gamma(link = "log"), # law for the model
                 bs='tp', # type of smoother
                 data=tab_phae_tot_HW_2,method = 'REML')

m_phaeo_S <- gam(conc_col ~ s(Si,isbefore,k=5,bs='fs',m=2),
                 family_model = Gamma(link = "log"), # law for the model
                 bs='tp', # type of smoother
                 data=tab_phae_tot_HW_2,method = 'REML')

m_phaeo_L <- gam(conc_col ~ s(mean_ins,isbefore,k=5,bs='fs',m=2),
                 family_model = Gamma(link = "log"), # law for the model
                 bs='tp', # type of smoother
                 data=tab_phae_tot_HW_2,method = 'REML')



x11()
par(mfrow=c(2,2),bty='o')

plot_smooth(m_phaeo_T, view = "T", rm.ranef = FALSE,
            cond = list(isbefore = "TRUE"),
            xlab='Temperature (°C)',ylab='s(temperature)',
            print.summary = F,h0 = 'n',
            hide.label=TRUE,bty = "L",
            col = "orange",xlim=c(2,20))
plot_smooth(m_phaeo_T, view = "T", rm.ranef = FALSE,
            cond = list(isbefore = "FALSE"),
            add = TRUE, col = "red",xlim=c(2,20))
text(par("usr")[1]+(90/100)*(par("usr")[2]-par("usr")[1]),
     par("usr")[4]-(7/100)*(par("usr")[4]-par("usr")[3]),"A",cex=2)


plot_smooth(m_phaeo_L, view = "mean_ins", rm.ranef = FALSE,
            cond = list(isbefore = "TRUE"),
            xlab=bquote('Insolation (J'*'\U00B7'*'cm'^{-2}*')'),
            ylab='s(Insolation)',bty = "L",
            print.summary = F,h0 = 'n',
            hide.label=TRUE,
            col = "orange",xlim=c(0,130))
plot_smooth(m_phaeo_L, view = "mean_ins", rm.ranef = FALSE,
            cond = list(isbefore = "FALSE"),
            add = TRUE, col = "red",xlim=c(0,130))
text(par("usr")[1]+(90/100)*(par("usr")[2]-par("usr")[1]),
     par("usr")[4]-(7/100)*(par("usr")[4]-par("usr")[3]),"B",cex=2)

plot_smooth(m_phaeo_P, view = "PO4", rm.ranef = FALSE,
            cond = list(isbefore = "TRUE"),
            xlab=bquote('Phosphate ('*mu*'mol\U00B7l'^{-1}*')'),
            ylab='s(Phosphate)',bty = "L",
            print.summary = F,h0 = 'n',
            hide.label=TRUE,
            col = "orange",xlim=c(0,1.6))
plot_smooth(m_phaeo_P, view = "PO4", rm.ranef = FALSE,
            cond = list(isbefore = "FALSE"),
            add = TRUE, col = "red",xlim=c(0,1.6))
text(par("usr")[1]+(90/100)*(par("usr")[2]-par("usr")[1]),
     par("usr")[4]-(7/100)*(par("usr")[4]-par("usr")[3]),"C",cex=2)


plot_smooth(m_phaeo_S, view = "Si", rm.ranef = FALSE,
            cond = list(isbefore = "TRUE"),
            xlab=bquote('Silicate ('*mu*'mol\U00B7l'^{-1}*')'),
            ylab='s(Silicate)',bty = "L",
            print.summary = F,h0 = 'n',
            hide.label=TRUE,
            col = "orange",xlim=c(0,40))
plot_smooth(m_phaeo_S, view = "Si", rm.ranef = FALSE,
            cond = list(isbefore = "FALSE"),
            add = TRUE, col = "red",xlim=c(0,40))
text(par("usr")[1]+(90/100)*(par("usr")[2]-par("usr")[1]),
     par("usr")[4]-(7/100)*(par("usr")[4]-par("usr")[3]),"D",cex=2)





# save figure 
dev.copy(png,filename=here('output',"Figure_7_V2.png"))
dev.off()




# model res ----


m_phaeo_T <- gam(conc_col ~ s(T,isbefore,k=5,bs='fs',m=2),
                 family_model = Gamma(link = "log"), # law for the model
                 bs='tp', # type of smoother
                 data=tab_phae_tot_HW_2,method = 'REML')

m_phaeo_N <- gam(conc_col ~ s(NO3,isbefore,k=5,bs='fs',m=2),
                 family_model = Gamma(link = "log"), # law for the model
                 bs='tp', # type of smoother
                 data=tab_phae_tot_HW_2,method = 'REML')

m_phaeo_P <- gam(conc_col ~ s(PO4,isbefore,k=5,bs='fs',m=2),
                 family_model = Gamma(link = "log"), # law for the model
                 bs='tp', # type of smoother
                 data=tab_phae_tot_HW_2,method = 'REML')

m_phaeo_S <- gam(conc_col ~ s(Si,isbefore,k=5,bs='fs',m=2),
                 family_model = Gamma(link = "log"), # law for the model
                 bs='tp', # type of smoother
                 data=tab_phae_tot_HW_2,method = 'REML')

m_phaeo_L <- gam(conc_col ~ s(mean_ins,isbefore,k=5,bs='fs',m=2),
                 family_model = Gamma(link = "log"), # law for the model
                 bs='tp', # type of smoother
                 data=tab_phae_tot_HW_2,method = 'REML')

m_phaeo_K <- gam(conc_col ~ s(K_light,isbefore,k=5,bs='fs',m=2),
                 family_model = Gamma(link = "log"), # law for the model
                 bs='tp', # type of smoother
                 data=tab_phae_tot_HW_2,method = 'REML')

m_phaeo_C <- gam(conc_col ~ s(Chl,isbefore,k=5,bs='fs',m=2),
                 family_model = Gamma(link = "log"), # law for the model
                 bs='tp', # type of smoother
                 data=tab_phae_tot_HW_2,method = 'REML')

m_phaeo_Sal <- gam(conc_col ~ s(S,isbefore,k=5,bs='fs',m=2),
                   family_model = Gamma(link = "log"), # law for the model
                   bs='tp', # type of smoother
                   data=tab_phae_tot_HW_2,method = 'REML')

# create a list with all GAM to bulk extract 
gam_list <- list(m_phaeo_T,m_phaeo_N,m_phaeo_P,
                 m_phaeo_S,m_phaeo_C,m_phaeo_L,
                 m_phaeo_K,m_phaeo_Sal)


df <-  t(as.data.frame(do.call(cbind, lapply(gam_list, gam_coef))))
colnames(df) <- c('Pvalue','Dev','chi2','R2')
row.names(df) <- c('T','N','P',
                   'Si','C','L',
                   'K','S')

df <- as.data.frame(df)
df$Dev <- round(df$Dev*100,1)

df$chi2 <- round(df$chi2)

# Write the table 
write.csv(df,row.names = T,
          file=here::here('output','table',
                          'res_gam_model_univariate.csv'))
summary(m_phaeo_T)
summary(m_phaeo_L)
summary(m_phaeo_P)
summary(m_phaeo_S)


