# Name              : Figure_5
# Type              : Analysis
# Input             : tab_phae_tot_HW_2
# Output            : Figure 5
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

# Figure 5 ----
pdf(here('output',"Figure_5.pdf"),width = 10,height = 4)
par(mfrow=c(1,3),bty='o')

# Temperature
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

# Insolation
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

# Phosphate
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

dev.off()



