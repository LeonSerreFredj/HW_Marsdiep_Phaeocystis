# Name              : Univariate_GAM
# Type              : Analysis
# Input             : tab_phae_tot_HW_2
# Output            : Univariate table
# Goal              : Univariate GAM analysis for Table
# Author            : Leon Serre-Fredj
# R version         : 4.4.1
# Last modification : 01/04/2026
#______________________________________________________________________________________________

# period base on expert team doing the counting
tab_phae_tot_HW_2$isbefore <- year(tab_phae_tot_HW_2$merge_date) < 2001
tab_phae_tot_HW_2$isbefore <- as.factor(tab_phae_tot_HW_2$isbefore)

# All GAM model 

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


