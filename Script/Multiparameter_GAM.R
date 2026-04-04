# Name              : Multivariate_GAM
# Type              : Analysis
# Input             : tab_phae_tot_HW_2
# Output            : Multivariate table
# Goal              : Multivariate GAM analysis for Table
# Author            : Leon Serre-Fredj
# R version         : 4.4.1
# Last modification : 01/04/2026
#______________________________________________________________________________________________


# precalculation
tab_phae_tot_HW_2$K_light <- 1.7/tab_phae_tot_HW_2$SecchiDepth
tab_phae_tot_HW_2$isbefore <- year(tab_phae_tot_HW_2$merge_date) < 2001
tab_phae_tot_HW_2$isbefore <- as.factor(tab_phae_tot_HW_2$isbefore)

# list of different parameter
para_vec = c('T','S','K_light','mean_ins','NO3','PO4','Si')

# build a list of possible combination of parameter
para_combi <- unlist(lapply(1:length(para_vec),    # Get all combinations
                            combinat::combn, 
                            x = para_vec,
                            simplify = FALSE), 
                     recursive = FALSE)

# basic spline function to write the expression with k=5
s5 <- function(x){
  paste0('s(',x,',isbefore,bs=\'fs\',k=5)')
}

text_para_combi <- lapply(para_combi, paste,collapse = ' ')

para_combi <- lapply(para_combi, s5)
para_combi <- lapply(para_combi, paste,collapse = ' + ')


mod_list <- list()
for(i in 1:length(para_combi)){
  print(paste(i,' :',para_combi[i]))
  
  formula <- as.formula(paste0("conc_col ~ ",para_combi[i]))
  
  m_phaeo <- gam(formula,
                 family_model = Gamma(link = "log"), # law for the model
                 #bs='fs', # type of smoother
                 data=tab_phae_tot_HW_2,method = 'REML')
  
  
  mod_list[[i]] <- m_phaeo 
}


R_gam <- function(mod){
  summary(mod)$r.sq
}

sp_gam <- function(mod){
  summary(mod)$sp.criterion
}

Dev_gam <- function(mod){
  summary(mod)$dev.expl*100
}

All_model_res <- data.frame(1:127,unlist(text_para_combi),
                            unlist(lapply(mod_list,AIC)),
                            unlist(lapply(mod_list,BIC)),
                            unlist(lapply(mod_list,R_gam)), 
                            unlist(lapply(mod_list,sp_gam)),
                            unlist(lapply(mod_list,Dev_gam))
)

colnames(All_model_res) <- c('n','exp','AIC','BIC','Ad_R_squared','REML',"Dev_exp")


All_model_res <- All_model_res[order(All_model_res$AIC),]
All_model_res <- All_model_res[order(All_model_res$BIC),]
All_model_res$diff_percent <- abs(100*(All_model_res$AIC[1] - All_model_res$AIC)/All_model_res$AIC[1])
All_model_res$BIC <- round(All_model_res$BIC,0)
All_model_res$AIC <- round(All_model_res$AIC,0)
All_model_res$Ad_R_squared <- round(All_model_res$Ad_R_squared,3)
All_model_res$REML <- round(All_model_res$REML,0)
All_model_res$diff_percent <- round(All_model_res$diff_percent,2)
All_model_res$Dev_exp <- round(All_model_res$Dev_exp,0)

write.table(All_model_res,row.names = F,
            file=here::here('output','Table',
                            'res_multipara_GAM_Pglobosa_V2.txt'))

