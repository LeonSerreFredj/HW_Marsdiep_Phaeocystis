# Figure Supp
# Leon (09/09/2024)

# chla/ prop col----

# for col prop
Sum
test1 <- data.frame(Sum$tab_phae.year,Sum$mean)
colnames(test1) <- c('year','col_prop')

# for chla
HW_MP_short_yearly
test2 <- data.frame(year(HW_MP_short_yearly$years),
           HW_MP_short_yearly$Chl)
colnames(test2) <- c('year','chla')



merge <- merge(test1,
      test2,by='year')


x11()
plot(merge$col_prop,merge$chla,
     col='black',pch=16,
     xlab='Colony proportion',
     ylab='[chl a]')
lm <- lm(merge$chla ~ merge$col_prop)
abline(lm)
summary(lm)






secchi_plot <- ggplot(HW_MP_short_yearly, aes(years, Secchi)) +
  geom_point() + geom_line() +  
  geom_errorbar(aes(ymin=Secchi_05, ymax=Secchi_95))+ 
  labs(y = bquote('Secchi Depth (m'^{-1}~')'), x = "Year")+
  theme_classic(base_size = 15)

secchi_plot


Figure_6 <- ggarrange(T_plot,S_plot,Light_plot,
                      P_plot,N_plot,Si_plot,
                      NP_plot,SP_plot,chla_plot,
                      secchi_plot,
                      ncol = 3,nrow = 4, widths = 4,heights = 6,
                      labels='AUTO',hjust=hjust_vect)

# display
Figure_6

# save
ggsave(filename = here('output','Figure_6_modif.png'),
       device='png',
       plot=Figure_6)

