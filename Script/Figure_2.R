# Name              : Library
# Type              : Analysis
# Input             : tab_phae
# Output            : Figure 2
# Goal              : Time series of morphotype
# Author            : Leon Serre-Fredj
# R version         : 4.4.1
# Last modification : 01/04/2026
#______________________________________________________________________________________________

# Ratio analysis  ----

# Put a NA when concentration of colony or solitary are equal to zero 
# to avoid too much influence from 0 
tab_phae$ratio_colony[which(tab_phae$tab_phae.concentration.x==0)] <- NA 
tab_phae$ratio_colony[which(tab_phae$tab_phae.concentration.y==0)] <- NA 

Sum = FSA::Summarize(tab_phae.ratio_colony ~ tab_phae.year, data=tab_phae)
Sum$se = Sum$sd / sqrt(Sum$n)

# Separation depending on the expert counting
Sum_1 <- Sum[which(Sum$tab_phae.year < 2010),]
Sum_2 <- Sum[which(Sum$tab_phae.year >= 2010),]


# Figure ----
Figure_2 <- ggplot(data = Sum_1,aes(tab_phae.year,mean))+
  geom_point()+ geom_line()+
  geom_errorbar(aes(ymin=mean-sd, ymax=mean+sd),
                position=position_dodge(0.05))+
  geom_smooth(method='lm', formula= y~x,col='red',se=FALSE)+
  geom_abline()+
  geom_point(data = Sum_2,aes(tab_phae.year,mean))+
  geom_line(data = Sum_2,aes(tab_phae.year,mean))+
  geom_smooth(data = Sum_2,aes(tab_phae.year,mean),
              method='lm', formula= y~x,col='red',se=FALSE)+
  geom_errorbar(data = Sum_2,
                aes(ymin=mean-sd, ymax=mean+sd),
                position=position_dodge(0.05))+
  labs(x = "Year",y='Colony proportion (%)')+
  geom_vline(xintercept = 2009.5,size=1,
             linetype=2) +
  theme_classic(base_size = 18)


# save
ggsave(filename = here('output','Figure_2.pdf'),
       device='pdf',
       plot=Figure_2)
