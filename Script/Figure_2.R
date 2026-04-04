# Script for Figure 3 

# Ratio analysis  ----

tab_phae$ratio_colony[which(tab_phae$tab_phae.concentration.x==0)] <- NA 
tab_phae$ratio_colony[which(tab_phae$tab_phae.concentration.y==0)] <- NA 

Sum = FSA::Summarize(tab_phae.ratio_colony ~ tab_phae.year, data=tab_phae)
Sum$se = Sum$sd / sqrt(Sum$n)


# mod with yearly mean
summary(lm(Sum$mean ~ Sum$tab_phae.year))
# mod without yearly mean
summary(lm(tab_phae$tab_phae.ratio_colony ~ tab_phae$tab_phae.Date_formated))

# # Figure ----
# x11()
# Figure_3 <- ggplot(data = Sum,aes(tab_phae.year,mean))+
#   geom_point()+ geom_line()+
#   geom_errorbar(aes(ymin=mean-sd, ymax=mean+sd),
#                 position=position_dodge(0.05))+
#   geom_smooth(method='lm', formula= y~x,col='red',se=FALSE)+
#   geom_abline()+
#   labs(x = "Year",y='Colony proportion (%)')+
#   theme_classic(base_size = 22)
# 
# Figure_3
# 
# # save
# ggsave(filename = here('output','Figure_3.png'),
#        device='png',
#        plot=Figure_3)



Sum_1 <- Sum[which(Sum$tab_phae.year < 2010),]
Sum_2 <- Sum[which(Sum$tab_phae.year >= 2010),]


# Figure ----
x11()

Figure_3 <- ggplot(data = Sum_1,aes(tab_phae.year,mean))+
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

Figure_3




# save
ggsave(filename = here('output','Figure_3_V2.png'),
       device='png',
       plot=Figure_3)
