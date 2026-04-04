# Name              : Library
# Type              : Macro
# Input             : tab_phae_tot_HW
# Output            : Figure 4
# Goal              : This script calculate phenological parameter and plot them
# Author            : Leon Serre-Fredj
# R version         : 4.4.1
# Last modification : 01/04/2026
#______________________________________________________________________________________________


# Loop for maximun value along year ----
# This loop take each year, model the concentration using a GAM and extract 
# the DOY (Day Of Year) of the maximun value


correct_1 = F
correct_last = F

max_mod <- data.frame(year=numeric(),max_DOY=numeric())

i=0
all_years <- unique(year(tab_phae_tot_HW$merge_date))

#for(a_year in all_years[-35]){
for(a_year in all_years){
  i = i+1
  print(a_year)
  index <- which(year(tab_phae_tot_HW$merge_date) == a_year)

  if(min(index) != 1){
    index <- c(min(index)-1,index)
    correct_1 = T
  }

  if(max(index) != dim(tab_phae_tot_HW_2)[1]){
    index <- c(index,max(index)+1)
    correct_last = T
  }

  explanatory_variable = tab_phae_tot_HW$DOY[index]
  to_predict = tab_phae_tot_HW$tab_phae.tot_cell[index]+0.01


  if(correct_1){explanatory_variable[1] = explanatory_variable[1] - 365}
  if(correct_last){explanatory_variable[length(explanatory_variable)] = explanatory_variable[length(explanatory_variable)]+365}

  # Model each year using a GAM
  df_gam_glob <- extract_gam_plot(explanatory_variable = explanatory_variable,
                                  to_predict = to_predict,
                                  family_model = Gamma(link = "log") )

  # maximun value of model
  if(a_year %in% c(1997,1999)){ # two case were autumn bloom higher than spring one
    df_gam_glob<- df_gam_glob[which(df_gam_glob$x > 30 &
    df_gam_glob$x < 200),]
  }

  max_value <- df_gam_glob$x[which(df_gam_glob$y == max(df_gam_glob$y))]
  max_mod[i,] <- c(a_year,max_value)
  
  
  # re initialisation
  correct_1 = F
  correct_last = F
}

# issue with year 2010 we remove it 
max_mod <- max_mod[-35,]


# we apply treshold on concentration to avoid effect 
tab_phae$x_tresh <- rep(1,times=length(tab_phae$tab_phae.concentration.x))
tab_phae$x_tresh[which(tab_phae$tab_phae.concentration.x > 1000)] <- 2

tab_phae$y_tresh <- rep(1,times=length(tab_phae$tab_phae.concentration.y))
tab_phae$y_tresh[which(tab_phae$tab_phae.concentration.y > 1000)] <- 2


bloom_data <- data.frame()
for(a_year in unique(tab_phae$tab_phae.year)){
  print(a_year)
  
  index_date <- which(tab_phae$tab_phae.year==a_year)
  
  max_x <- which(tab_phae$tab_phae.concentration.x[index_date] == 
                   max(tab_phae$tab_phae.concentration.x[index_date],na.rm=T))
  
  max_y <- which(tab_phae$tab_phae.concentration.y[index_date] == 
                   max(tab_phae$tab_phae.concentration.y[index_date],na.rm=T))
  
  tmp_bloom_data <- data.frame(a_year,
                               tab_phae$tab_phae.Date_formated[index_date][max_y],
                               tab_phae$tab_phae.concentration.y[index_date][max_y],
                               tab_phae$tab_phae.Date_formated[index_date][max_x],
                               tab_phae$tab_phae.concentration.x[index_date][max_x])
  
  bloom_data <- rbind(bloom_data,tmp_bloom_data)                  
}

colnames(bloom_data) <- c('year','date_y','max_y','date_x','max_x')

bloom_data$date_y_format <- bloom_data$date_y
bloom_data$date_x_format <- bloom_data$date_x


bloom_data$date_y <- yday(bloom_data$date_y)
bloom_data$date_x <- yday(bloom_data$date_x)
bloom_data$diff_timing <- bloom_data$date_x - bloom_data$date_y



# Figure ----
pdf(file = here('output','Figure_4.pdf'),
    width = 10, 
    height = 5) 


# cutting he max mod to be able to separate period 
colnames(max_mod) <- c("year","max_DOY")

x11(width = 10,height = 5)
par(mfrow=c(1,2))

plot(max_mod,col="white",
     xlab="years",
     ylab="Day of occurance of maximun p. globosa ")

abline(v=2009.5,lty=2)
abline(v=1994.5,lty=2)


points(max_mod$year[which(max_mod$year < 1995)],
       max_mod$max_DOY[which(max_mod$year < 1995)],
       pch=21,cex=2,bg="yellow2")

points(max_mod$year[which(max_mod$year < 2010 & max_mod$year > 1994)],
       max_mod$max_DOY[max_mod$year < 2010 & max_mod$year > 1994],
       pch=21,cex=2,bg="orange")

points(max_mod$year[which(!max_mod$year < 2009)],
       max_mod$max_DOY[which(!max_mod$year < 2009)],
       pch=21,cex=2,bg="red")



legend(2010, 265, legend=c("1995 - 2009", "2010 - 2022"),
       col=c("orange", "red"),text.col=c("orange", "red"),
       box.lty=0, pch=16, cex=1)


bloom_data <- bloom_data[-13,]
bloom_data$color_bg <- c(rep("orange",15),rep("red",12))


plot(bloom_data$year,
     bloom_data$date_y,
     pch=21,col='black',bg=bloom_data$color_bg ,
     xlab='years',ylab='Day of occurence of maximun cell counts',cex=2)

segments(x0 =bloom_data$year ,
         y0 = bloom_data$date_y,
         x1 =bloom_data$year ,
         y1 = bloom_data$date_x)

points(bloom_data$year,
     bloom_data$date_y,
     pch=21,col='black',bg=bloom_data$color_bg,
     cex=2)

points(bloom_data$year,bloom_data$date_x-0.3,
       pch=23,col='black',bg=bloom_data$color_bg,
       xlab='years',ylab='',cex=2)

legend(2014.5, 205,
       legend=c("Colony", "Solitary"),
       pch=c(21,23),
       col=c("black", "black"),
       pt.bg=c("white", "white"),
       cex=1,pt.cex=1.5,bty='n')

abline(v=2009.5,lty=2,lwd=2)



dev.off()







