##############################################
############ Appendices results ##############
##############################################

#To compile after main



############### Main 20 routes for emission ICAO calculator #############
# Plot of the top 10 air routes
sum_passengers <- df_final %>% 
  group_by(connexion) %>% 
  summarise(sum_pas = sum(passengers,na.rm=TRUE))
top_20 <- head(arrange(sum_passengers,desc(sum_pas)),20)["connexion"]
top_20 <- filter(df_final,connexion %in% top_20$connexion,year==2001)
write.xlsx(top_20)


#Diff�rentiation par intra m�tropole - extra
data_city_bilateral$tax_intra <- data_city_bilateral$t_global*data_city_bilateral$intra_count
data_city_bilateral$tax_extra <- data_city_bilateral$t_global*(1-data_city_bilateral$intra_count)
ols_9 = feols(log(passengers) ~ log(SPA_bilat)+tax_intra+tax_extra|connexion_city+ year,cluster = ~ connexion_city,data = data_city_bilateral )
etable(ols_1,ols_6,ols_7,ols_8,ols_9,vcov = "twoway",fitstat=c("n","ll","r2","pr2","aic","bic"))

#R�gression RAIL, en pond�rant dist HSR opening / dist entre villes
data_city_bilateral$rail_ratio <- data_city_bilateral$new_rail/data_city_bilateral$dist
ols_10 = feols(log(passengers) ~ log(SPA_bilat)+t_global+rail_ratio|connexion_city+ year,cluster = ~ connexion_city,data = data_city_bilateral )
#R�gression RAIL, par classes d'ouverture
data_city_bilateral$rail <-  ifelse(data_city_bilateral$dist>=1000,1,0)
etable(ols_1,ols_10,vcov = "twoway",fitstat=c("n","ll","r2","pr2","aic","bic"))


######### Fixed effects #########
fixedEffects = fixef(ols_1)
summary(fixedEffects)
plot(fixedEffects$year,x=names(fixedEffects$year))


#Bilateral flow test ####
### End of data treatment ###
df_final$id <- paste(df_final$connexion,df_final$year,sep = "_")
df_final_no_na <- filter(df_final,!is.na(passengers))
n_occur <- data.frame(table(df_final_no_na$id)) %>% filter(Freq!=2)
df_final_no_na <-  filter(df_final_no_na,!(id %in% n_occur$Var1))

df_city <- df_final_no_na %>% 
  group_by(o_city,d_city,year) %>%
  dplyr::summarise(passengers=sum(passengers),t_global=mean(t_global)) 
df_city$connexion_city <- ifelse(df_city$o_city<df_city$d_city,
                                 paste(df_city$o_city,df_city$d_city,sep="_"),
                                 paste(df_city$d_city,df_city$o_city,sep="_"))
df_city$id <- paste(df_city$connexion_city,df_city$year,sep = "_")
df_city_treated <- filter(df_city,t_global>0)
n_occur <- (data.frame(table(df_city_treated$id)) %>% filter(Freq!=2))
df_city_one_leg_treated <- filter(df_city,(id %in% n_occur$Var1))

# df_city_bilat_treated <- filter(df_city,id %in% df_city_treated$id)

df_city_one_leg_treated <- arrange(df_city_one_leg_treated,id)
df_city_one_leg_treated$tax <-  ifelse(df_city_one_leg_treated$t_global>0,1,0) 
df_city_tax <-  filter(df_city_one_leg_treated,t_global>0) 
df_city_notax <-  filter(df_city_one_leg_treated,t_global==0)

df_city_one_leg_treated$logpas <- log(df_city_one_leg_treated$passengers)
ggboxplot(df_city_one_leg_treated, x = "tax", y = "passengers", 
          color = "tax", palette = c("#00AFBB", "#E7B800"),
          order = c("0", "1"),
          ylab = "passengers", xlab = "tax")
ggboxplot(df_city_one_leg_treated, x = "tax", y = "logpas", 
          color = "tax", palette = c("#00AFBB", "#E7B800"),
          order = c("0", "1"),
          ylab = "logpas", xlab = "tax")

mean(log(df_city_tax$passengers))
mean(log(df_city_notax$passengers))
t.test(df_city_tax$passengers,df_city_notax$passengers,paired = TRUE, alternative = "two.sided")
t.test(log(df_city_tax$passengers),log(df_city_notax$passengers),paired = TRUE, alternative = "less")

df_city  <- df_city_one_leg_treated %>% 
  group_by(connexion_city) %>% 
  summarise(year_tax=min(year)) %>%
  mutate(id=paste(connexion_city,year_tax,sep = "_"))
df_city <- filter(df_city_one_leg_treated, id %in% df_city$id)
df_city_tax <-  filter(df_city,t_global>0) 
df_city_notax <-  filter(df_city,t_global==0)
t.test(log(df_city_tax$passengers),log(df_city_notax$passengers),paired = TRUE, alternative = "two.sided")
t.test(df_city_tax$passengers,df_city_notax$passengers,paired = TRUE, alternative = "two.sided")


df_city_tax <-  filter(df_city_one_leg_treated,t_global>0) 
df_city_notax <-  filter(df_city_one_leg_treated,t_global==0)
