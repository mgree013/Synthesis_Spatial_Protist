#Predicted Occupancy

#Figure 6 and Table S4
# Standalone dependency guard: s5 needs shared data and the manuscript occupancy object.
if (!exists("Data", inherits = TRUE) || !exists("newer_pa_datas", inherits = TRUE)) {
  source("s0_load_data.R")
}
if (!exists("occupnacy", inherits = TRUE)) {
  source("s2_occupancy_analysis.R")
}
if (!exists("reg.all", inherits = TRUE)) {
  stop("s5 requires reg.all; run s0 first or rerun s2_occupancy_analysis.R")
}
###########################################################################################################################################################################
#1)Local Scale
# Datazz / all_pa_dataz / new_pa_datas / newer_pa_datas are now built in s0_load_data.R
Ext_col_data<-newer_pa_datas%>%
  #filter(structure=="isolated")%>%
  filter(day < 75)%>%
  #filter(day  > 75 & day < 175)%>%
  #filter(day  > 175)%>%
  ungroup()%>%
  rename(lag.pred.oc = `pred.oc-1`)%>%
  rename(lag.prey.oc = `prey.oc-1`)%>%
  replace(is.na(.), 7)%>%
  mutate(
    colonization_col_pred=if_else(pred.oc==1 & lag.pred.oc==0 ,1,0),
    non_colonization_col_pred=if_else(pred.oc==0 & lag.pred.oc==0 ,1,0), 
    extinction_col_pred=if_else(pred.oc==0 & lag.pred.oc==1 ,1,0),
    non_extinction_col_pred=if_else(pred.oc==1 & lag.pred.oc==1 ,1,0),
    colonization_col_prey=if_else(prey.oc==1 & lag.prey.oc==0 ,1,0), 
    non_colonization_col_prey=if_else(prey.oc==0 & lag.prey.oc==0 ,1,0), 
    extinction_col_prey=if_else(prey.oc==0 & lag.prey.oc== 1, 1,0),
    non_extinction_col_prey=if_else(prey.oc==1 & lag.prey.oc== 1, 1,0))%>%
  #ungroup()%>%
  replace(is.na(.), 0)%>%
  group_by(newID)%>%
  summarize(#prey.occupancy =sum(prey.oc)/sampling_days, pred.occupancy= sum(pred.oc)/sampling_days,
    colonization_sum_pred=sum(colonization_col_pred),non_colonization_sum_pred=sum(non_colonization_col_pred),extinction_sum_pred=sum(extinction_col_pred),non_extinction_sum_pred=sum(non_extinction_col_pred),
    colonization_potenital_pred=sum(colonization_col_pred+non_colonization_col_pred),colonization_potenital_prey=sum(colonization_col_prey+non_colonization_col_prey),
    extinction_potenital_pred=sum(extinction_col_pred+non_extinction_col_pred),extinction_potenital_prey=sum(extinction_col_prey+non_extinction_col_prey),
    colonization_sum_prey=sum(colonization_col_prey),non_colonization_sum_prey=sum(non_colonization_col_prey),extinction_sum_prey=sum(extinction_col_prey),non_extinction_sum_prey=sum(non_extinction_col_prey),
    colonization_prob_pred=sum(colonization_col_pred)/sum(colonization_col_pred+non_colonization_col_pred), extinction_prob_pred=sum(extinction_col_pred)/sum(extinction_col_pred+non_extinction_col_pred),
    colonization_prob_prey=sum(colonization_col_prey)/sum(colonization_col_prey+non_colonization_col_prey), extinction_prob_prey=sum(extinction_col_prey)/sum(extinction_col_prey+non_extinction_col_prey),
    ext_colon_ratio_pred=extinction_prob_pred/colonization_prob_pred,ext_colon_ratio_prey=extinction_prob_prey/colonization_prob_prey,
    pred.prey.oc=colonization_prob_prey/(extinction_prob_prey+colonization_prob_prey),pred.pred.oc=colonization_prob_pred/(extinction_prob_pred+colonization_prob_pred))%>%
  left_join(all_pa_dataz, by="newID", relationship="many-to-many")

Ext_col_data<-Ext_col_data%>%
  mutate(log.number.bottles=log(number.bottles+1))%>%
  mutate(log.network.syn.lap=log(network.syn.lap+1))%>%
  filter(bottle.number>1)%>%
  filter(nghbr.connect>0)

pred_Ext_col_data<-Ext_col_data%>%
  left_join(occupnacy, by="newID", relationship="many-to-many")%>%
  filter(pred.pred.oc>0)%>%
  filter(pred.prey.oc>0)%>%
  filter(pred.pred.oc<1)%>%
  filter(pred.prey.oc<1)%>%
  filter(pred.oc>0)%>%
  filter(prey.oc>0)%>%
  filter(pred.oc<1)%>%
  filter(prey.oc<1)%>%
  filter(colonization_prob_pred>0)%>%
  filter(colonization_prob_pred<1)%>%
  filter(colonization_prob_prey>0)%>%
  filter(colonization_prob_prey<1)%>%
  filter(extinction_prob_pred>0)%>%
  filter(extinction_prob_pred<1)%>%
  filter(extinction_prob_prey>0)%>%
  filter(extinction_prob_prey<1)

dog<-betareg(prey.oc~pred.prey.oc, data=pred_Ext_col_data)
dog1<-betareg(prey.oc~1, data=pred_Ext_col_data)
reported.table2<-bbmle::AICtab(dog1,dog,weights = TRUE, sort = T)
if (exists("save_table", mode = "function", inherits = TRUE)) {
  save_table("TableS4_local_prey_predicted_occupancy", reported.table2)
}
reported.table2
performance::r2(dog)
pseudoR1 <- ((dog$null.deviance-dog$deviance)/dog$null.deviance)

preda<-pred_Ext_col_data%>%
  ggplot(aes(x=pred.prey.oc ,y=prey.oc))+ 
  geom_point()+
  ggtitle("c)") +
  #geom_smooth(method = "lm",se=F)+
  annotate("text", x = 0.4, y = .95, label = "R^2 == 0.85", parse = TRUE) +
  stat_smooth(method = glm, method.args = list(family = binomial(link = "logit")),se=F)+
  scale_color_viridis_d()+
  labs(x="Prey Predicted Occupancy",y="Prey Observed Occupancy")+
  theme(axis.line = element_line(colour = "black"),panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.border = element_blank(),panel.background = element_blank())#+ theme(legend.position = "none")


dog<-betareg(pred.oc~pred.pred.oc, data=pred_Ext_col_data)
dog1<-betareg(pred.oc~1, data=pred_Ext_col_data)
reported.table2<-bbmle::AICtab(dog1,dog,weights=T)
if (exists("save_table", mode = "function", inherits = TRUE)) {
  save_table("TableS4_local_predator_predicted_occupancy", reported.table2)
}
reported.table2
performance::r2(dog)
pseudoR1 <- ((dog$null.deviance-dog$deviance)/dog$null.deviance)

predb<-pred_Ext_col_data%>%
  ggplot(aes(x=pred.pred.oc,y=pred.oc))+ 
  geom_point()+
  ggtitle("d)") +
  #geom_smooth(method = "lm",se=F)+
  annotate("text", x = 0.4, y = .95, label = "R^2 == 0.93", parse = TRUE) +
  stat_smooth(method = glm, method.args = list(family = binomial(link = "logit")),se=F)+
  scale_color_viridis_d()+
  labs(x="Predator Predicted Occupancy",y="Predator Observed Occupancy")+
  theme(axis.line = element_line(colour = "black"),panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.border = element_blank(),panel.background = element_blank())#+ theme(legend.position = "none")


dog<-betareg(colonization_prob_prey~prey.oc, data=pred_Ext_col_data)
dog1<-betareg(colonization_prob_prey~1, data=pred_Ext_col_data)
reported.table2<-bbmle::AICtab(dog1,dog,weights=T)
if (exists("save_table", mode = "function", inherits = TRUE)) {
  save_table("TableS4_local_prey_colonization", reported.table2)
}
reported.table2
performance::r2(dog)
pseudoR1 <- ((dog$null.deviance-dog$deviance)/dog$null.deviance)

predc<-pred_Ext_col_data%>%
  ggplot(aes(x=prey.oc,y=colonization_prob_prey))+ 
  geom_point()+
  ggtitle("e)") +
  #geom_smooth(method = "lm",se=F)+
  annotate("text", x = 0.4, y = .95, label = "R^2 == 0.51", parse = TRUE) +
  stat_smooth(method = glm, method.args = list(family = binomial(link = "logit")),se=F)+
  scale_color_viridis_d()+
  labs(x="Prey Observed Occupancy",y="Prey Colonization Probability")+
  theme(axis.line = element_line(colour = "black"),panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.border = element_blank(),panel.background = element_blank())#+ theme(legend.position = "none")

dog<-betareg(colonization_prob_pred~pred.oc, data=pred_Ext_col_data)
dog1<-betareg(colonization_prob_pred~1, data=pred_Ext_col_data)
reported.table2<-bbmle::AICtab(dog1,dog)
if (exists("save_table", mode = "function", inherits = TRUE)) {
  save_table("TableS4_local_predator_colonization", reported.table2)
}
reported.table2
performance::r2(dog)
pseudoR1 <- ((dog$null.deviance-dog$deviance)/dog$null.deviance)

predd<-pred_Ext_col_data%>%
  ggplot(aes(x=pred.oc,y=colonization_prob_pred))+ 
  geom_point()+
  ggtitle("f)") +
  #geom_smooth(method = "lm",se=F)+
  annotate("text", x = 0.4, y = .95, label = "R^2 == 0.84", parse = TRUE) +
  stat_smooth(method = glm, method.args = list(family = binomial(link = "logit")),se=F)+
  scale_color_viridis_d()+
  labs(x="Predator Observed Occupancy",y="Predator Colonization Probability")+
  theme(axis.line = element_line(colour = "black"),panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.border = element_blank(),panel.background = element_blank())#+ theme(legend.position = "none")


dog<-betareg(extinction_prob_prey~prey.oc, data=pred_Ext_col_data)
dog1<-betareg(extinction_prob_prey~1, data=pred_Ext_col_data)
reported.table2<-bbmle::AICtab(dog1,dog,weights=T)
if (exists("save_table", mode = "function", inherits = TRUE)) {
  save_table("TableS4_local_prey_extinction", reported.table2)
}
reported.table2
performance::r2(dog)
pseudoR1 <- ((dog$null.deviance-dog$deviance)/dog$null.deviance)

prede<-pred_Ext_col_data%>%
  ggplot(aes(x=prey.oc,y=extinction_prob_prey))+ 
  geom_point()+
  ggtitle("g)") +
  #geom_smooth(method = "lm",se=F)+
  annotate("text", x = 0.4, y = .95, label = "R^2 == 0.47", parse = TRUE) +
  stat_smooth(method = glm, method.args = list(family = binomial(link = "logit")),se=F)+
  scale_color_viridis_d()+
  labs(x="Prey Observed Occupancy",y="Prey Extinction Probability")+
  theme(axis.line = element_line(colour = "black"),panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.border = element_blank(),panel.background = element_blank())#+ theme(legend.position = "none")

dog<-betareg(extinction_prob_pred~pred.oc, data=pred_Ext_col_data)
dog1<-betareg(extinction_prob_pred~1, data=pred_Ext_col_data)
reported.table2<-bbmle::AICtab(dog1,dog,weights=T)
if (exists("save_table", mode = "function", inherits = TRUE)) {
  save_table("TableS4_local_predator_extinction", reported.table2)
}
reported.table2
performance::r2(dog)
pseudoR1 <- ((dog$null.deviance-dog$deviance)/dog$null.deviance)

predf<-pred_Ext_col_data%>%
  ggplot(aes(x=pred.oc,y=extinction_prob_pred))+ 
  geom_point()+
  ggtitle("h)") +
  #geom_smooth(method = "lm",se=F)+
  annotate("text", x = 0.4, y = .95, label = "R^2 == 0.68", parse = TRUE) +
  stat_smooth(method = glm, method.args = list(family = binomial(link = "logit")),se=F)+
  scale_color_viridis_d()+
  labs(x="Predator Observed Occupancy",y="Predator Extinction Probability")+
  theme(axis.line = element_line(colour = "black"),panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.border = element_blank(),panel.background = element_blank())#+ theme(legend.position = "none")
cowplot::plot_grid(preda,predb,predc,predd,prede,predf, nrow=3)

################################################################################################################################################
#2) Network level
pred_network<-newer_pa_datas%>%
  filter(structure !="control")%>%
  rename(lag.pred.oc = `pred.oc-1`,lag.prey.oc = `prey.oc-1`)%>%
  mutate(
    colonization_col_pred=if_else(pred.oc==1 & lag.pred.oc==0 ,1,0),
    non_colonization_col_pred=if_else(pred.oc==0 & lag.pred.oc==0 ,1,0), 
    extinction_col_pred=if_else(pred.oc==0 & lag.pred.oc==1 ,1,0),
    non_extinction_col_pred=if_else(pred.oc==1 & lag.pred.oc==1 ,1,0),
    colonization_col_prey=if_else(prey.oc==1 & lag.prey.oc==0 ,1,0), 
    non_colonization_col_prey=if_else(prey.oc==0 & lag.prey.oc==0 ,1,0), 
    extinction_col_prey=if_else(prey.oc==0 & lag.prey.oc== 1, 1,0),
    non_extinction_col_prey=if_else(prey.oc==1 & lag.prey.oc== 1, 1,0))%>%
  replace(is.na(.), 0)%>%
  group_by(predator,prey,productivity,network.syn.lap,number.bottles,replicate,structure,media,year,lambda_m)%>%
  summarize(
    prey.oc=mean(prey.oc),pred.oc=mean(pred.oc),
    colonization_sum_pred=sum(colonization_col_pred),non_colonization_sum_pred=sum(non_colonization_col_pred),extinction_sum_pred=sum(extinction_col_pred),non_extinction_sum_pred=sum(non_extinction_col_pred),
    colonization_potenital_pred=sum(colonization_col_pred+non_colonization_col_pred),colonization_potenital_prey=sum(colonization_col_prey+non_colonization_col_prey),
    extinction_potenital_pred=sum(extinction_col_pred+non_extinction_col_pred),extinction_potenital_prey=sum(extinction_col_prey+non_extinction_col_prey),
    colonization_sum_prey=sum(colonization_col_prey),non_colonization_sum_prey=sum(non_colonization_col_prey),extinction_sum_prey=sum(extinction_col_prey),non_extinction_sum_prey=sum(non_extinction_col_prey),
    colonization_prob_pred=colonization_sum_pred/colonization_potenital_pred, extinction_prob_pred=extinction_sum_pred/extinction_potenital_pred,
    colonization_prob_prey=colonization_sum_prey/colonization_potenital_prey, extinction_prob_prey=extinction_sum_prey/extinction_potenital_prey,
    ext_colon_ratio_pred=(extinction_prob_pred/colonization_prob_pred),ext_colon_ratio_prey=(extinction_prob_prey/colonization_prob_prey),
    pred.prey.oc=1-((extinction_prob_prey/colonization_prob_prey)/first(lambda_m)),
    pred.pred.oc=1-((extinction_prob_pred/colonization_prob_pred)/first(lambda_m)))%>%
  full_join(reg.all, by=c("predator","prey","productivity","network.syn.lap","number.bottles","replicate","structure","media","year", "prey.oc", "pred.oc"), relationship="many-to-many")%>%
  dplyr::distinct(structure,replicate, .keep_all = T)#%>%


#Predicted Occupnacy
preda_net<-pred_network%>%
  filter(pred.prey.oc>0)%>%
  ggplot(aes(x=pred.prey.oc ,y=prey.oc))+ 
  geom_point()+
  ggtitle("a)") +
  #geom_smooth(method = "lm",se=F)+
  #geom_line(aes(y = predict(dog, Ext_col_data_network_analysis),colour = "logit", linetype = "logit")) +
  annotate("text", x = 0.4, y = .95, label = "R^2 == 0.8", parse = TRUE) +
  stat_smooth(method = glm, method.args = list(family = poisson(link = "log")),se=F)+
  scale_color_viridis_d()+
  labs(x="Prey Predicted Occupancy",y="Prey Observed Occupancy")+
  theme(axis.line = element_line(colour = "black"),panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.border = element_blank(),panel.background = element_blank())#+ theme(legend.position = "none")

predb_net<-pred_network%>%
  filter(pred.pred.oc>0)%>%
  ggplot(aes(x=pred.pred.oc,y= pred.oc))+ 
  geom_point()+
  ggtitle("b)") +
  #geom_smooth(method = "lm",se=F)+
  annotate("text", x = 0.4, y = .95, label = "R^2 == 0.85", parse = TRUE) +
  stat_smooth(method = glm, method.args = list(family = poisson(link = "log")),se=F)+
  #stat_smooth(method = glm, method.args = list(family = binomial(link = "logit")),se=F)+
  scale_color_viridis_d()+
  labs(x="Predator Predicted Occupancy",y="Predator ObservedOccupancy")+
  theme(axis.line = element_line(colour = "black"),panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.border = element_blank(),panel.background = element_blank())#+ theme(legend.position = "none")

cowplot::plot_grid(preda_net,predb_net)

Ext_col_data_network_analysis<-pred_network%>%
  filter(pred.prey.oc>0 & pred.prey.oc<1)%>%
  filter(pred.pred.oc>0 & pred.pred.oc<1)
  
dog<-betareg(pred.prey.oc~prey.oc, data=Ext_col_data_network_analysis)
dog1<-betareg(pred.prey.oc~1, data=Ext_col_data_network_analysis)
reported.table2<-bbmle::AICtab(dog1,dog,weights=T)
if (exists("save_table", mode = "function", inherits = TRUE)) {
  save_table("TableS4_network_prey_predicted_occupancy", reported.table2)
}
reported.table2
performance::r2(dog)
pseudoR1 <- ((dog$null.deviance-dog$deviance)/dog$null.deviance)

dog<-betareg(pred.pred.oc~pred.oc, data=Ext_col_data_network_analysis)
dog1<-betareg(pred.pred.oc~1, data=Ext_col_data_network_analysis)
reported.table2<-bbmle::AICtab(dog1,dog,weights=T)
if (exists("save_table", mode = "function", inherits = TRUE)) {
  save_table("TableS4_network_predator_predicted_occupancy", reported.table2)
}
reported.table2
performance::r2(dog)
pseudoR1 <- ((dog$null.deviance-dog$deviance)/dog$null.deviance)

##############################################################################################################################
#Predicted prey and predator occupancy at network level and local  scales
#Figure 6
fig6 <- cowplot::plot_grid(preda_net,predb_net,preda,predb,predc,predd,prede,predf,nrow=4)
if (exists("save_figure", mode = "function", inherits = TRUE)) {
  save_figure("Fig6", fig6, width = 8.5, height = 11)
}
