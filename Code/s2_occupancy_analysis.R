#2) Occupancy

#Occupancy analysis Figure 3 and Table S2; Fig. S2
if (!exists("Data", inherits = TRUE) || !exists("newer_pa_datas", inherits = TRUE)) {
  source("s0_load_data.R")
}
##############################################################################################################################
occupnacy<-newer_pa_datas%>%
  filter(day > 3 & day < 75)%>%
  mutate(prey.unoccupied=if_else(prey.oc==1,0,1),prey.occupied=if_else(prey.oc==1,1,0),
         pred.unoccupied=if_else(pred.oc==1,0,1),pred.occupied=if_else(pred.oc==1,1,0))%>%
  group_by(structure,replicate, connectivity, bottle,newID)%>%
  summarise(n=n(),
            pred.attack=mean(Pred.attack.rate),
            prey.occupany =sum(prey.occupied), prey.absence=sum(prey.unoccupied),
            pred.occupany =sum(pred.occupied), pred.absence=sum(pred.unoccupied),
            prey.oc=prey.occupany/n,pred.oc=pred.occupany/n,
            prey.non.oc=prey.absence/n,pred.non.oc=pred.absence/n,
            prey=prey.absence/prey.occupany,prey1=prey.occupany/prey.absence)%>%
  # Legacy manuscript join: preserve the original many-to-many bottle metadata
  # composition. A collision-free key should not be substituted without rerunning
  # every manuscript model because this join is part of the published data basis.
  left_join(all_pa_dataz, by="newID", relationship="many-to-many")%>%
  mutate(log.number.bottles=log(number.bottles+1))%>%
  mutate(log.network.syn.lap=log(network.syn.lap+1))%>%
  mutate(pred.size=log(Pred.size+1))%>%
  mutate(prey.size=log(Prey.size+1))%>%
  filter(connectivity.x>0)

occupnacy$productivity<-as.factor(occupnacy$productivity)

occupnacy<-occupnacy%>%
  mutate(Local_volume=if_else(year=="2010" , "32mL",if_else(year =="1996" ,"32mL","50mL")))

supp.a<-occupnacy%>%
  filter(number.bottles>1)%>%
  ggplot(aes(x=as.factor(Local_volume),y=prey.oc, fill=as.factor(Local_volume)))+
  geom_boxplot()+
  scale_fill_viridis(discrete=T)+
  #ggtitle("e)") +
  ggtitle("a)") +
  ylab("Prey Occupancy")+
  xlab("Local Volume Size")+
  theme_bw()+ theme(panel.grid.major = element_blank(),panel.grid.minor = element_blank(),panel.border = element_rect(colour = "black"))+
  theme(legend.position = "none")

dog<-aov(prey.oc~as.factor(Local_volume),occupnacy)
summary(dog)
########################################################################
#Plots
a<-occupnacy%>%
  ggplot(aes(x=log.number.bottles,y=prey.oc,weight=n))+ 
  geom_point()+
  ggtitle("c)") +
  stat_smooth(method="glm", method.args=list(family=binomial(link = "logit")), se=FALSE) +
  scale_color_viridis_d()+
  labs(x="Metacommunity Size",y="Prey Occupancy")+
  theme(axis.line = element_line(colour = "black"),panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.border = element_blank(),panel.background = element_blank())#+ theme(legend.position = "none")

c<-occupnacy%>%
  ggplot(aes(x=nghbr.connect,y=prey.oc,weight=n))+ 
  geom_point()+
  ggtitle("d)") +
  stat_smooth(method="glm", method.args=list(family=binomial(link = "logit")), se=FALSE) +
  scale_color_viridis_d()+
  labs(x="Nearest Neighboor Connectivity",y="Prey Occupancy")+
  theme(axis.line = element_line(colour = "black"),panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.border = element_blank(),panel.background = element_blank())#+ theme(legend.position = "none")

d<-occupnacy%>%
  ggplot(aes(x=log.number.bottles,y=pred.oc,weight=n))+ 
  geom_point()+
  ggtitle("g)") +
  stat_smooth(method="glm", method.args=list(family=binomial(link = "logit")), se=FALSE) +
  scale_color_viridis_d()+
  labs(x="Metacommunity Size",y="Predator Occupancy")+
  theme(axis.line = element_line(colour = "black"),panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.border = element_blank(),panel.background = element_blank())#+ theme(legend.position = "none")

f<-occupnacy%>%
  ggplot(aes(x=nghbr.connect,y=pred.oc,weight=n))+ 
  geom_point()+
  ggtitle("h)") +
  stat_smooth(method="glm", method.args=list(family=binomial(link = "logit")), se=FALSE) +
  scale_color_viridis_d()+
  labs(x="Nearest Neighboor Connectivity",y="Predator Occupancy")+
  theme(axis.line = element_line(colour = "black"),panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.border = element_blank(),panel.background = element_blank())#+ theme(legend.position = "none")

op1<-occupnacy%>%
  ggplot(aes(x=as.factor(productivity),y=pred.oc,fill=as.factor(productivity)))+ 
  geom_boxplot()+
  ggtitle("e)") +
  scale_fill_viridis(discrete = TRUE)+
  labs(x="Productivity (g)",y="Predator Occupancy")+
  theme(axis.line = element_line(colour = "black"),panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.border = element_blank(),panel.background = element_blank())+ theme(legend.position = "none")

op2<-occupnacy%>%
  ggplot(aes(x=as.factor(productivity),y=prey.oc,fill=as.factor(productivity)))+ 
  geom_boxplot()+
  ggtitle("a)") +
  scale_fill_viridis(discrete = TRUE)+
  labs(x="Productivity (g)",y="Prey Occupancy")+
  theme(axis.line = element_line(colour = "black"),panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.border = element_blank(),panel.background = element_blank())+ theme(legend.position = "none")

opp1<-occupnacy%>%
  ggplot(aes(x=as.factor(predator),y=pred.oc,fill=as.factor(predator)))+ 
  geom_boxplot()+
  ggtitle("f)") +
  scale_fill_viridis(discrete = TRUE)+
  labs(x="Predator Identity",y="Predator Occupancy")+
  theme(axis.line = element_line(colour = "black"),panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.border = element_blank(),panel.background = element_blank())+ theme(legend.position = "none")+ theme(axis.text.x = element_text(face = "italic"))

opp2<-occupnacy%>%
  ggplot(aes(x=as.factor(predator),y=prey.oc,fill=as.factor(predator)))+ 
  geom_boxplot()+
  ggtitle("b)") +
  scale_fill_viridis(discrete = TRUE)+
  labs(x="Predator Identity",y="Prey Occupancy")+
  theme(axis.line = element_line(colour = "black"),panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.border = element_blank(),panel.background = element_blank())+ theme(legend.position = "none")+ theme(axis.text.x = element_text(face = "italic"))

fig3_occ <- cowplot::ggdraw() +
  cowplot::draw_label("Figure 3:", x = 0, y = 1, hjust = 0, vjust = 1, fontface = "bold") +
  cowplot::draw_plot(cowplot::plot_grid(op2,opp2,a,c,op1,opp1,d,f,nrow=2), x = 0.02, y = 0.03, width = 0.96, height = 0.92)

fig3_occ

if (exists("save_figure", mode = "function", inherits = TRUE)) {
  save_figure("Fig3", fig3_occ, width = 11, height = 8.5)
}


################################################################################################################################################
#Prey

#https://math.stackexchange.com/questions/161565/what-is-the-total-number-of-combinations-of-5-items-together-when-there-are-no-d
y <- cbind(occupnacy$prey.occupany, occupnacy$n)

mod0<-glm(y~as.factor(productivity),family=binomial(link="logit"),data=occupnacy)
mod1<-glm(y~log.number.bottles,family=binomial(link="logit"),data=occupnacy)
mod2<-glm(y~nghbr.connect,family=binomial(link="logit"),data=occupnacy)
mod3<-glm(y~as.factor(predator),family=binomial(link="logit"),data=occupnacy)

mod4<-glm(y~as.factor(productivity)+log.number.bottles,family=binomial(link="logit"),data=occupnacy)
mod5<-glm(y~as.factor(productivity)+nghbr.connect,family=binomial(link="logit"),data=occupnacy)
mod6<-glm(y~as.factor(productivity)+as.factor(predator),family=binomial(link="logit"),data=occupnacy)
mod7<-glm(y~log.number.bottles+nghbr.connect,family=binomial(link="logit"),data=occupnacy)
mod8<-glm(y~log.number.bottles+as.factor(predator),family=binomial(link="logit"),data=occupnacy)
mod9<-glm(y~nghbr.connect+as.factor(predator),family=binomial(link="logit"),data=occupnacy)

mod10<-glm(y~as.factor(productivity)+log.number.bottles+nghbr.connect,family=binomial(link="logit"),data=occupnacy)
mod11<-glm(y~as.factor(productivity)+log.number.bottles+as.factor(predator),family=binomial(link="logit"),data=occupnacy)
mod12<-glm(y~as.factor(productivity)+nghbr.connect+as.factor(predator),family=binomial(link="logit"),data=occupnacy)
mod13<-glm(y~log.number.bottles+nghbr.connect+as.factor(predator),family=binomial(link="logit"),data=occupnacy)

mod14<-glm(y~as.factor(productivity)+log.number.bottles+nghbr.connect+as.factor(predator),family=binomial(link="logit"),data=occupnacy)

nullmod<-glm(y~1,family=binomial(link="logit"),data=occupnacy)

reported.table2 <- bbmle::AICtab(mod0,mod1,mod2,mod3,mod4,mod5,mod6,mod7,mod8,mod9,mod10,mod11,mod12,mod13,mod14,nullmod,weights = TRUE, sort = F)
if (exists("save_table", mode = "function", inherits = TRUE)) {
  save_table("TableS2_local_prey_occupancy", reported.table2)
}
reported.table2

plot_model(mod14)
check_collinearity(mod14)
summary(mod14)
summary(mod0)
summary(mod1)
summary(mod2)
summary(mod3)


pseudoR0 <- ((mod0$null.deviance-mod0$deviance)/mod0$null.deviance)
pseudoR1 <- ((mod1$null.deviance-mod1$deviance)/mod1$null.deviance)
pseudoR2 <- ((mod2$null.deviance-mod2$deviance)/mod2$null.deviance)
pseudoR3 <- ((mod3$null.deviance-mod3$deviance)/mod3$null.deviance)
pseudoR4 <- ((mod4$null.deviance-mod4$deviance)/mod4$null.deviance)
pseudoR5 <- ((mod5$null.deviance-mod5$deviance)/mod5$null.deviance)
pseudoR6 <- ((mod6$null.deviance-mod6$deviance)/mod6$null.deviance)
pseudoR7 <- ((mod7$null.deviance-mod7$deviance)/mod7$null.deviance)
pseudoR8 <- ((mod8$null.deviance-mod8$deviance)/mod8$null.deviance)
pseudoR9 <- ((mod9$null.deviance-mod9$deviance)/mod9$null.deviance)
pseudoR10 <- ((mod10$null.deviance-mod10$deviance)/mod10$null.deviance)
pseudoR11 <- ((mod11$null.deviance-mod11$deviance)/mod11$null.deviance)
pseudoR12 <- ((mod12$null.deviance-mod12$deviance)/mod12$null.deviance)
pseudoR13 <- ((mod13$null.deviance-mod13$deviance)/mod13$null.deviance)
pseudoR14 <- ((mod14$null.deviance-mod14$deviance)/mod14$null.deviance)
pseudoRnullmod <- ((nullmod$null.deviance-nullmod$deviance)/nullmod$null.deviance)

r2<-c(pseudoR0,pseudoR1,pseudoR2,pseudoR3,pseudoR4,pseudoR5,pseudoR6,pseudoR7,pseudoR8,pseudoR9,pseudoR10,pseudoR11,pseudoR12,pseudoR13,pseudoR14,pseudoRnullmod)
r22<-as.data.frame(r2, ncol=1)
r22


#Predator
y <- cbind(occupnacy$pred.occupany, occupnacy$n)

mod0<-glm(y~as.factor(productivity),family=binomial(link="logit"),data=occupnacy)
mod1<-glm(y~log.number.bottles,family=binomial(link="logit"),data=occupnacy)
mod2<-glm(y~nghbr.connect,family=binomial(link="logit"),data=occupnacy)
mod3<-glm(y~as.factor(predator),family=binomial(link="logit"),data=occupnacy)

mod4<-glm(y~as.factor(productivity)+log.number.bottles,family=binomial(link="logit"),data=occupnacy)
mod5<-glm(y~as.factor(productivity)+nghbr.connect,family=binomial(link="logit"),data=occupnacy)
mod6<-glm(y~as.factor(productivity)+as.factor(predator),family=binomial(link="logit"),data=occupnacy)
mod7<-glm(y~log.number.bottles+nghbr.connect,family=binomial(link="logit"),data=occupnacy)
mod8<-glm(y~log.number.bottles+as.factor(predator),family=binomial(link="logit"),data=occupnacy)
mod9<-glm(y~nghbr.connect+as.factor(predator),family=binomial(link="logit"),data=occupnacy)

mod10<-glm(y~as.factor(productivity)+log.number.bottles+nghbr.connect,family=binomial(link="logit"),data=occupnacy)
mod11<-glm(y~as.factor(productivity)+log.number.bottles+as.factor(predator),family=binomial(link="logit"),data=occupnacy)
mod12<-glm(y~as.factor(productivity)+nghbr.connect+as.factor(predator),family=binomial(link="logit"),data=occupnacy)
mod13<-glm(y~log.number.bottles+nghbr.connect+as.factor(predator),family=binomial(link="logit"),data=occupnacy)

mod14<-glm(y~as.factor(productivity)+log.number.bottles+nghbr.connect+as.factor(predator),family=binomial(link="logit"),data=occupnacy)

nullmod<-glm(y~1,family=binomial(link="logit"),data=occupnacy)

reported.table2 <- bbmle::AICtab(mod0,mod1,mod2,mod3,mod4,mod5,mod6,mod7,mod8,mod9,mod10,mod11,mod12,mod13,mod14,nullmod,weights = TRUE, sort = F)
if (exists("save_table", mode = "function", inherits = TRUE)) {
  save_table("TableS2_local_predator_occupancy", reported.table2)
}
reported.table2

plot_model(mod14)
check_collinearity(mod14)
summary(mod14)
summary(mod0)
summary(mod1)
summary(mod2)
summary(mod3)

pseudoR0 <- ((mod0$null.deviance-mod0$deviance)/mod0$null.deviance)
pseudoR1 <- ((mod1$null.deviance-mod1$deviance)/mod1$null.deviance)
pseudoR2 <- ((mod2$null.deviance-mod2$deviance)/mod2$null.deviance)
pseudoR3 <- ((mod3$null.deviance-mod3$deviance)/mod3$null.deviance)
pseudoR4 <- ((mod4$null.deviance-mod4$deviance)/mod4$null.deviance)
pseudoR5 <- ((mod5$null.deviance-mod5$deviance)/mod5$null.deviance)
pseudoR6 <- ((mod6$null.deviance-mod6$deviance)/mod6$null.deviance)
pseudoR7 <- ((mod7$null.deviance-mod7$deviance)/mod7$null.deviance)
pseudoR8 <- ((mod8$null.deviance-mod8$deviance)/mod8$null.deviance)
pseudoR9 <- ((mod9$null.deviance-mod9$deviance)/mod9$null.deviance)
pseudoR10 <- ((mod10$null.deviance-mod10$deviance)/mod10$null.deviance)
pseudoR11 <- ((mod11$null.deviance-mod11$deviance)/mod11$null.deviance)
pseudoR12 <- ((mod12$null.deviance-mod12$deviance)/mod12$null.deviance)
pseudoR13 <- ((mod13$null.deviance-mod13$deviance)/mod13$null.deviance)
pseudoR14 <- ((mod14$null.deviance-mod14$deviance)/mod14$null.deviance)
pseudoRnullmod <- ((nullmod$null.deviance-nullmod$deviance)/nullmod$null.deviance)

r2<-c(pseudoR0,pseudoR1,pseudoR2,pseudoR3,pseudoR4,pseudoR5,pseudoR6,pseudoR7,pseudoR8,pseudoR9,pseudoR10,pseudoR11,pseudoR12,pseudoR13,pseudoR14,pseudoRnullmod)
r22<-as.data.frame(r2, ncol=1)
r22

######################################################################################################################################################
#Network level

Ext_col_data_network<-newer_pa_datas%>%
  filter(day > 3 & day < 75)%>%
  #filter(day < 75)%>%
  #filter(day  > 75 & day < 150)%>%
  #filter(day  > 150)%>%
  group_by(predator,prey,productivity,network.syn.lap,number.bottles,replicate,structure,media,year,day,volume.L,Pred.attack.rate) %>%
  # NOTE: manuscript used summarise() here, which in old dplyr returned one row per
  # bottle-day (net.oc is per-bottle). reframe() reproduces that exactly; modern
  # summarise() errors on the length-n net.oc. This makes regional occupancy the
  # mean of raw bottle-day occupancy (matches manuscript Fig S2 / Table S2).
  reframe(prey.dens=sum(ln.prey),pred.dens=sum(ln.pred),
            total.vol=sum(volume.L),
            av.nghbr.connect=mean(nghbr.connect),
            prey.net.oc=if_else(prey.oc>0,1,0),pred.net.oc=if_else(pred.oc>0,1,0))%>%
  ungroup()%>%
  mutate(prey.unoccupied=if_else(prey.net.oc==1,0,1),prey.occupied=if_else(prey.net.oc==1,1,0),
         pred.unoccupied=if_else(pred.net.oc==1,0,1),pred.occupied=if_else(pred.net.oc==1,1,0))%>%
  group_by(structure,replicate, av.nghbr.connect,predator,prey, productivity,year,number.bottles,network.syn.lap)%>%
  summarise(n=n(),
            pred.attack=mean(Pred.attack.rate),
            prey.occupany =sum(prey.occupied), prey.absence=sum(prey.unoccupied),
            pred.occupany =sum(pred.occupied), pred.absence=sum(pred.unoccupied),
            prey.oc=prey.occupany/n,pred.oc=pred.occupany/n,
            prey.non.oc=prey.absence/n,pred.non.oc=pred.absence/n,
            prey=prey.absence/prey.occupany,prey1=prey.occupany/prey.absence)%>%
  #left_join(reg.all, by=c("structure","replicate", "av.nghbr.connect","predator","prey", "productivity","year"))%>%
  mutate(log.number.bottles=log(number.bottles+1))%>%
  mutate(log.network.syn.lap=log(network.syn.lap+1))%>%
  filter(av.nghbr.connect>0)


#Network Occupnacy
prey.a<-Ext_col_data_network%>%
  filter(number.bottles>1)%>%
  ggplot(aes(x=as.factor(productivity),y=prey.oc,fill=as.factor(productivity)))+ 
  geom_boxplot()+
  ggtitle("a)") +
  scale_fill_viridis(discrete = TRUE)+
  labs(x="Productivity (g)",y="Prey Occupancy")+
  theme(axis.line = element_line(colour = "black"),panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.border = element_blank(),panel.background = element_blank())+ theme(legend.position = "none")

pred.a<-Ext_col_data_network%>%
  filter(number.bottles>1)%>%
  ggplot(aes(x=as.factor(productivity),y=pred.oc,fill=as.factor(productivity)))+ 
  geom_boxplot()+
  ggtitle("e)") +
  scale_fill_viridis(discrete = TRUE)+
  labs(x="Productivity (g)",y="Predator Occupancy")+
  theme(axis.line = element_line(colour = "black"),panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.border = element_blank(),panel.background = element_blank())+ theme(legend.position = "none")

prey.atk.a<-Ext_col_data_network%>%
  filter(number.bottles>1)%>%
  ggplot(aes(x=as.factor(predator),y=prey.oc,fill=as.factor(predator)))+ 
  geom_boxplot()+
  ggtitle("b)") +
  scale_fill_viridis(discrete = TRUE)+
  labs(x="Predator Identity",y="Prey Occupancy")+
  theme(axis.line = element_line(colour = "black"),panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.border = element_blank(),panel.background = element_blank())+ theme(legend.position = "none")+ theme(axis.text.x = element_text(face = "italic"))

pred.atk.a<-Ext_col_data_network%>%
  filter(number.bottles>1)%>%
  ggplot(aes(x=as.factor(predator),y=pred.oc,fill=as.factor(predator)))+ 
  geom_boxplot()+
  ggtitle("f)") +
  scale_fill_viridis(discrete = TRUE)+
  labs(x="Predator Identity",y="Predator Occupancy")+
  theme(axis.line = element_line(colour = "black"),panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.border = element_blank(),panel.background = element_blank())+ theme(legend.position = "none")+ theme(axis.text.x = element_text(face = "italic"))


a<-Ext_col_data_network%>%
  ggplot(aes(x=log.number.bottles,y=prey.oc, weight=n))+ 
  geom_point()+
  ggtitle("c)") +
  stat_smooth(method="glm", method.args=list(family=binomial(link = "logit")), se=FALSE) +
  scale_color_viridis_d()+
  labs(x="Metacommunity Size",y="Prey Occupancy")+
  theme(axis.line = element_line(colour = "black"),panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.border = element_blank(),panel.background = element_blank())#+ theme(legend.position = "none")

c<-Ext_col_data_network%>%
  ggplot(aes(x=av.nghbr.connect,y=prey.oc,weight=n))+ 
  geom_point()+
  ggtitle("d)") +
  stat_smooth(method="glm", method.args=list(family=binomial(link = "logit")), se=FALSE) +
  scale_color_viridis_d()+
  labs(x="Nearest Neighboor Connectivity",y="Prey Occupancy")+
  theme(axis.line = element_line(colour = "black"),panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.border = element_blank(),panel.background = element_blank())#+ theme(legend.position = "none")

d<-Ext_col_data_network%>%
  ggplot(aes(x=log.number.bottles,y=pred.oc,weight=n))+ 
  geom_point()+
  ggtitle("g)") +
  stat_smooth(method="glm", method.args=list(family=binomial(link = "logit")), se=FALSE) +
  scale_color_viridis_d()+
  labs(x="Metacommunity Size",y="Predator Occupancy")+
  theme(axis.line = element_line(colour = "black"),panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.border = element_blank(),panel.background = element_blank())#+ theme(legend.position = "none")

f<-Ext_col_data_network%>%
  ggplot(aes(x=av.nghbr.connect,y=pred.oc,weight=n))+ 
  geom_point()+
  ggtitle("h)") +
  stat_smooth(method="glm", method.args=list(family=binomial(link = "logit")), se=FALSE) +
  scale_color_viridis_d()+
  labs(x="Nearest Neighboor Connectivity",y="Predator Occupancy")+
  theme(axis.line = element_line(colour = "black"),panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.border = element_blank(),panel.background = element_blank())#+ theme(legend.position = "none")


fig_s2 <- cowplot::plot_grid(prey.a,prey.atk.a,a,c,pred.a,pred.atk.a,d,f,nrow=2)
if (exists("save_figure", mode = "function", inherits = TRUE)) {
  save_figure("FigS2", fig_s2, width = 11, height = 8.5)
}


##########################################################################
#2) Regional GLMs

################################################################################################################################################
#Prey
y <- cbind(Ext_col_data_network$prey.occupany, Ext_col_data_network$prey.absence)

mod0<-glm(y~as.factor(productivity),family=binomial(link="logit"),data=Ext_col_data_network)
mod1<-glm(y~log.number.bottles,family=binomial(link="logit"),data=Ext_col_data_network)
mod2<-glm(y~av.nghbr.connect,family=binomial(link="logit"),data=Ext_col_data_network)
mod3<-glm(y~as.factor(predator),family=binomial(link="logit"),data=Ext_col_data_network)

mod4<-glm(y~as.factor(productivity)+log.number.bottles,family=binomial(link="logit"),data=Ext_col_data_network)
mod5<-glm(y~as.factor(productivity)+av.nghbr.connect,family=binomial(link="logit"),data=Ext_col_data_network)
mod6<-glm(y~as.factor(productivity)+as.factor(predator),family=binomial(link="logit"),data=Ext_col_data_network)
mod7<-glm(y~log.number.bottles+av.nghbr.connect,family=binomial(link="logit"),data=Ext_col_data_network)
mod8<-glm(y~log.number.bottles+as.factor(predator),family=binomial(link="logit"),data=Ext_col_data_network)
mod9<-glm(y~av.nghbr.connect+as.factor(predator),family=binomial(link="logit"),data=Ext_col_data_network)

mod10<-glm(y~as.factor(productivity)+log.number.bottles+av.nghbr.connect,family=binomial(link="logit"),data=Ext_col_data_network)
mod11<-glm(y~as.factor(productivity)+log.number.bottles+as.factor(predator),family=binomial(link="logit"),data=Ext_col_data_network)
mod12<-glm(y~as.factor(productivity)+av.nghbr.connect+as.factor(predator),family=binomial(link="logit"),data=Ext_col_data_network)
mod13<-glm(y~log.number.bottles+av.nghbr.connect+as.factor(predator),family=binomial(link="logit"),data=Ext_col_data_network)

mod14<-glm(y~as.factor(productivity)+log.number.bottles+av.nghbr.connect+as.factor(predator),family=binomial(link="logit"),data=Ext_col_data_network)

nullmod<-glm(y~1,family=binomial(link="logit"),data=Ext_col_data_network)

reported.table2 <- bbmle::AICtab(mod0,mod1,mod2,mod3,mod4,mod5,mod6,mod7,mod8,mod9,mod10,mod11,mod12,mod13,mod14,nullmod,weights = TRUE, sort = F)
if (exists("save_table", mode = "function", inherits = TRUE)) {
  save_table("TableS2_regional_prey_occupancy", reported.table2)
}
reported.table2

plot_model(mod14)
check_collinearity(mod14)
summary(mod14)
summary(mod0)
summary(mod1)
summary(mod2)
summary(mod3)


pseudoR0 <- ((mod0$null.deviance-mod0$deviance)/mod0$null.deviance)
pseudoR1 <- ((mod1$null.deviance-mod1$deviance)/mod1$null.deviance)
pseudoR2 <- ((mod2$null.deviance-mod2$deviance)/mod2$null.deviance)
pseudoR3 <- ((mod3$null.deviance-mod3$deviance)/mod3$null.deviance)
pseudoR4 <- ((mod4$null.deviance-mod4$deviance)/mod4$null.deviance)
pseudoR5 <- ((mod5$null.deviance-mod5$deviance)/mod5$null.deviance)
pseudoR6 <- ((mod6$null.deviance-mod6$deviance)/mod6$null.deviance)
pseudoR7 <- ((mod7$null.deviance-mod7$deviance)/mod7$null.deviance)
pseudoR8 <- ((mod8$null.deviance-mod8$deviance)/mod8$null.deviance)
pseudoR9 <- ((mod9$null.deviance-mod9$deviance)/mod9$null.deviance)
pseudoR10 <- ((mod10$null.deviance-mod10$deviance)/mod10$null.deviance)
pseudoR11 <- ((mod11$null.deviance-mod11$deviance)/mod11$null.deviance)
pseudoR12 <- ((mod12$null.deviance-mod12$deviance)/mod12$null.deviance)
pseudoR13 <- ((mod13$null.deviance-mod13$deviance)/mod13$null.deviance)
pseudoR14 <- ((mod14$null.deviance-mod14$deviance)/mod14$null.deviance)
pseudoRnullmod <- ((nullmod$null.deviance-nullmod$deviance)/nullmod$null.deviance)

r2<-c(pseudoR0,pseudoR1,pseudoR2,pseudoR3,pseudoR4,pseudoR5,pseudoR6,pseudoR7,pseudoR8,pseudoR9,pseudoR10,pseudoR11,pseudoR12,pseudoR13,pseudoR14,pseudoRnullmod)
r22<-as.data.frame(r2, ncol=1)
r22


###pred 
y <- cbind(Ext_col_data_network$pred.occupany, Ext_col_data_network$pred.absence)

mod0<-glm(y~as.factor(productivity),family=binomial(link="logit"),data=Ext_col_data_network)
mod1<-glm(y~log.number.bottles,family=binomial(link="logit"),data=Ext_col_data_network)
mod2<-glm(y~av.nghbr.connect,family=binomial(link="logit"),data=Ext_col_data_network)
mod3<-glm(y~as.factor(predator),family=binomial(link="logit"),data=Ext_col_data_network)

mod4<-glm(y~as.factor(productivity)+log.number.bottles,family=binomial(link="logit"),data=Ext_col_data_network)
mod5<-glm(y~as.factor(productivity)+av.nghbr.connect,family=binomial(link="logit"),data=Ext_col_data_network)
mod6<-glm(y~as.factor(productivity)+as.factor(predator),family=binomial(link="logit"),data=Ext_col_data_network)
mod7<-glm(y~log.number.bottles+av.nghbr.connect,family=binomial(link="logit"),data=Ext_col_data_network)
mod8<-glm(y~log.number.bottles+as.factor(predator),family=binomial(link="logit"),data=Ext_col_data_network)
mod9<-glm(y~av.nghbr.connect+as.factor(predator),family=binomial(link="logit"),data=Ext_col_data_network)

mod10<-glm(y~as.factor(productivity)+log.number.bottles+av.nghbr.connect,family=binomial(link="logit"),data=Ext_col_data_network)
mod11<-glm(y~as.factor(productivity)+log.number.bottles+as.factor(predator),family=binomial(link="logit"),data=Ext_col_data_network)
mod12<-glm(y~as.factor(productivity)+av.nghbr.connect+as.factor(predator),family=binomial(link="logit"),data=Ext_col_data_network)
mod13<-glm(y~log.number.bottles+av.nghbr.connect+as.factor(predator),family=binomial(link="logit"),data=Ext_col_data_network)

mod14<-glm(y~as.factor(productivity)+log.number.bottles+av.nghbr.connect+as.factor(predator),family=binomial(link="logit"),data=Ext_col_data_network)

nullmod<-glm(y~1,family=binomial(link="logit"),data=Ext_col_data_network)

reported.table2 <- bbmle::AICtab(mod0,mod1,mod2,mod3,mod4,mod5,mod6,mod7,mod8,mod9,mod10,mod11,mod12,mod13,mod14,nullmod,weights = TRUE, sort = F)
if (exists("save_table", mode = "function", inherits = TRUE)) {
  save_table("TableS2_regional_predator_occupancy", reported.table2)
}
reported.table2

plot_model(mod14)
check_collinearity(mod14)
summary(mod14)
summary(mod0)
summary(mod1)
summary(mod2)
summary(mod3)

pseudoR0 <- ((mod0$null.deviance-mod0$deviance)/mod0$null.deviance)
pseudoR1 <- ((mod1$null.deviance-mod1$deviance)/mod1$null.deviance)
pseudoR2 <- ((mod2$null.deviance-mod2$deviance)/mod2$null.deviance)
pseudoR3 <- ((mod3$null.deviance-mod3$deviance)/mod3$null.deviance)
pseudoR4 <- ((mod4$null.deviance-mod4$deviance)/mod4$null.deviance)
pseudoR5 <- ((mod5$null.deviance-mod5$deviance)/mod5$null.deviance)
pseudoR6 <- ((mod6$null.deviance-mod6$deviance)/mod6$null.deviance)
pseudoR7 <- ((mod7$null.deviance-mod7$deviance)/mod7$null.deviance)
pseudoR8 <- ((mod8$null.deviance-mod8$deviance)/mod8$null.deviance)
pseudoR9 <- ((mod9$null.deviance-mod9$deviance)/mod9$null.deviance)
pseudoR10 <- ((mod10$null.deviance-mod10$deviance)/mod10$null.deviance)
pseudoR11 <- ((mod11$null.deviance-mod11$deviance)/mod11$null.deviance)
pseudoR12 <- ((mod12$null.deviance-mod12$deviance)/mod12$null.deviance)
pseudoR13 <- ((mod13$null.deviance-mod13$deviance)/mod13$null.deviance)
pseudoR14 <- ((mod14$null.deviance-mod14$deviance)/mod14$null.deviance)
pseudoRnullmod <- ((nullmod$null.deviance-nullmod$deviance)/nullmod$null.deviance)

r2<-c(pseudoR0,pseudoR1,pseudoR2,pseudoR3,pseudoR4,pseudoR5,pseudoR6,pseudoR7,pseudoR8,pseudoR9,pseudoR10,pseudoR11,pseudoR12,pseudoR13,pseudoR14,pseudoRnullmod)
r22<-as.data.frame(r2, ncol=1)
r22


###########################################################################################################################