#Time to Extinction Analysis: Figure 2 and Table S1; Fig. S1
##################################################################################################################################
if (!exists("loc.all", inherits = TRUE)) {
  source("s0_load_data.R")
}
#Local

loc.all$pred.prey.prod<-as.factor(loc.all$pred.prey.prod)
levels(loc.all$pred.prey.prod)

loc.all<-loc.all%>%
  mutate(Local_volume=if_else(year=="2010" , "32mL",if_else(year =="1996" ,"32mL","50mL")))
####################################################################################################################################

#Time to Ext Figs
p1<-loc.all%>%
  filter(number.bottles>1)%>%
  ggplot(aes(x=as.factor(predator),y=prey.time.2.ext, fill=as.factor(predator)))+
  geom_boxplot()+
  scale_fill_viridis(discrete=T)+
  ggtitle("b)") +
  ylab("Prey Time to Extinction")+
  xlab("Predator Identity")+
  theme_bw()+ theme(panel.grid.major = element_blank(),panel.grid.minor = element_blank(),panel.border = element_rect(colour = "black"))+
  theme(legend.position = "none")+ theme(axis.text.x = element_text(face = "italic"))

p5<-loc.all%>%
  filter(number.bottles>1)%>%
  ggplot(aes(x=as.factor(predator),y=pred.time.2.ext, fill=as.factor(predator)))+
  geom_boxplot()+
  scale_fill_viridis(discrete=T)+
  #ggtitle("e)") +
  ggtitle("f)") +
  ylab("Predator Time to Extinction")+
  xlab("Predator Identity")+
  theme_bw()+ theme(panel.grid.major = element_blank(),panel.grid.minor = element_blank(),panel.border = element_rect(colour = "black"))+
  theme(legend.position = "none")+ theme(axis.text.x = element_text(face = "italic"))

e1<-loc.all%>%
  filter(number.bottles>1)%>%
  ggplot(aes(x=as.factor(productivity),y=prey.time.2.ext, fill=as.factor(productivity)))+
  geom_boxplot()+
  scale_fill_viridis(discrete=T)+
  ggtitle("a)") +
  ylab("Prey Time to Extinction")+
  xlab("Productivity")+
  theme_bw()+ theme(panel.grid.major = element_blank(),panel.grid.minor = element_blank(),panel.border = element_rect(colour = "black"))+
  theme(legend.position = "none")


e5<-loc.all%>%
  filter(number.bottles>1)%>%
  ggplot(aes(x=as.factor(productivity),y=pred.time.2.ext, fill=as.factor(productivity)))+
  geom_boxplot()+
  scale_fill_viridis(discrete=T)+
  #ggtitle("e)") +
  ggtitle("e)") +
  ylab("Predator Time to Extinction")+
  xlab("Productivity")+
  theme_bw()+ theme(panel.grid.major = element_blank(),panel.grid.minor = element_blank(),panel.border = element_rect(colour = "black"))+
  theme(legend.position = "none")

e2<-loc.all%>%
  filter(number.bottles>1)%>%
  ggplot(aes(x=log.number.bottles,y=prey.time.2.ext))+
  geom_point()+#geom_smooth(method = "lm")+
  stat_smooth(method="glm", method.args=list(family=poisson(link="log")), se=FALSE) +
  scale_color_viridis(discrete = TRUE)+
  ggtitle("c)") +
  xlab("Metacommunity Size")+ ylab("Prey Time to Extinction")+
  theme_bw()+ theme(panel.grid.major = element_blank(),panel.grid.minor = element_blank(),panel.border = element_rect(colour = "black"))+
  theme(legend.position = "none")

e4<-loc.all%>%
  filter(number.bottles>1)%>%
  ggplot(aes(x=nghbr.connect,y=prey.time.2.ext))+
  geom_point()+#geom_smooth(method = "lm")+
  stat_smooth(method="glm", method.args=list(family=poisson(link="log")), se=FALSE) +
  scale_color_viridis(discrete = TRUE)+
  #ggtitle("d)") +
  ggtitle("d)") +
  xlab("Nearest Neighboor Connectivity")+ ylab("Prey Time to Extinction")+
  theme_bw()+ theme(panel.grid.major = element_blank(),panel.grid.minor = element_blank(),panel.border = element_rect(colour = "black"))+
  theme(legend.position = "none")

e6<-loc.all%>%
  filter(number.bottles>1)%>%
  ggplot(aes(x=log.number.bottles,y=pred.time.2.ext))+
  geom_point()+#geom_smooth(method = "lm")+
  stat_smooth(method="glm", method.args=list(family=poisson(link="log")), se=FALSE) +
  scale_color_viridis(discrete = TRUE)+
  #ggtitle("f)") +
  ggtitle("g)") +
  xlab("Metacommunity Size")+ ylab("Predator Time to Extinction")+
  theme_bw()+ theme(panel.grid.major = element_blank(),panel.grid.minor = element_blank(),panel.border = element_rect(colour = "black"))+
  theme(legend.position = "none")

e8<-loc.all%>%
  filter(number.bottles>1)%>%
  ggplot(aes(x=nghbr.connect,y=pred.time.2.ext))+
  geom_point()+#geom_smooth(method = "lm")+
  stat_smooth(method="glm", method.args=list(family=poisson(link="log")), se=FALSE) +
  scale_color_viridis(discrete = TRUE)+
  #ggtitle("h)") +
  ggtitle("h)") +
  xlab("Nearest Neighboor Connectivity")+ ylab("Predator Time to Extinction")+
  theme_bw()+ theme(panel.grid.major = element_blank(),panel.grid.minor = element_blank(),panel.border = element_rect(colour = "black"))+
  theme(legend.position = "none")

fig2 <- cowplot::plot_grid(e1,p1,e2,e4,e5,p5,e6,e8, nrow=2)
if (exists("save_figure", mode = "function", inherits = TRUE)) {
  save_figure("Fig2", fig2, width = 11, height = 8.5)
}


loc.all%>%
  filter(number.bottles>1)%>%
  ggplot(aes(x=as.factor(Local_volume),y=prey.time.2.ext, fill=as.factor(Local_volume)))+
  geom_boxplot()+
  scale_fill_viridis(discrete=T)+
  #ggtitle("e)") +
  ggtitle("e)") +
  ylab("Predator Time to Extinction")+
  xlab("Local Volume Size")+
  theme_bw()+ theme(panel.grid.major = element_blank(),panel.grid.minor = element_blank(),panel.border = element_rect(colour = "black"))+
  theme(legend.position = "none")

dog<-aov(prey.time.2.ext~as.factor(Local_volume),loc.all)
summary(dog)
####################################################################################################################################
#GLMS

#Prey

y<-loc.all$prey.time.2.ext

mod0<-glm(y~as.factor(productivity),family=poisson(link="log"),data=loc.all)
mod1<-glm(y~log.number.bottles,family=poisson(link="log"),data=loc.all)
mod2<-glm(y~nghbr.connect,family=poisson(link="log"),data=loc.all)
mod3<-glm(y~as.factor(predator),family=poisson(link="log"),data=loc.all)
# mod15<-glm(y~as.factor(data_source),family=poisson(link="log"),data=loc.all)  # 'data_source' column not present in loc.all
# summary(mod15)
mod4<-glm(y~as.factor(productivity)+log.number.bottles,family=poisson(link="log"),data=loc.all)
mod5<-glm(y~as.factor(productivity)+nghbr.connect,family=poisson(link="log"),data=loc.all)
mod6<-glm(y~as.factor(productivity)+as.factor(predator),family=poisson(link="log"),data=loc.all)
mod7<-glm(y~log.number.bottles+nghbr.connect,family=poisson(link="log"),data=loc.all)
mod8<-glm(y~log.number.bottles+as.factor(predator),family=poisson(link="log"),data=loc.all)
mod9<-glm(y~nghbr.connect+as.factor(predator),family=poisson(link="log"),data=loc.all)

mod10<-glm(y~as.factor(productivity)+log.number.bottles+nghbr.connect,family=poisson(link="log"),data=loc.all)
mod11<-glm(y~as.factor(productivity)+log.number.bottles+as.factor(predator),family=poisson(link="log"),data=loc.all)
mod12<-glm(y~as.factor(productivity)+nghbr.connect+as.factor(predator),family=poisson(link="log"),data=loc.all)
mod13<-glm(y~log.number.bottles+nghbr.connect+as.factor(predator),family=poisson(link="log"),data=loc.all)

mod14<-glm(y~as.factor(productivity)+log.number.bottles+nghbr.connect+as.factor(predator),family=poisson(link="log"),data=loc.all)

nullmod<-glm(y~1,family=poisson(link="log"),data=loc.all)

reported.table2 <- bbmle::AICtab(mod0,mod1,mod2,mod3,mod4,mod5,mod6,mod7,mod8,mod9,mod10,mod11,mod12,mod13,mod14,nullmod,weights = TRUE, sort = F)
if (exists("save_table", mode = "function", inherits = TRUE)) {
  save_table("TableS1_local_prey_extinction", reported.table2)
}
reported.table2

#plot_model(mod14)
check_collinearity(mod14)
summary(mod14)
summary(mod0)
summary(mod1)
summary(mod2)
summary(mod3)

predict<-predict(mod14)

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


############################################################################################################
#Pred
y<-loc.all$pred.time.2.ext

mod0<-glm(y~as.factor(productivity),family=poisson(link="log"),data=loc.all)
mod1<-glm(y~log.number.bottles,family=poisson(link="log"),data=loc.all)
mod2<-glm(y~nghbr.connect,family=poisson(link="log"),data=loc.all)
mod3<-glm(y~as.factor(predator),family=poisson(link="log"),data=loc.all)
#mod15<-glm(y~as.factor(data_source),family=poisson(link="log"),data=loc.all)
#summary(mod15)

mod4<-glm(y~as.factor(productivity)+log.number.bottles,family=poisson(link="log"),data=loc.all)
mod5<-glm(y~as.factor(productivity)+nghbr.connect,family=poisson(link="log"),data=loc.all)
mod6<-glm(y~as.factor(productivity)+as.factor(predator),family=poisson(link="log"),data=loc.all)
mod7<-glm(y~log.number.bottles+nghbr.connect,family=poisson(link="log"),data=loc.all)
mod8<-glm(y~log.number.bottles+as.factor(predator),family=poisson(link="log"),data=loc.all)
mod9<-glm(y~nghbr.connect+as.factor(predator),family=poisson(link="log"),data=loc.all)

mod10<-glm(y~as.factor(productivity)+log.number.bottles+nghbr.connect,family=poisson(link="log"),data=loc.all)
mod11<-glm(y~as.factor(productivity)+log.number.bottles+as.factor(predator),family=poisson(link="log"),data=loc.all)
mod12<-glm(y~as.factor(productivity)+nghbr.connect+as.factor(predator),family=poisson(link="log"),data=loc.all)
mod13<-glm(y~log.number.bottles+nghbr.connect+as.factor(predator),family=poisson(link="log"),data=loc.all)

mod14<-glm(y~as.factor(productivity)+log.number.bottles+nghbr.connect+as.factor(predator),family=poisson(link="log"),data=loc.all)
summary(mod14)
nullmod<-glm(y~1,family=poisson(link="log"),data=loc.all)

reported.table2 <- bbmle::AICtab(mod0,mod1,mod2,mod3,mod4,mod5,mod6,mod7,mod8,mod9,mod10,mod11,mod12,mod13,mod14,nullmod,weights = TRUE, sort = F)
if (exists("save_table", mode = "function", inherits = TRUE)) {
  save_table("TableS1_local_predator_extinction", reported.table2)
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

#Appendix S1 Figure 1
s1a<-loc.all%>%
  ggplot(aes(x=prey.ext,fill=prey.ext))+
  geom_bar(stat="count")+
  stat_count(geom = "text", colour = "black", size = 3.5,
             aes(label = ..count..),position=position_dodge(width=0.9), vjust=-0.25)+
  scale_fill_viridis_d() +
  ggtitle("a)") +
  ylab("Total Number of Local Prey Extinctions")+ylim(0,575)+xlab("")+
  theme_bw()+ theme(panel.grid.major = element_blank(),panel.grid.minor = element_blank(),panel.border = element_rect(colour = "black"))+
  theme(legend.position = "none")

s1b<-loc.all%>%
  ggplot(aes(x=pred.ext,fill=pred.ext))+
  geom_bar(stat="count")+
  stat_count(geom = "text", colour = "black", size = 3.5,
             aes(label = ..count..),position=position_dodge(width=0.9), vjust=-0.25)+
  scale_fill_viridis_d() +
  ggtitle("b)") +
  ylab("Total Number of Local Predator Extinctions")+ylim(0,575)+xlab("")+
  theme_bw()+ theme(panel.grid.major = element_blank(),panel.grid.minor = element_blank(),panel.border = element_rect(colour = "black"))+
  theme(legend.position = "none")

reg.all$reg.prey.ext<-factor(reg.all$reg.prey.ext, levels = c( "Extinctions","No Extinctions"))

s1c<-reg.all%>%
  ggplot(aes(x=reg.prey.ext,fill=reg.prey.ext))+
  geom_bar(stat="count")+
  scale_x_discrete(drop=FALSE)+
  stat_count(geom = "text", colour = "black", size = 3.5,
             aes(label = ..count..),position=position_dodge(width=0.9), vjust=-0.25)+
  scale_fill_manual(values=c("#FDE725FF","#440154FF"), drop=FALSE) +
  ggtitle("c)") +
  ylab("Total Number of Regional Prey Extinctions")+ylim(0,120)+xlab("")+
  theme_bw()+ theme(panel.grid.major = element_blank(),panel.grid.minor = element_blank(),panel.border = element_rect(colour = "black"))+
  theme(legend.position = "none")

s1d<-reg.all%>%
  ggplot(aes(x=reg.pred.ext,fill=reg.pred.ext))+
  geom_bar(stat="count")+
  stat_count(geom = "text", colour = "black", size = 3.5,
             aes(label = ..count..),position=position_dodge(width=0.9), vjust=-0.25)+
  scale_fill_viridis_d() +
  ggtitle("d)") +
  ylab("Total Number of Regional Predator Extinctions")+ylim(0,120)+xlab("")+
  theme_bw()+ theme(panel.grid.major = element_blank(),panel.grid.minor = element_blank(),panel.border = element_rect(colour = "black"))+
  theme(legend.position = "none")


fig_s1 <- cowplot::plot_grid(s1a,s1b,s1c,s1d, nrow=2)
if (exists("save_figure", mode = "function", inherits = TRUE)) {
  save_figure("FigS1", fig_s1, width = 8.5, height = 8.5)
}

################################################################################################################################################
