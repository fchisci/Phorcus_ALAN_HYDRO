library(readxl)
library(ggplot2)
library(glmmTMB)
library(sjPlot)
library(DHARMa)
library(performance)
library(ggeffects)
library(lsmeans)
library(multcomp)
library(effects)
library(ggbeeswarm)
library(onewaytests)
library(patchwork)
####Load the data from excel####

Monodonta<- read_excel("Phorcusturbinatus.xlsx")
#create database whit right data and right plot for the analysis
Monodonta2 <- subset(Monodonta,Monodonta$Spatial_Replication =="AB"|Monodonta$Spatial_Replication =="CD"| Monodonta$Spatial_Replication =="EF"|Monodonta$Spatial_Replication =="GH")
Monodontaplot <- subset(Monodonta2,Monodonta2$Zone =="Buio"|Monodonta2$Zone =="Faro"| Monodonta2$Zone =="LampBuio"|Monodonta2$Zone =="Lentisco")

#Set variable as factor or numeric
Monodontaplot$MOON<-as.factor(Monodontaplot$MOON)
Monodontaplot$Zone<-as.factor(Monodontaplot$Zone)
Monodontaplot$Time<-as.factor(Monodontaplot$Time)
Monodontaplot$LITUNLIT<-as.factor(Monodontaplot$LITUNLIT)
Monodontaplot$Boulder<-as.factor(Monodontaplot$Boulder)
Monodontaplot$Side<-as.factor(Monodontaplot$Side)
Monodontaplot$LITUNLIT<-as.factor(Monodontaplot$LITUNLIT)
Monodontaplot$Temp<-as.numeric(Monodontaplot$Temp)
Monodontaplot$Day<-as.factor(Monodontaplot$Day)
Monodontaplot$Spatial_Replication<-as.factor(Monodontaplot$Spatial_Replication)
#whit subset, create separated dataset for different observation times  
Monodontaplotmattina<-subset(Monodontaplot,Monodontaplot$Time =="Mattina")
Monodontaplottramonto<-subset(Monodontaplot,Monodontaplot$Time =="Tramonto")
MonodontaplotNotte1<-subset(Monodontaplot,Monodontaplot$Time =="Notte1")
MonodontaplotNotte2<-subset(Monodontaplot,Monodontaplot$Time =="Notte2")


#set right referements level
levels(Monodontaplotmattina$LITUNLIT)
table(Monodontaplotmattina$LITUNLIT)
Monodontaplotmattina<- within(Monodontaplotmattina,LITUNLIT<-relevel(LITUNLIT,ref = "UNLIT"))

levels(Monodontaplottramonto$LITUNLIT)
table(Monodontaplottramonto$LITUNLIT)
Monodontaplottramonto<- within(Monodontaplottramonto,LITUNLIT<-relevel(LITUNLIT,ref = "UNLIT"))

levels(MonodontaplotNotte1$LITUNLIT)
table(MonodontaplotNotte1$LITUNLIT)
MonodontaplotNotte1<- within(MonodontaplotNotte1,LITUNLIT<-relevel(LITUNLIT,ref = "UNLIT"))

levels(MonodontaplotNotte2$LITUNLIT)
table(MonodontaplotNotte2$LITUNLIT)
MonodontaplotNotte2<- within(MonodontaplotNotte2,LITUNLIT<-relevel(LITUNLIT,ref = "UNLIT"))

#whit subset, create separated dataset for different side of the boulders# 
MonodontaplotmattinaS<-subset(Monodontaplotmattina,Monodontaplotmattina$Side=="S")
MonodontaplottramontoS<-subset(Monodontaplottramonto,Monodontaplottramonto$Side=="S")
MonodontaplotmattinaL<-subset(Monodontaplotmattina,Monodontaplotmattina$Side=="L")
MonodontaplottramontoL<-subset(Monodontaplottramonto,Monodontaplottramonto$Side=="L")
MonodontaplotNotte1S<-subset(MonodontaplotNotte1,MonodontaplotNotte1$Side=="S")
MonodontaplotNotte1<-subset(Monodontaplot,Monodontaplot$Time =="Notte1")
MonodontaplotNotte1L<-subset(MonodontaplotNotte1,MonodontaplotNotte1$Side=="L")
MonodontaplotNotte2L<-subset(MonodontaplotNotte2,MonodontaplotNotte2$Side=="L")
MonodontaplotNotte2S<-subset(MonodontaplotNotte2,MonodontaplotNotte2$Side=="S")

####OW####
#Morning, Landward side
Modello_mattinaL_OW<-glmmTMB(OW~Temp+LITUNLIT+MOON+MOON:LITUNLIT+(1|Zone/Boulder/Spatial_Replication)+(1|Day),MonodontaplotmattinaL,family = "poisson",REML=FALSE)
summary(Modello_mattinaL_OW)
#Anova test
car::Anova(Modello_mattinaL_OW)
#Chek assumption with Dharma
check_overdispersion(Modello_mattinaL_OW)
Modello_mattinaL_OWcontrollo<-simulateResiduals(Modello_mattinaL_OW,n = 1000) 
plot(Modello_mattinaL_OWcontrollo)
testZeroInflation(Modello_mattinaL_OW)
testOutliers(Modello_mattinaL_OW)
#plotting 
pmatdL<-ggemmeans(Modello_mattinaL_OW,terms =c("LITUNLIT"))
pmatL <- plot(ggemmeans(Modello_mattinaL_OW, terms = c("LITUNLIT"))) +
  coord_cartesian(ylim = c(0, 8)) +
  labs(
    title = "Landward side",
    x = "ALAN",
    y = "Mean number of *P. turbinatus*"
  ) +
  theme_light(base_size = 15) +
  theme(
    text = element_text(size = 15, color = "black"),
    axis.title.y = ggtext::element_markdown(color = "black"),
    axis.title.x = element_text(color = "black"),
    axis.text = element_text(color = "black", face = "bold"),
    axis.line = element_line(color = "black", linewidth = 0.8),
    axis.ticks = element_line(color = "black", linewidth = 0.8),
    plot.title = element_blank(),
    plot.subtitle = element_blank()
  ) +
  geom_jitter(
    data = MonodontaplotmattinaL,
    aes(
      x = ifelse(LITUNLIT == "UNLIT", 1, 2),
      y = OW
    ),
    inherit.aes = FALSE,
    position = position_jitter(width = 0.15, height = 0, seed = 123),
    size = 2,
    alpha = 0.60,
    color = "red"
  )




pmatL
#results with emmeans and contrast LIT/UNLIT
lsm.ALL.temp <- lsmeans(Modello_mattinaL_OW, c("LITUNLIT"))
cld(lsm.ALL.temp, Letters=letters)
emm <- emmeans(Modello_mattinaL_OW,~LITUNLIT,type = "response")
summary(emm, infer = TRUE)
ratio <- contrast(
  emm,
  method = list("LIT / UNLIT" = c(-1, 1)),
  type = "response"
)
ratio
summary(ratio, type = "response", infer = TRUE)

pairs(emm, adjust = "tukey")
cld_res <- cld(emm, adjust = "tukey", Letters = letters, alpha = 0.05)
cld_res
#redifine plot 
ptwdL<-ggemmeans(Modello_mattinaL_OW,terms =c("LITUNLIT"))
figure1<-pmatL+geom_text(aes(label = cld_res$.group, y =  ptwdL$conf.high), vjust = -1)
figure1
#temperature 
mean(model.frame(Modello_tramontoL_OW)$Temp, na.rm = TRUE)

#Moon levels
levels(model.frame(Modello_mattinaL_OW)$MOON)

ref_grid(Modello_mattinaL_OW)@grid

#Temperature test#
plot(ggpredict(Modello_mattinaL_OW,terms =c("Temp")))+ylim(0,4)+labs(title="Landward side",tag=,subtitle="(Morning)",x ="Temperature (°C)", y="Mean number of *P.turbinatus*")+theme_light(base_size =15)+theme(text = element_text(size = 15),axis.title.y = ggtext::element_markdown())+theme(plot.title = element_text(hjust = 0.5),plot.subtitle = element_text(hjust = 0.5) ) 



ggsave("Figure31_improved.eps",plot = figure1,device = cairo_ps,width = 6.8,height = 5,units = "in"
)

ggsave(
  "Figure31_improved.png",
  plot = figure1,
  width = 6.8,
  height = 5,
  units = "in",
  dpi = 300,
  bg = "white"
)

#Repeat for other observation time
#Sunset
Modello_tramontoL_OW<-glmmTMB(OW~Temp+LITUNLIT+MOON+MOON:LITUNLIT+(1|Zone/Boulder/Spatial_Replication)+(1|Day),MonodontaplottramontoL,family = "poisson")
car::Anova(Modello_tramontoL_OW)
check_overdispersion(Modello_tramontoL_OW)
Modello_tramontoL_OWcontrollo<-simulateResiduals(Modello_tramontoL_OW,n = 1000)
plot(Modello_tramontoL_OWcontrollo)
testZeroInflation(Modello_tramontoL_OW)
testOutliers(Modello_tramontoL_OW)
psundL<-ggemmeans(Modello_tramontoL_OW,terms =c("LITUNLIT"))
psunL<-plot(ggemmeans(Modello_tramontoL_OW,terms =c("LITUNLIT")))+scale_color_manual(name = "Moon", labels = c("New", "Full"),values=c('red','blue'))+ylim(0,3)+labs(title="Landward side",tag="b",subtitle = "(Sunset)",x ="ALAN", y="Mean number of *P.turbinatus*")+theme_light(base_size =15)+theme(text = element_text(size = 15),axis.title.y = ggtext::element_markdown())+theme(plot.title = element_text(hjust = 0.5),plot.subtitle = element_text(hjust = 0.5) )
psunL

psunL <- plot(ggemmeans(Modello_tramontoL_OW, terms = c("LITUNLIT"))) +
  coord_cartesian(ylim = c(0, 8)) +
  labs(
    title = "Landward side",
    tag = "a",
    subtitle = "(Morning)",
    x = "ALAN",
    y = "Mean number of *P. turbinatus*"
  ) +
  theme_light(base_size = 15) +
  theme(
    text = element_text(size = 15),
    axis.title.y = ggtext::element_markdown(),
    plot.title = element_text(hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5)
  ) +
  geom_jitter(
    data = MonodontaplottramontoL,
    aes(
      x = ifelse(LITUNLIT == "UNLIT", 1, 2),
      y = OW
    ),
    inherit.aes = FALSE,
    position = position_jitter(width = 0.15, height = 0, seed = 123),
    size = 2,
    alpha = 0.60,
    color = "red"
  )
psunL


lsm.ALL.temp <- lsmeans(Modello_tramontoL_OW, c("LITUNLIT"))
cld(lsm.ALL.temp, Letters=letters)
emm<- emmeans(Modello_tramontoL_OW,~LITUNLIT,type = "response")
emm<- emmeans(Modello_tramontoL_OW,~LITUNLIT,type = "response")
summary(emm, infer = TRUE)
ratio <- contrast(
  emm,
  method = list("LIT / UNLIT" = c(-1, 1)),
  type = "response"
)

summary(ratio, type = "response", infer = TRUE)



pairs(emm, adjust = "tukey")
cld_res <- cld(emm, adjust = "tukey", Letters = letters, alpha = 0.05)
cld_res
ptwdL<-ggemmeans(Modello_tramontoL_OW,terms =c("LITUNLIT"))
psunL+geom_text(aes(label = cld_res$.group, y =  ptwdL$conf.high), vjust = -1)


mean(model.frame(Modello_tramontoL_OW)$Temp, na.rm = TRUE)


levels(model.frame(Modello_tramontoL_OW)$MOON)


ref_grid(Modello_tramontoL_OW)@grid



#Lights-on
MonodontaplotNotte1L$LITUNLIT<- factor(MonodontaplotNotte1L$LITUNLIT, levels = c("UNLIT","LIT"))
Modello_Notte1L_OW<-glmmTMB(OW~Temp+LITUNLIT+MOON+MOON:LITUNLIT+(1|Zone/Boulder/Spatial_Replication)+(1|Day),MonodontaplotNotte1L,family = "poisson")
car::Anova(Modello_Notte1L_OW)
plot_model(Modello_Notte1L_OW,type="int")+geom_text(label=lettere,position = position_dodge(width = 0.6),hjust=0.2, vjust=0.2, size=6,show.legend = FALSE)+scale_color_manual(name = "Moon", labels = c("New", "Full"),values=c('red','blue'))+ylim(0,4)+labs(title="Landward side",subtitle = "(Twilight)",tag="C",x ="ALAN", y="Mean number of *P.turbinatus*")+theme_light(base_size =15)+theme(text = element_text(size = 15),axis.title.y = ggtext::element_markdown())+theme(plot.title = element_text(hjust = 0.5),plot.subtitle = element_text(hjust = 0.5) )
check_overdispersion(Modello_Notte1L_OW)
Modello_Notte1L_OWcontrollo<-simulateResiduals(Modello_Notte1L_OW,n = 1000) 
plot(Modello_Notte1L_OWcontrollo)
testZeroInflation(Modello_Notte1L_OW)
testOutliers(Modello_Notte1L_OW)
ptwdL<-ggemmeans(Modello_Notte1L_OW,terms =c("LITUNLIT"))
ptwL<-plot(ggemmeans(Modello_Notte1L_OW,terms =c("LITUNLIT")))+scale_color_manual(name = "Moon", labels = c("New", "Full"),values=c('red','blue'))+ylim(0,3)+labs(title="Landward side",tag="c",subtitle = "(Twilight)",x="ALAN", y="Mean number of *P.turbinatus*")+theme_light(base_size =15)+theme(text = element_text(size = 15),axis.title.y = ggtext::element_markdown())+theme(plot.title = element_text(hjust = 0.5),plot.subtitle = element_text(hjust = 0.5) )
ptwL
ptwL <- plot(ggemmeans(Modello_Notte1L_OW, terms = c("LITUNLIT")))  +
  labs(
    title = "Landward side",
    tag = "c",
    subtitle = "(Light on)",
    x = "ALAN",
    y = "Mean number of *P. turbinatus*"
  ) +
  theme_light(base_size = 15) +
  theme(
    text = element_text(size = 15),
    axis.title.y = ggtext::element_markdown(),
    plot.title = element_text(hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5)
  ) +
  geom_jitter(
    data = MonodontaplotNotte1L,
    aes(
      x = ifelse(LITUNLIT == "UNLIT", 1, 2),
      y = OW
    ),
    inherit.aes = FALSE,
    position = position_jitter(width = 0.15, height = 0, seed = 123),
    size = 2,
    alpha = 0.60,
    color = "red"
  )
ptwL


lsm.ALL.temp <- lsmeans(Modello_Notte1L_OW, c("LITUNLIT"))
cld(lsm.ALL.temp, Letters=letters)
emm<- emmeans(Modello_Notte1L_OW,~LITUNLIT,type = "response")
emm<- emmeans(Modello_Notte1L_OW,~LITUNLIT,type = "response")
summary(emm, infer = TRUE)
ratio <- contrast(
  emm,
  method = list("LIT / UNLIT" = c(-1, 1)),
  type = "response"
)

summary(ratio, type = "response", infer = TRUE)

lsm.ALL.temp <- lsmeans(Modello_Notte1L_OW, c("LITUNLIT"))
cld(lsm.ALL.temp, Letters=letters)
emm <- emmeans(Modello_Notte1L_OW,~LITUNLIT,type = "response")
pairs(emm, adjust = "tukey")
cld_res <- cld(emm, adjust = "tukey", Letters = letters, alpha = 0.05)
cld_res
ptwL+geom_text(aes(label = cld_res$.group, y =  ptwdL$conf.high), vjust = -1)


mean(model.frame(Modello_Notte1L_OW)$Temp, na.rm = TRUE)


levels(model.frame(Modello_Notte1L_OW)$MOON)


ref_grid(Modello_Notte1L_OW)@grid



#Night
MonodontaplotNotte2L$LITUNLIT<- factor(MonodontaplotNotte2L$LITUNLIT, levels = c("UNLIT","LIT"))
MonodontaplotNotte2L1<-MonodontaplotNotte2L[-49,]
Modello_Notte2L_OW<-glmmTMB(OW~Temp+LITUNLIT+MOON+MOON:LITUNLIT+(1|Zone/Boulder/Spatial_Replication)+(1|Day),MonodontaplotNotte2L1,family = "poisson")
car::Anova(Modello_Notte2L_OW)
ptnhdL<-ggemmeans(Modello_Notte2L_OW,terms =c("LITUNLIT"))
ptnhL<-plot(ggemmeans(Modello_Notte2L_OW,terms =c("LITUNLIT")))+scale_color_manual(name = "Moon", labels = c("New", "Full"),values=c('red','blue'))+ylim(0,3)+labs(title="Landward side",tag="d",subtitle = "(Night)",x ="ALAN", y="Mean number of *P.turbinatus*")+theme_light(base_size =15)+theme(text = element_text(size = 15),axis.title.y = ggtext::element_markdown())+theme(plot.title = element_text(hjust = 0.5),plot.subtitle = element_text(hjust = 0.5) )
ptnhL

ptnhL <- plot(ggemmeans(Modello_Notte2L_OW, terms = c("LITUNLIT"))) +
  labs(
    title = "Landward side",
    tag = "a",
    subtitle = "(Morning)",
    x = "ALAN",
    y = "Mean number of *P. turbinatus*"
  ) +
  theme_light(base_size = 15) +
  theme(
    text = element_text(size = 15),
    axis.title.y = ggtext::element_markdown(),
    plot.title = element_text(hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5)
  ) +
  geom_jitter(
    data = MonodontaplotNotte2L1,
    aes(
      x = ifelse(LITUNLIT == "UNLIT", 1, 2),
      y = OW
    ),
    inherit.aes = FALSE,
    position = position_jitter(width = 0.15, height = 0, seed = 123),
    size = 2,
    alpha = 0.60,
    color = "red"
  )
ptnhL


lsm.ALL.temp <- lsmeans(Modello_Notte2L_OW, c("LITUNLIT"))
cld(lsm.ALL.temp, Letters=letters)
emm<- emmeans(Modello_Notte2L_OW,~LITUNLIT,type = "response")
emm<- emmeans(Modello_Notte2L_OW,~LITUNLIT,type = "response")
summary(emm, infer = TRUE)
ratio <- contrast(
  emm,
  method = list("LIT / UNLIT" = c(-1, 1)),
  type = "response"
)
ratio
summary(ratio, type = "response", infer = TRUE)
lsm.ALL.temp <- lsmeans(Modello_Notte2L_OW, c("LITUNLIT"))
cld(lsm.ALL.temp, Letters=letters)
emm <- emmeans(Modello_Notte2L_OW,~LITUNLIT,type = "response")
pairs(emm, adjust = "tukey")
cld_res <- cld(emm, adjust = "tukey", Letters = letters, alpha = 0.05)
cld_res
ptwdL<-ggemmeans(Modello_Notte2L_OW,terms =c("LITUNLIT"))
ptnhL+geom_text(aes(label = cld_res$.group, y =  ptnhdL$conf.high), vjust = -1)
check_overdispersion(Modello_Notte2L_OW)
Modello_Notte1L_OWcontrollo<-simulateResiduals(Modello_Notte2L_OW,n = 1000) 
plot(Modello_Notte1L_OWcontrollo)
testZeroInflation(Modello_Notte2L_OW)
testOutliers(Modello_Notte2L_OW)


mean(model.frame(Modello_Notte2L_OW)$Temp, na.rm = TRUE)


levels(model.frame(Modello_Notte2L_OW)$MOON)


ref_grid(Modello_Notte2L_OW)@grid



####Repeat for the totality of individuals, consider individuals underwater#
Modello_mattinaL_OW<-glmmTMB(TOT~Temp+LITUNLIT+MOON+MOON:LITUNLIT+(1|Zone/Boulder/Spatial_Replication)+(1|Day),MonodontaplotmattinaL,family = "poisson",REML=FALSE)

car::Anova(Modello_mattinaL_OW)
check_overdispersion(Modello_mattinaL_OW)
Modello_mattinaL_OWcontrollo<-simulateResiduals(Modello_mattinaL_OW) 
plot(Modello_mattinaL_OWcontrollo)
testZeroInflation(Modello_mattinaL_OW)
testOutliers(Modello_mattinaL_OW)
p1<-plot(ggemmeans(Modello_mattinaL_OW, terms = c("LITUNLIT", "MOON"))) +
  scale_color_manual(
    name = "Moon",
    labels = c("New", "Full"),
    values = c("red", "blue")
  ) +
  ylim(0, 4) +
  labs(
    x = "ALAN",
    y = "Mean number of *P.turbinatus*"
  ) +
  theme_light(base_size = 15) +
  theme(plot.title = element_blank(),
    text = element_text(size = 15),
    axis.title.y = ggtext::element_markdown(),
    plot.subtitle = element_text(hjust = 0.5)
  )
p1



lsm.ALL.temp <- lsmeans(Modello_mattinaL_OW, c("LITUNLIT","MOON"))
cld(lsm.ALL.temp, Letters=letters)
emm <- emmeans(Modello_mattinaL_OW,~LITUNLIT+MOON,type = "response")
pairs(emm, adjust = "tukey")
cld_res <- cld(emm, adjust = "tukey", Letters = letters, alpha = 0.05)
cld_res


#Sunset#

Modello_tramontoL_OW<-glmmTMB(TOT~Temp+LITUNLIT+MOON+MOON:LITUNLIT+(1|Zone/Boulder/Spatial_Replication)+(1|Day),MonodontaplottramontoL,family = "poisson")
car::Anova(Modello_tramontoL_OW)
check_overdispersion(Modello_tramontoL_OW)
Modello_tramontoL_OWcontrollo<-simulateResiduals(Modello_tramontoL_OW)
plot(Modello_tramontoL_OWcontrollo)
testZeroInflation(Modello_tramontoL_OW)
testOutliers(Modello_tramontoL_OW)
psundL<-ggemmeans(Modello_tramontoL_OW,terms =c("LITUNLIT"))
psunL<-plot(ggemmeans(Modello_tramontoL_OW,terms =c("LITUNLIT")))+scale_color_manual(name = "Moon", labels = c("New", "Full"),values=c('red','blue'))+ylim(0,3)+labs(title="Landward side",tag="b",subtitle = "(Sunset)",x ="ALAN", y="Mean number of *P.turbinatus*")+theme_light(base_size =15)+theme(text = element_text(size = 15),axis.title.y = ggtext::element_markdown())+theme(plot.title = element_text(hjust = 0.5),plot.subtitle = element_text(hjust = 0.5) )
psunL
p2<-plot(ggemmeans(Modello_tramontoL_OW, terms = c("LITUNLIT", "MOON"))) +
  scale_color_manual(
    name = "Moon",
    labels = c("New", "Full"),
    values = c("red", "blue")
  ) +
  ylim(0, 4) +
  labs(
    x = "ALAN",
    y = "Mean number of *P.turbinatus*"
  ) +
  theme_light(base_size = 15) +
  theme(plot.title = element_blank(),
        text = element_text(size = 15),
        axis.title.y = ggtext::element_markdown(),
        plot.subtitle = element_text(hjust = 0.5)
  )
p2

lsm.ALL.temp <- lsmeans(Modello_tramontoL_OW, c("LITUNLIT","MOON"))
cld(lsm.ALL.temp, Letters=letters)
emm <- emmeans(Modello_tramontoL_OW,~LITUNLIT+MOON,type = "response")
pairs(emm, adjust = "tukey")
cld_res <- cld(emm, adjust = "tukey", Letters = letters, alpha = 0.05)
cld_res

#Lights-on

MonodontaplotNotte1L$LITUNLIT<- factor(MonodontaplotNotte1L$LITUNLIT, levels = c("UNLIT","LIT"))
Modello_Notte1L_OW<-glmmTMB(TOT~Temp+LITUNLIT+MOON+MOON:LITUNLIT+(1|Zone/Boulder/Spatial_Replication)+(1|Day),MonodontaplotNotte1L,family = "poisson")
car::Anova(Modello_Notte1L_OW)
check_overdispersion(Modello_Notte1L_OW)
Modello_Notte1L_OWcontrollo<-simulateResiduals(Modello_Notte1L_OW) 
plot(Modello_Notte1L_OWcontrollo)
testZeroInflation(Modello_Notte1L_OW)
testOutliers(Modello_Notte1L_OW)
plot(ggemmeans(Modello_Notte1L_OW,terms =c("LITUNLIT","MOON")))+scale_color_manual(name = "Moon", labels = c("New", "Full"),values=c('red','blue'))+ylim(0,4)+labs(title="Landward side",tag="c",subtitle="(Twilight)",x ="ALAN", y="Mean number of *P.turbinatus*")+theme_light(base_size =15)+theme(text = element_text(size = 15),axis.title.y = ggtext::element_markdown())+theme(plot.title = element_text(hjust = 0.5),plot.subtitle = element_text(hjust = 0.5) )

p3<-plot(ggemmeans(Modello_Notte1L_OW, terms = c("LITUNLIT", "MOON"))) +
  scale_color_manual(
    name = "Moon",
    labels = c("New", "Full"),
    values = c("red", "blue")
  ) +
  ylim(0, 4) +
  labs(
    x = "ALAN",
    y = "Mean number of *P.turbinatus*"
  ) +
  theme_light(base_size = 15) +
  theme(plot.title = element_blank(),
        text = element_text(size = 15),
        axis.title.y = ggtext::element_markdown(),
        plot.subtitle = element_text(hjust = 0.5)
  )
p3


lsm.ALL.temp <- lsmeans(Modello_Notte1L_OW, c("LITUNLIT","MOON"))
cld(lsm.ALL.temp, Letters=letters)

#Night
Modello_Notte2L_OW<-glmmTMB(TOT~Temp+LITUNLIT+MOON+MOON:LITUNLIT+(1|Zone/Boulder/Spatial_Replication)+(1|Day),MonodontaplotNotte2L,family = "poisson")
car::Anova(Modello_Notte2L_OW)
plot(ggemmeans(Modello_Notte2L_OW,terms =c("LITUNLIT","MOON")))+scale_color_manual(name = "Moon", labels = c("New", "Full"),values=c('red','blue'))+ylim(0,4)+labs(title="Landward side",tag="d",subtitle="(Night)",x ="ALAN", y="Mean number of *P.turbinatus*")+theme_light(base_size =15)+theme(text = element_text(size = 15),axis.title.y = ggtext::element_markdown())+theme(plot.title = element_text(hjust = 0.5),plot.subtitle = element_text(hjust = 0.5) )
check_overdispersion(Modello_Notte2L_OW)
Modello_Notte1L_OWcontrollo<-simulateResiduals(Modello_Notte2L_OW) 
plot(Modello_Notte1L_OWcontrollo)
testZeroInflation(Modello_Notte2L_OW)
testOutliers(Modello_Notte2L_OW)
lsm.ALL.temp <- lsmeans(Modello_Notte2L_OW, c("LITUNLIT","MOON"))
cld(lsm.ALL.temp, Letters=letters)

p4<-plot(ggemmeans(Modello_Notte2L_OW, terms = c("LITUNLIT", "MOON"))) +
  scale_color_manual(
    name = "Moon",
    labels = c("New", "Full"),
    values = c("red", "blue")
  ) +
  ylim(0, 4) +
  labs(
    x = "ALAN",
    y = "Mean number of *P.turbinatus*"
  ) +
  theme_light(base_size = 15) +
  theme(plot.title = element_blank(),
        text = element_text(size = 15),
        axis.title.y = ggtext::element_markdown(),
        plot.subtitle = element_text(hjust = 0.5)
  )
p4

library(ggpubr)

ggarrange(
  p1, p2, p3, p4,
  ncol = 2,
  nrow = 2,
  labels = c("A", "B", "C", "D")
)
####Results of individuals above the water in seaward side####
#Morning
Modello_MonodontaplotmattinaS_noDaynointtemppois<-glmmTMB(OW~Temp+LITUNLIT+MOON+MOON:LITUNLIT+(1|Zone/Boulder/Spatial_Replication)+(1|Day),MonodontaplotmattinaS,family = "poisson",REML=FALSE)
car::Anova(Modello_MonodontaplotmattinaS_noDaynointtemppois)
pmatL<-plot(ggemmeans(Modello_MonodontaplotmattinaS_noDaynointtemppois,terms =c("LITUNLIT")))+scale_color_manual(name = "Moon", labels = c("New", "Full"),values=c('red','blue'))+ylim(0,4)+labs(title="Seaward side",tag="a",subtitle="(Morning)",x ="ALAN", y="Mean number of *P.turbinatus*")+theme_light(base_size =15)+theme(text = element_text(size = 15),axis.title.y = ggtext::element_markdown())+theme(plot.title = element_text(hjust = 0.5),plot.subtitle = element_text(hjust = 0.5) )
check_overdispersion(Modello_MonodontaplotmattinaS_noDaynointtemppois)
Modello_Notte1L_OWcontrollo<-simulateResiduals(Modello_MonodontaplotmattinaS_noDaynointtemppois) 
plot(Modello_Notte1L_OWcontrollo)
testZeroInflation(Modello_MonodontaplotmattinaS_noDaynointtemppois)
testOutliers(Modello_MonodontaplotmattinaS_noDaynointtemppois)
lsm.ALL.temp <- lsmeans(Modello_MonodontaplotmattinaS_noDaynointtemppois, c("LITUNLIT"))
cld(lsm.ALL.temp, Letters=letters)
pmatL
emm <- emmeans(Modello_MonodontaplotmattinaS_noDaynointtemppois,~LITUNLIT,type = "response")
cld_res <- cld(emm, adjust = "tukey", Letters = letters, alpha = 0.05)
cld_res
ptwdL<-ggemmeans(Modello_MonodontaplotmattinaS_noDaynointtemppois,terms =c("LITUNLIT"))
pmatL <- plot(ggemmeans(Modello_MonodontaplotmattinaS_noDaynointtemppois, terms = c("LITUNLIT"))) +
  labs(
    title = "Seaward side",
    subtitle = "(Morning)",
    x = "ALAN",
    y = "Mean number of *P. turbinatus*"
  ) +
  theme_light(base_size = 15) +
  theme(
    plot.title = element_blank(),
    plot.subtitle = element_blank(),
    text = element_text(size = 15),
    axis.title.y = ggtext::element_markdown()
  ) +
  geom_jitter(
    data = MonodontaplotmattinaS,
    aes(
      x = ifelse(LITUNLIT == "UNLIT", 1, 2),
      y = OW
    ),
    inherit.aes = FALSE,
    position = position_jitter(width = 0.15, height = 0, seed = 123),
    size = 2,
    alpha = 0.60,
    color = "red"
  )

p5<-pmatL+geom_text(aes(label = cld_res$.group, y =  ptwdL$conf.high), vjust = -1)
p5
#Sunset
Modello_MonodontaplottramontoS_noDaynointtemppois<-glmmTMB(OW~Temp+LITUNLIT+MOON+MOON:LITUNLIT+(1|Zone/Boulder/Spatial_Replication)+(1|Day),MonodontaplottramontoS,family="poisson",REML = FALSE)
car::Anova(Modello_MonodontaplottramontoS_noDaynointtemppois)
pmatL<-plot(ggemmeans(Modello_MonodontaplottramontoS_noDaynointtemppois,terms =c("LITUNLIT")))+scale_color_manual(name = "Moon", labels = c("New", "Full"),values=c('red','blue'))+ylim(0,4)+labs(title="Seaward side",tag="b",subtitle="(Sunset)",x ="ALAN", y="Mean number of *P.turbinatus*")+theme_light(base_size =15)+theme(text = element_text(size = 15),axis.title.y = ggtext::element_markdown())+theme(plot.title = element_text(hjust = 0.5),plot.subtitle = element_text(hjust = 0.5) )
check_overdispersion(Modello_MonodontaplottramontoS_noDaynointtemppois)
Modello_Notte1L_OWcontrollo<-simulateResiduals(Modello_MonodontaplottramontoS_noDaynointtemppois) 
plot(Modello_Notte1L_OWcontrollo)
testZeroInflation(Modello_MonodontaplottramontoS_noDaynointtemppois)
testOutliers(Modello_MonodontaplottramontoS_noDaynointtemppois)
lsm.ALL.temp <- lsmeans(Modello_MonodontaplottramontoS_noDaynointtemppois, c("LITUNLIT"))
cld(lsm.ALL.temp, Letters=letters)
pmatL
emm <- emmeans(Modello_MonodontaplottramontoS_noDaynointtemppois,~LITUNLIT,type = "response")
cld_res <- cld(emm, adjust = "tukey", Letters = letters, alpha = 0.05)
cld_res
ptwdL<-ggemmeans(Modello_MonodontaplottramontoS_noDaynointtemppois,terms =c("LITUNLIT"))


pmatL <- plot(ggemmeans(Modello_MonodontaplottramontoS_noDaynointtemppois, terms = c("LITUNLIT"))) +
  labs(
    title = "Landward side",
    x = "ALAN",
    y = "Mean number of *P. turbinatus*"
  ) +
  theme_light(base_size = 15) +
  theme(
    plot.title = element_blank(),
    plot.subtitle = element_blank(),
    text = element_text(size = 15),
    axis.title.y = ggtext::element_markdown()
  ) +
  geom_jitter(
    data = MonodontaplottramontoS,
    aes(
      x = ifelse(LITUNLIT == "UNLIT", 1, 2),
      y = OW
    ),
    inherit.aes = FALSE,
    position = position_jitter(width = 0.15, height = 0, seed = 123),
    size = 2,
    alpha = 0.60,
    color = "red"
  )
p6<-pmatL+geom_text(aes(label = cld_res$.group, y =  ptwdL$conf.high), vjust = -1)
p6
#Lights-on
Modello_MonodontaplotNotte1S_noDaynointtemppois<-glmmTMB(OW~Temp+LITUNLIT+MOON+MOON:LITUNLIT+(1|Zone/Boulder/Spatial_Replication),MonodontaplotNotte1S,family="poisson",REML=FALSE)
car::Anova(Modello_MonodontaplotNotte1S_noDaynointtemppois)
pmatL<-plot(ggemmeans(Modello_MonodontaplotNotte1S_noDaynointtemppois,terms =c("LITUNLIT")))+scale_color_manual(name = "Moon", labels = c("New", "Full"),values=c('red','blue'))+ylim(0,4)+labs(title="Seaward side",tag="c",subtitle="(Twilight)",x ="ALAN", y="Mean number of *P.turbinatus*")+theme_light(base_size =15)+theme(text = element_text(size = 15),axis.title.y = ggtext::element_markdown())+theme(plot.title = element_text(hjust = 0.5),plot.subtitle = element_text(hjust = 0.5) )
check_overdispersion(Modello_MonodontaplotNotte1S_noDaynointtemppois)
Modello_Notte1L_OWcontrollo<-simulateResiduals(Modello_MonodontaplotNotte1S_noDaynointtemppois) 
plot(Modello_Notte1L_OWcontrollo)
testZeroInflation(Modello_MonodontaplotNotte1S_noDaynointtemppois)
testOutliers(Modello_MonodontaplotNotte1S_noDaynointtemppois)
lsm.ALL.temp <- lsmeans(Modello_MonodontaplotNotte1S_noDaynointtemppois, c("LITUNLIT"))
cld(lsm.ALL.temp, Letters=letters)
pmatL
emm <- emmeans(Modello_MonodontaplotNotte1S_noDaynointtemppois,~LITUNLIT,type = "response")
cld_res <- cld(emm, adjust = "tukey", Letters = letters, alpha = 0.05)
cld_res
ptwdL<-ggemmeans(Modello_MonodontaplotNotte1S_noDaynointtemppois,terms =c("LITUNLIT"))
pmatL <- plot(ggemmeans(Modello_MonodontaplotNotte1S_noDaynointtemppois, terms = c("LITUNLIT"))) +
  labs(
    title = "Landward side",
    x = "ALAN",
    y = "Mean number of *P. turbinatus*"
  ) +
  theme_light(base_size = 15) +
  theme(
    plot.title = element_blank(),
    plot.subtitle = element_blank(),
    text = element_text(size = 15),
    axis.title.y = ggtext::element_markdown()
  ) +
  geom_jitter(
    data = MonodontaplotNotte1S,
    aes(
      x = ifelse(LITUNLIT == "UNLIT", 1, 2),
      y = OW
    ),
    inherit.aes = FALSE,
    position = position_jitter(width = 0.15, height = 0, seed = 123),
    size = 2,
    alpha = 0.60,
    color = "red"
  )
p7<-pmatL+geom_text(aes(label = cld_res$.group, y =  ptwdL$conf.high), vjust = -1)
p7


#Night
Modello_MonodontaplotNotte2S_noDaynointtemppois<-glmmTMB(OW~Temp+LITUNLIT+MOON+MOON:LITUNLIT+(1|Zone/Boulder/Spatial_Replication)+(1|Day),MonodontaplotNotte2S,family="poisson",REML=FALSE)
car::Anova(Modello_MonodontaplotNotte2S_noDaynointtemppois)
pmatL<-plot(ggemmeans(Modello_MonodontaplotNotte2S_noDaynointtemppois,terms =c("LITUNLIT")))+scale_color_manual(name = "Moon", labels = c("New", "Full"),values=c('red','blue'))+ylim(0,4)+labs(title="Seaward side",tag="d",subtitle="(Night)",x ="ALAN", y="Mean number of *P.turbinatus*")+theme_light(base_size =15)+theme(text = element_text(size = 15),axis.title.y = ggtext::element_markdown())+theme(plot.title = element_text(hjust = 0.5),plot.subtitle = element_text(hjust = 0.5) )
check_overdispersion(Modello_MonodontaplotNotte2S_noDaynointtemppois)
Modello_Notte1L_OWcontrollo<-simulateResiduals(Modello_MonodontaplotNotte2S_noDaynointtemppois) 
plot(Modello_Notte1L_OWcontrollo)
testZeroInflation(Modello_MonodontaplotNotte2S_noDaynointtemppois)
testOutliers(Modello_MonodontaplotNotte2S_noDaynointtemppois)
lsm.ALL.temp <- lsmeans(Modello_MonodontaplotNotte2S_noDaynointtemppois, c("LITUNLIT"))
cld(lsm.ALL.temp, Letters=letters)
pmatL
pmatL <- plot(ggemmeans(Modello_MonodontaplotNotte2S_noDaynointtemppois, terms = c("LITUNLIT"))) +
  labs(
    title = "Landward side",
    x = "ALAN",
    y = "Mean number of *P. turbinatus*"
  ) +
  theme_light(base_size = 15) +
  theme(
    plot.title = element_blank(),
    plot.subtitle = element_blank(),
    text = element_text(size = 15),
    axis.title.y = ggtext::element_markdown()
  ) +
  geom_jitter(
    data = MonodontaplotNotte2S,
    aes(
      x = ifelse(LITUNLIT == "UNLIT", 1, 2),
      y = OW
    ),
    inherit.aes = FALSE,
    position = position_jitter(width = 0.15, height = 0, seed = 123),
    size = 2,
    alpha = 0.60,
    color = "red"
  )
p8<-pmatL+geom_text(aes(label = cld_res$.group, y =  ptwdL$conf.high), vjust = -1)
emm <- emmeans(Modello_MonodontaplotNotte2S_noDaynointtemppois,~LITUNLIT,type = "response")
cld_res <- cld(emm, adjust = "tukey", Letters = letters, alpha = 0.05)
cld_res
ptwdL<-ggemmeans(Modello_MonodontaplotNotte2S_noDaynointtemppois,terms =c("LITUNLIT"))
pmatL+geom_text(aes(label = cld_res$.group, y =  ptwdL$conf.high), vjust = -1)

ggarrange(
  p5, p6, p7, p8,
  ncol = 2,
  nrow = 2,
  labels = c("A", "B", "C", "D")
)

####PART TWO: HEATMAP####

library(readxl)
library(dplyr)
library(tidyr)
library(ggplot2)
library(patchwork)
library(lme4)
library(car)
library(emmeans)

# ------------------------------------------------------------------------------
# 1. Caricamento e armonizzazione dei database
# ------------------------------------------------------------------------------
# Load dataset
pos <- read_excel("Position.xlsx")

Monodonta <- read_excel("Phorcusturbinatus.xlsx")
Monodonta2 <- subset(Monodonta,Monodonta$Spatial_Replication =="AB"|Monodonta$Spatial_Replication =="CD"| Monodonta$Spatial_Replication =="EF"|Monodonta$Spatial_Replication =="GH")
Monodontaplot <- subset(Monodonta2,Monodonta2$Zone =="Buio"|Monodonta2$Zone =="Faro"| Monodonta2$Zone =="LampBuio"|Monodonta2$Zone =="Lentisco")
pt<-Monodontaplot 

pos <- pos %>% filter(Time %in% c("Mattina", "Tramonto", "Notte1", "Notte2"))
pt  <- pt  %>% filter(Time %in% c("Mattina", "Tramonto", "Notte1", "Notte2"))

# Standardize name of factor
time_map <- c("Mattina" = "Morning", "Tramonto" = "Sunset", "Notte1" = "Lights_on", "Notte2" = "Night")
pos$Time_lab <- factor(time_map[pos$Time], levels = c("Morning", "Sunset", "Lights_on", "Night"))
pt$Time_lab  <- factor(time_map[pt$Time], levels = c("Morning", "Sunset", "Lights_on", "Night"))

pos$Side_lab <- factor(ifelse(pos$Side == "L", "Landward side", "Seaward side"),
                       levels = c("Landward side", "Seaward side"))
pt$Side_lab  <- factor(ifelse(pt$Side == "L", "Landward side", "Seaward side"),
                       levels = c("Landward side", "Seaward side"))

pos$MOON_lab <- factor(ifelse(pos$MOON %in% c("NEW", "Nuova", "NUOVA"), "New moon", "Full moon"),
                       levels = c("New moon", "Full moon"))
pt$MOON_lab  <- factor(ifelse(pt$MOON %in% c("NEW", "Nuova", "NUOVA"), "New moon", "Full moon"),
                       levels = c("New moon", "Full moon"))

pos$LITUNLIT <- factor(pos$LITUNLIT, levels = c("UNLIT", "LIT"))
pt$LITUNLIT  <- factor(pt$LITUNLIT, levels = c("UNLIT", "LIT"))


pos$Position_lab <- factor(pos$Position, levels = c("UW", "OW"),
                           labels = c("Below waterline (UW)", "Above waterline (OW)"))

pos$is_OW <- ifelse(pos$Position == "OW", 1, 0)
pos$Boulder <- factor(pos$Boulder)


# ------------------------------------------------------------------------------
#Mean number of individuals inside plot
# ------------------------------------------------------------------------------

plots_sampled <- pt %>%
  group_by(Side_lab, MOON_lab, LITUNLIT, Time_lab) %>%
  summarise(n_plots = n(), .groups = "drop")
plots_sampled

snails_ow_uw <- pos %>%
  group_by(Side_lab, MOON_lab, LITUNLIT, Time_lab, Position_lab) %>%
  summarise(Snail_count = n(), .groups = "drop")


heat_data_4p <- plots_sampled %>%
  crossing(Position_lab = factor(c("Below waterline (UW)", "Above waterline (OW)"),
                                 levels = c("Below waterline (UW)", "Above waterline (OW)"))) %>%
  left_join(snails_ow_uw, by = c("Side_lab", "MOON_lab", "LITUNLIT", "Time_lab", "Position_lab")) %>%
  mutate(
    Snail_count = replace_na(Snail_count, 0),
    Mean_per_plot = Snail_count / n_plots, # densità media di individui per plot
    tile_label = sprintf("%.2f\n(n=%d)", Mean_per_plot, Snail_count)
  )


heat_data_4p <- heat_data_4p %>%
  mutate(
    Position_lab = factor(
      Position_lab,
      levels = c("Below waterline (UW)", "Above waterline (OW)"),
      labels = c("BW", "AW")
    )
  )
max_fill <- max(heat_data_4p$Mean_per_plot)
# ------------------------------------------------------------------------------
#HEAT MAP 
# ------------------------------------------------------------------------------
build_ow_uw_panel <- function(df_sub, title_text, subtitle_text, show_legend = FALSE) {
  ggplot(df_sub, aes(x = Time_lab, y = Position_lab, fill = Mean_per_plot)) +
    geom_tile(color = "white", linewidth = 0.8) +
    # Linea tratteggiata per la linea di galleggiamento tra UW e OW
    geom_hline(yintercept = 1.5, linetype = "dashed", color = "cyan3", linewidth = 1.2) +
    # Valore di densità media e conteggio totale dentro ogni cella
    geom_text(aes(label = tile_label), color = "black", size = 3.2, fontface = "bold") +
    scale_fill_gradient(
      low = "#fffae6", high = "#b30000",
      limits = c(0, max_fill),
      name = "Mean snails\nper plot"
    ) +
    facet_grid(~ LITUNLIT) +
    labs(
      title = title_text,
      subtitle = subtitle_text,
      x = "Observation time",
      y = "Vertical position"
    ) +
    theme_classic(base_size = 11.5) +
    theme(
      plot.title = element_text(face = "bold", size = 12.5, hjust = 0.5),
      plot.subtitle = element_text(size = 11, hjust = 0.5, face = "italic"),
      strip.background = element_rect(fill = "gray92", color = "gray60"),
      strip.text = element_text(face = "bold", size = 11),
      axis.text.x = element_text(angle = 30, hjust = 1, size = 10, color = "black"),
      axis.text.y = element_text(size = 10, face = "bold", color = "black"),
      axis.title = element_text(face = "bold", size = 11),
      legend.position = if(show_legend) "bottom" else "none"
    )
}


# create 4 panel
p1 <- build_ow_uw_panel(heat_data_4p %>% filter(Side_lab == "Seaward side", MOON_lab == "New moon"),
                        "Seaward side", "New moon")
p2 <- build_ow_uw_panel(heat_data_4p %>% filter(Side_lab == "Landward side", MOON_lab == "Full moon"),
                        "Landward side", "Full moon")
p3 <- build_ow_uw_panel(heat_data_4p %>% filter(Side_lab == "Seaward side", MOON_lab == "Full moon"),
                        "Seaward side", "Full moon")
p4 <- build_ow_uw_panel(heat_data_4p %>% filter(Side_lab == "Landward side", MOON_lab == "New moon"),
                        "Landward side", "New moon", show_legend = TRUE)
p1

fig2_heatmap_OW_UW_4panel <- (p1 | p2) / (p3 | p4) +
  plot_layout(guides = "collect") &
  theme(
    legend.position = "bottom",
    legend.title = element_text(face = "bold", size = 11),
    legend.text = element_text(size = 10)
  )

print(fig2_heatmap_OW_UW_4panel)


ggsave("Figure21_heatmap_OW_UW_4panel.eps",plot = fig2_heatmap_OW_UW_4panel,device = cairo_ps,width = 11, height = 8.5,units = "in"
)

ggsave(
  "Figure21_heatmap_OW_UW_4panel.png",
  plot = fig2_heatmap_OW_UW_4panel,
  width = 11,
  height = 8.5,
  units = "in",
  dpi = 300,
  bg = "white"
)







#####part 3 :vertical movement####
Chelazzi <- read_excel("Verticalmovement.xlsx")
# Subset to Landward side only
ChelazzilatoL <- subset(Chelazzi, Side == "L")
ChelazzilatoL$Light <- factor(ChelazzilatoL$Light, levels = c("UNLIT", "LIT"))
ChelazzilatoL$Moon  <- factor(ChelazzilatoL$Moon, levels = c("New", "Full"))



####plot#####
p_fig4 <- ggplot(ChelazzilatoL, aes(x = Light, y = Value)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50", linewidth = 0.6) +
  geom_boxplot(aes(fill = Light), width = 0.35, outlier.shape = NA, alpha = 0.25, color = "black", linewidth = 0.6) +
  geom_point(aes(color = Moon, shape = Moon), 
             position = position_jitter(width = 0.15, height = 0, seed = 123), 
             size = 3.2, stroke = 0.8) +
  scale_color_manual(name = "Moon", values = c("New" = "red", "Full" = "blue")) +
  scale_shape_manual(name = "Moon", values = c("New" = 16, "Full" = 17)) +
  scale_fill_manual(values = c("UNLIT" = "black", "LIT" = "black"), guide = "none") +
  scale_y_continuous(breaks = seq(-16, 20, 4), limits = c(-16, 20)) +
  labs(
    x = "ALAN",
    y = "Movement(cm)",
  ) +
  annotate("text", x = 1, y = -15, label = "n = 15", size = 4.5) +
  annotate("text", x = 2, y = -15, label = "n = 10", size = 4.5) +
  theme_light(base_size = 14) +
  theme(
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    axis.title = element_text(size = 13, face = "bold"),
    axis.text = element_text(size = 12, color = "black"),
    legend.position = "right",
    legend.background = element_rect(color = "gray80", linewidth = 0.3),
    plot.subtitle = element_text(size = 11, face = "italic", hjust = 0.5)
  )+theme(text = element_text(size = 15),axis.title.y = ggtext::element_markdown())+theme(plot.title = element_text(hjust = 0.5),plot.subtitle = element_text(hjust = 0.5) )
print(p_fig4)




ggsave("Figure1_improved.eps",plot = p_fig4,device = cairo_ps,width = 8, height = 7,units = "in"
)

ggsave(
  "Figure1_improved.png",
  plot = p_fig4,
  width = 8,
  height = 7,
  units = "in",
  dpi = 300,
  bg = "white"
)


####Old plot about position####
####underline the position of every individual in the plots####
#read excel file
Scogliopos<-read_excel("Position.xlsx")
#subset data by side of the cliff in two new database
ScoglioposL<-subset(Scogliopos,Scogliopos$Side=="L")
ScoglioposS<-subset(Scogliopos,Scogliopos$Side=="S")
#work whit L side data, subset data by moon condition at night
ScoglioposLNEW<-subset(ScoglioposL,ScoglioposL$MOON=="NEW")
ScoglioposLFULL<-subset(ScoglioposL,ScoglioposL$MOON=="FULL")
ScoglioposLgNEW<-subset(ScoglioposLNEW,ScoglioposLNEW$Time=="Tramonto"|ScoglioposLNEW$Time=="Notte1"|ScoglioposLNEW$Time=="Notte2"|ScoglioposLNEW$Time=="Mattina")
ScoglioposLgNEW
ScoglioposLgFULL<-subset(ScoglioposLFULL,ScoglioposLFULL$Time=="Tramonto"|ScoglioposLFULL$Time=="Notte1"|ScoglioposLFULL$Time=="Notte2"|ScoglioposLFULL$Time=="Mattina")
ScoglioposSNEW<-subset(ScoglioposS,ScoglioposS$MOON=="NEW")
ScoglioposSFULL<-subset(ScoglioposS,ScoglioposS$MOON=="FULL")
ScoglioposSgNEW<-subset(ScoglioposSNEW,ScoglioposSNEW$Time=="Tramonto"|ScoglioposSNEW$Time=="Notte1"|ScoglioposSNEW$Time=="Notte2"|ScoglioposSNEW$Time=="Mattina")
ScoglioposSgFULL<-subset(ScoglioposSFULL,ScoglioposSFULL$Time=="Tramonto"|ScoglioposSFULL$Time=="Notte1"|ScoglioposSFULL$Time=="Notte2"|ScoglioposSFULL$Time=="Mattina")
#create plot, every point is an individual
library(ggbeeswarm)
p9<-ggplot(
  ScoglioposSgNEW,
  aes(
    x = LITUNLIT,
    y = Level,
    color = Time,
    shape = Position,
    group = Time     
  )
) +
  geom_quasirandom(
    width = 0.15,       
    dodge.width = 0.7,  
    groupOnX = TRUE,
    varwidth = FALSE,
    size = 3
  ) +
  coord_cartesian(ylim = c(-5, 5)) +
  scale_y_continuous(breaks = seq(-5, 5, 1)) +
  scale_color_manual(
    name = "OBST",
    breaks = c("Mattina", "Tramonto", "Notte1", "Notte2"),
    labels = c("Morning", "Sunset", "Light_on", "Night"),
    values = c("gold", "darkorange2", "blue", "black")
  ) +
  scale_shape_manual(
    name = "Position",  breaks = c("OW", "UW"),
    labels = c("AW", "BW"),
    values = c("OW" = 18, "UW" = 4)
  ) +
  labs(
    title = "Seaward side",
    tag = "↑ 4 cm",
    subtitle = "New moon",
    x = "ALAN",
    y = "Vertical position of individuals"
  ) +
  theme_sjplot2(base_size = 15) +
  theme(
    plot.title = element_blank(),
    plot.subtitle = element_blank()
  )

p10<-ggplot(
  ScoglioposLgFULL,
  aes(
    x = LITUNLIT,
    y = Level,
    color = Time,
    shape = Position,
    group = Time     # <--- aggiungi questo
  )
) +
  geom_quasirandom(
    width = 0.20,       # controlla la larghezza orizzontale
    dodge.width = 1,  # separa visivamente i gruppi colore
    groupOnX = TRUE,
    varwidth = FALSE,
    size = 3
  ) +
  coord_cartesian(ylim = c(-5, 5)) +
  scale_y_continuous(breaks = seq(-5, 5, 1)) +
  scale_color_manual(
    name = "OBST",
    breaks = c("Mattina", "Tramonto", "Notte1", "Notte2"),
    labels = c("Morning", "Sunset", "Light_on", "Night"),
    values = c("gold", "darkorange2", "blue", "black")
  ) +
  scale_shape_manual(
    name = "Position",  breaks = c("OW", "UW"),
    labels = c("AW", "BW"),
    values = c("OW" = 18, "UW" = 4)
  ) +
  labs(
    title = "Landward side",
    tag = "↑ 4 cm",
    subtitle = "Full moon",
    x = "ALAN",
    y = "Vertical position of individuals"
  ) +
  theme_sjplot2(base_size = 15) +
  theme(
    plot.title = element_blank(),
    plot.subtitle = element_blank()
  )
p11<-ggplot(
  ScoglioposSgFULL,
  aes(
    x = LITUNLIT,
    y = Level,
    color = Time,
    shape = Position,
    group = Time     # <--- aggiungi questo
  )
) +
  geom_quasirandom(
    width = 0.15,       # controlla la larghezza orizzontale
    dodge.width = 0.8,  # separa visivamente i gruppi colore
    groupOnX = TRUE,
    varwidth = FALSE,
    size = 3
  ) +
  coord_cartesian(ylim = c(-5, 5)) +
  scale_y_continuous(breaks = seq(-5, 5, 1)) +
  scale_color_manual(
    name = "OBST",
    breaks = c("Mattina", "Tramonto", "Notte1", "Notte2"),
    labels = c("Morning", "Sunset", "Light_on", "Night"),
    values = c("gold", "darkorange2", "blue", "black")
  ) +
  scale_shape_manual(
    name = "Position",  breaks = c("OW", "UW"),
    labels = c("AW", "BW"),
    values = c("OW" = 18, "UW" = 4)
  ) +
  labs(
    title = "Seaward side",
    tag = "↑ 4 cm",
    subtitle = "Full moon",
    x = "ALAN",
    y = "Vertical position of individuals"
  ) +
  theme_sjplot2(base_size = 15) +
  theme(
    plot.title = element_blank(),
    plot.subtitle = element_blank()
  )
p12<-ggplot(
  ScoglioposLgNEW,
  aes(
    x = LITUNLIT,
    y = Level,
    color = Time,
    shape = Position,
    group = Time     
  )
) +
  geom_quasirandom(
    width = 0.15,       
    dodge.width = 0.7,  
    groupOnX = TRUE,
    varwidth = FALSE,
    size = 3
  ) +
  coord_cartesian(ylim = c(-5, 5)) +
  scale_y_continuous(breaks = seq(-5, 5, 1)) +
  scale_color_manual(
    name = "OBST",
    breaks = c("Mattina", "Tramonto", "Notte1", "Notte2"),
    labels = c("Morning", "Sunset", "Light_on", "Night"),
    values = c("gold", "darkorange2", "blue", "black")
  ) +
  scale_shape_manual(
    name = "Position",  breaks = c("OW", "UW"),
    labels = c("AW", "BW"),
    values = c("OW" = 18, "UW" = 4)
  ) +
  labs(
    title = "Landward side",
    tag = "↑ 4 cm",
    subtitle = "New moon",
    x = "ALAN",
    y = "Vertical position of individuals"
  ) +
  theme_sjplot2(base_size = 15) +
  theme(
    plot.title = element_blank(),
    plot.subtitle = element_blank()
  )


library(ggpubr)

ggarrange(
  p9, p10, p11, p12,
  ncol = 2,
  nrow = 2,
  labels = c("", "", "", "")
)
