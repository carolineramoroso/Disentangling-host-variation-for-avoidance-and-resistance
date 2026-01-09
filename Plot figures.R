# Produce figures from the RDS from runs to equilibrium
# Depends on files in the folder "RDS_Runs to EQ"
setwd("./RDS_Runs to EQ")

setwd("/Users/cra2z/Library/CloudStorage/GoogleDrive-caroline.r.amoroso@gmail.com/Other computers/My MacBook Pro/FILES/A-G/Avoidance Resistance Model/Amoroso & Antonovics Data sharing")

library(tidyverse)
library(scales)
library(cowplot)
library(tidyverse)

#Plotting functions
PREP_PHASEPLANE = function(Run){
  Run_int = Run %>% 
    mutate(n_tot=X_AB+X_Ab+X_aB+X_ab,
           X_AB= round(X_AB/n_tot,5),
           X_Ab= round(X_Ab/n_tot,5),
           X_aB= round(X_aB/n_tot,5),
           X_ab= round(X_ab/n_tot,5)) %>%
    mutate(eqbm_condition = ifelse(X_AB>0 & X_Ab>0 & X_aB>0 & X_ab>0, paste("All four genotypes"),
                                   ifelse(X_AB==0 & X_Ab>0 & X_aB==0 & X_ab>0, paste("X_Ab, X_ab"),
                                          ifelse(X_AB==0 & X_Ab==0 & X_aB>0 & X_ab>0, paste("X_aB, X_ab"),
                                                 ifelse(X_AB==0 & X_Ab==0 & X_aB==0 & X_ab>0, paste("X_ab only"),
                                                        ifelse(X_AB>0 & X_Ab==0 & X_aB==0 & X_ab==0, paste("X_AB only"),
                                                               ifelse(X_AB==0 & X_Ab>0 & X_aB==0 & X_ab==0, paste("X_Ab only"),
                                                                      ifelse(X_AB==0 & X_Ab==0 & X_aB>0 & X_ab==0, paste("X_aB only"),
                                                                             ifelse(X_AB>0 & X_Ab==0 & X_aB>0 & X_ab==0, paste("X_AB, X_aB"),
                                                                                    ifelse(X_AB>0 & X_Ab>0 & X_aB==0 & X_ab==0, paste("X_AB, X_Ab"),
                                                                                           ifelse(X_AB>0 & X_Ab==0 & X_aB==0 & X_ab>0, paste("X_AB, X_ab"),
                                                                                                  ifelse(X_AB==0 & X_Ab>0 & X_aB>0 & X_ab==0, paste("All four genotypes"),
                                                                                                         paste("All four genotypes")))))))))))))
  return(Run_int)
}

PREP_PHASEPLANE_R0 = function(Run){
  Run_int = Run %>% 
    mutate(n_tot=X_AB+X_Ab+X_aB+X_ab,
           X_AB= round(X_AB/n_tot,5),
           X_Ab= round(X_Ab/n_tot,5),
           X_aB= round(X_aB/n_tot,5),
           X_ab= round(X_ab/n_tot,5)) %>%
    mutate(eqbm_condition = ifelse(X_AB>0 & X_Ab>0 & X_aB>0 & X_ab>0, paste("All four genotypes"),
                                   ifelse(X_AB==0 & X_Ab>0 & X_aB==0 & X_ab>0, paste("X_Ab, X_ab"),
                                          ifelse(X_AB==0 & X_Ab==0 & X_aB>0 & X_ab>0, paste("X_aB, X_ab"),
                                                 ifelse(X_AB==0 & X_Ab==0 & X_aB==0 & X_ab>0, paste("X_ab only"),
                                                        ifelse(X_AB>0 & X_Ab==0 & X_aB==0 & X_ab==0, paste("X_AB only"),
                                                               ifelse(X_AB==0 & X_Ab>0 & X_aB==0 & X_ab==0, paste("X_Ab only"),
                                                                      ifelse(X_AB==0 & X_Ab==0 & X_aB>0 & X_ab==0, paste("X_aB only"),
                                                                             ifelse(X_AB>0 & X_Ab==0 & X_aB>0 & X_ab==0, paste("X_AB, X_aB"),
                                                                                    ifelse(X_AB>0 & X_Ab>0 & X_aB==0 & X_ab==0, paste("X_AB, X_Ab"),
                                                                                           ifelse(X_AB>0 & X_Ab==0 & X_aB==0 & X_ab>0, paste("X_AB, X_ab"),
                                                                                                  ifelse(X_AB==0 & X_Ab>0 & X_aB>0 & X_ab==0, paste("X_Ab, X_aB"),
                                                                                                         ifelse(X_AB>0 & X_Ab>0 & X_aB>0 & X_ab>0, paste("All four genoytpes"),
                                                                                                                paste("Three genotypes"))))))))))))))
  return(Run_int)
}

#Read in the files for the main figures
Run_I_R0.01= readRDS("./RDS_Runs to EQ/Run_I_R0.01.rds")
Run_I_R0.5= readRDS("./RDS_Runs to EQ/Run_I_R0.5.rds")

Run_II_R0.01= readRDS("./RDS_Runs to EQ/Run_II_R0.01.rds")
Run_II_R0.5= readRDS("./RDS_Runs to EQ/Run_II_R0.5.rds")

Run_III_R0.01= readRDS("./RDS_Runs to EQ/Run_III_R0.01.rds")
Run_III_R0.5= readRDS("./RDS_Runs to EQ/Run_III_R0.5.rds")

#these are the main points for comparison
compare_points = data.frame(x=c(0.25, 0.60, 0.85), y=c(0.70, 0.25, 0.65), label=c("I","II","III"))

#### FIGURE 1 ####
Run_I_R0.01_2 = PREP_PHASEPLANE(Run_I_R0.01)

Fig1a = ggplot(data=Run_I_R0.01_2, aes(x=e_A, y=c_A)) + 
  ggtitle("a.") +
  ylim(c(0,1.05)) + xlim(0,1.05) +
  geom_tile(aes(fill=eqbm_condition)) + 
  theme_classic() +   theme(legend.position="none",plot.title = element_text(hjust = -0.1))+
  scale_fill_manual(values = c("#CCCCCC","#3366FF","#66CCFF"), 
                    name="Equilibrium Condition",
                    labels=c("ab only","Ab only","Ab and ab")) +
  ylab(expression("Cost of resistance (c"["B"]*")")) + xlab(expression("Effectiveness of resistance (e"["B"]*")"))   + 
  geom_point(data=compare_points, aes(x=x, y=y), col="white", size=4, pch=21,stroke=1.2, alpha=0.5) + 
  geom_point(data=compare_points, aes(x=x, y=y), col="white", size=1, pch=19) +
  geom_text(data=compare_points, aes(x=x, y=y,label=label), nudge_y=0.06, family="serif", col="white") 


Fig1b = ggplot(data=Run_I_R0.01_2, aes(x=e_A, y=c_A)) + 
  ggtitle("b.") +
  ylim(c(0,1.05)) + xlim(0,1.05) +
  geom_tile(aes(fill=eqbm_condition)) + 
  theme_classic() + 
  theme(legend.position="none", plot.title = element_text(hjust = -0.1)) +
  scale_fill_manual(values = c("#CCCCCC","#FF3399","#FF99FF"), 
                    name="Equilibrium Condition",
                    labels=c("ab only","Ab only","Ab and ab")) +
  ylab(expression("Cost of avoidance (c"["A"]*")")) + xlab(expression("Effectiveness of avoidance (e"["A"]*")"))   + 
  geom_point(data=subset(compare_points, label=="I"), aes(x=x, y=y), col="white", size=4, pch=21,stroke=1.2, alpha=0.5) + 
  geom_point(data=subset(compare_points, label=="I"), aes(x=x, y=y), col="white", size=1, pch=19) + 
  geom_hline(data=subset(compare_points, label=="I"), aes(yintercept=y), col="white", lty=2, lwd=1.2, alpha=0.5) + 
  geom_vline(data=subset(compare_points, label=="I"), aes(xintercept=x), col="white", lty=2, lwd=1.2, alpha=0.5) + 
  annotate(geom="text",y=1.03, x=0.125, label=expression("e"["A"]*"<e"["B"])) +
  annotate(geom="text",y=1.03, x=0.575, label=expression("e"["A"]*">e"["B"])) +
  annotate(geom="text",x=1.03, y=0.85, angle=270, label=expression("c"["A"]*">c"["B"]))+
  annotate(geom="text",x=1.03, y=0.35, angle=270, label=expression("c"["A"]*"<c"["B"]))

dummy_dat = data.frame(x=c(1,2,3,4,5), y=c(1,2,3,4,5), 
                       Genotype=factor(c("ab only","aB and ab","aB only","Ab and ab", "Ab only"), levels=c("ab only","aB and ab","aB only","Ab and ab", "Ab only")))
dummy_plot =  ggplot(data=dummy_dat,aes(x=x, y=y)) +
  geom_tile(aes(fill=Genotype)) + 
  theme_classic() + 
  scale_fill_manual(values = c( "#CCCCCC","#66CCFF", "#3366FF", "#FF99FF","#FF3399"), 
                    name="Equilibrium\nCondition")
Fig1_leg = get_legend(dummy_plot)

Fig1 = plot_grid(Fig1a, Fig1b)
Fig1_wleg = plot_grid(Fig1, Fig1_leg, rel_widths = c(0.8,0.2))
Fig1_wleg


#### FIGURE 2 ####

Run_II_R0.01_2 = PREP_PHASEPLANE(Run_II_R0.01)
Fig2a = ggplot(data=Run_II_R0.01_2, aes(x=e_A, y=c_A)) + 
  geom_tile(aes(fill=eqbm_condition)) + 
  theme_classic() + 
  ylab(expression("Cost of avoidance (c"["A"]*")")) + xlab(expression("Effectiveness of avoidance (e"["A"]*")")) + 
  scale_fill_manual(values = c( "forestgreen", "#3366FF", "#FF3399","#9900CC", "#FF99FF", "#000099","#990066"), 
                    name="Equilibrium\nCondition"
                    #   , labels=c("All four genotypes","Three genotypes", expression("X"["aB"]),expression("X"["aB"]),"5","6","7","8")
  ) +
  ggtitle("a.")  + 
  theme(legend.position="none", plot.title = element_text(hjust = -0.1)) + 
  geom_point(data=subset(compare_points, label=="II"), aes(x=x, y=y), col="white", size=4, pch=21,stroke=1.2, alpha=0.5) + 
  geom_point(data=subset(compare_points, label=="II"), aes(x=x, y=y), col="white", size=1, pch=19) + 
  geom_hline(data=subset(compare_points, label=="II"), aes(yintercept=y), col="white", lty=2, lwd=1.2, alpha=0.5) + 
  geom_vline(data=subset(compare_points, label=="II"), aes(xintercept=x), col="white", lty=2, lwd=1.2, alpha=0.5) + 
  annotate(geom="text",y=1.03, x=0.3, label=expression("e"["A"]*"<e"["B"])) +
  annotate(geom="text",y=1.03, x=0.8, label=expression("e"["A"]*">e"["B"])) +
  annotate(geom="text",x=1.03, y=0.6, angle=270, label=expression("c"["A"]*">c"["B"]))+
  annotate(geom="text",x=1.03, y=0.125, angle=270, label=expression("c"["A"]*"<c"["B"]))

Run_II_R0.5_2 = PREP_PHASEPLANE(Run_II_R0.5)

Fig2b = ggplot(data=Run_II_R0.5_2, aes(x=e_A, y=c_A)) + 
  geom_tile(aes(fill=eqbm_condition)) + 
  theme_classic() + 
  ylab(expression("Cost of avoidance (c"["A"]*")")) + xlab(expression("Effectiveness of avoidance (e"["A"]*")")) + 
  scale_fill_manual(values = c(  "forestgreen","#3366FF","#FF3399", "#9900CC","#FF99FF", "#000099","#990066"), 
                   name="Equilibrium\nCondition"
                    , labels=c("All four genotypes","Resistance only", "Resistance-both\npolymorphism", "Both only","Avoidance-both\npolymorphism","Avoidance only","Avoidance-undefended\npolymorphism")
  ) +
  ggtitle("b.") + theme(legend.position="none", plot.title = element_text(hjust = -0.1))  + 
  geom_point(data=subset(compare_points, label=="II"), aes(x=x, y=y), col="white", size=4, pch=21,stroke=1.2, alpha=0.5) + 
  geom_point(data=subset(compare_points, label=="II"), aes(x=x, y=y), col="white", size=1, pch=19) + 
  geom_hline(data=subset(compare_points, label=="II"), aes(yintercept=y), col="white", lty=2, lwd=1.2, alpha=0.5) + 
  geom_vline(data=subset(compare_points, label=="II"), aes(xintercept=x), col="white", lty=2, lwd=1.2, alpha=0.5) + 
  annotate(geom="text",y=1.03, x=0.3, label=expression("e"["A"]*"<e"["B"])) +
  annotate(geom="text",y=1.03, x=0.8, label=expression("e"["A"]*">e"["B"])) +
  annotate(geom="text",x=1.03, y=0.6, angle=270, label=expression("c"["A"]*">c"["B"]))+
  annotate(geom="text",x=1.03, y=0.125, angle=270, label=expression("c"["A"]*"<c"["B"]))


  dummy_dat_Fig2 = data.frame(x=c(1,2,3,4,5,6,7), y=c(1,2,3,4,5,6,7), 
                         Genotype=factor(c("All four genotypes","aB only","AB and aB","AB only", "AB and Ab", "Ab only", "Ab and ab"), 
                                         levels=c("All four genotypes","aB only","AB and aB","AB only", "AB and Ab", "Ab only", "Ab and ab")))
  dummy_plot_Fig2 =  ggplot(data=dummy_dat_Fig2,aes(x=x, y=y)) +
    geom_tile(aes(fill=Genotype)) + 
    theme_classic() + 
    scale_fill_manual(values = c("forestgreen","#3366FF", "#000099", "#9900CC","#990066", "#FF3399","#FF99FF"), 
                      name="Equilibrium\nCondition")
  Fig2_leg = get_legend(dummy_plot_Fig2)
  
  
  Fig2 = plot_grid(Fig2a, Fig2b)
  Fig2_wleg = plot_grid(Fig2, Fig2_leg, rel_widths = c(0.8,0.2))
  Fig2_wleg 
  
  

#### FIGURE 3 ####
  
Run_III_R0.01_2 = PREP_PHASEPLANE(Run_III_R0.01)
Fig3a = ggplot(data=Run_III_R0.01_2, aes(x=e_A, y=c_A)) + 
    geom_tile(aes(fill=eqbm_condition)) + 
    theme_classic() + 
    ylab(expression("Cost of avoidance (c"["A"]*")")) + xlab(expression("Effectiveness of avoidance (e"["A"]*")")) + 
    scale_fill_manual(values = c( "forestgreen",  "#FF3399", "#66CCFF",  "#FF99FF", "#990066"), 
                      name="Equilibrium\nCondition"
                      #  , labels=c("All four genotypes","Three genotypes", expression("X"["aB"]),expression("X"["aB"]),"5","6","7","8")
    ) +
  ggtitle("a.") + theme(legend.position="none", plot.title = element_text(hjust = -0.1))  + 
  geom_point(data=subset(compare_points, label=="III"), aes(x=x, y=y), col="white", size=4, pch=21,stroke=1.2, alpha=0.5) + 
    geom_point(data=subset(compare_points, label=="III"), aes(x=x, y=y), col="white", size=1, pch=19) + 
    geom_hline(data=subset(compare_points, label=="III"), aes(yintercept=y), col="white", lty=2, lwd=1.2, alpha=0.5) + 
    geom_vline(data=subset(compare_points, label=="III"), aes(xintercept=x), col="white", lty=2, lwd=1.2, alpha=0.5) + 
    annotate(geom="text",y=1.03, x=0.425, label=expression("e"["A"]*"<e"["B"])) +
    annotate(geom="text",y=1.03, x=0.925, label=expression("e"["A"]*">e"["B"])) +
    annotate(geom="text",x=1.03, y=0.325, angle=270, label=expression("c"["A"]*"<c"["B"]))+
    annotate(geom="text",x=1.03, y=0.825, angle=270, label=expression("c"["A"]*">c"["B"]))
  
Run_III_R0.5_2 = PREP_PHASEPLANE(Run_III_R0.5)
Fig3b = ggplot(data=Run_III_R0.5_2, aes(x=e_A, y=c_A)) + 
    geom_tile(aes(fill=eqbm_condition)) + 
    theme_classic() + 
    ylab(expression("Cost of avoidance (c"["A"]*")")) + xlab(expression("Effectiveness of avoidance (e"["A"]*")")) + 
  scale_fill_manual(values = c( "forestgreen",  "#FF3399", "#66CCFF",  "#FF99FF", "#990066"), 
                    name="Equilibrium\nCondition"
                    #  , labels=c("All four genotypes","Three genotypes", expression("X"["aB"]),expression("X"["aB"]),"5","6","7","8")
  ) +
  ggtitle("b.") + theme(legend.position="none", plot.title = element_text(hjust = -0.1))  + 
  geom_point(data=subset(compare_points, label=="III"), aes(x=x, y=y), col="white", size=4, pch=21,stroke=1.2, alpha=0.5) + 
  geom_point(data=subset(compare_points, label=="III"), aes(x=x, y=y), col="white", size=1, pch=19) + 
  geom_hline(data=subset(compare_points, label=="III"), aes(yintercept=y), col="white", lty=2, lwd=1.2, alpha=0.5) + 
  geom_vline(data=subset(compare_points, label=="III"), aes(xintercept=x), col="white", lty=2, lwd=1.2, alpha=0.5) + 
  annotate(geom="text",y=1.03, x=0.425, label=expression("e"["A"]*"<e"["B"])) +
  annotate(geom="text",y=1.03, x=0.925, label=expression("e"["A"]*">e"["B"])) +
  annotate(geom="text",x=1.03, y=0.325, angle=270, label=expression("c"["A"]*"<c"["B"]))+
  annotate(geom="text",x=1.03, y=0.825, angle=270, label=expression("c"["A"]*">c"["B"]))



dummy_dat_Fig3 = data.frame(x=c(1,2,3,4,5), y=c(1,2,3,4,5), 
                            Genotype=factor(c("All four genotypes","aB and ab", "AB and Ab", "Ab only", "Ab and ab"), 
                                            levels=c("All four genotypes","aB and ab", "AB and Ab", "Ab only", "Ab and ab")))
dummy_plot_Fig3 =  ggplot(data=dummy_dat_Fig3,aes(x=x, y=y)) +
  geom_tile(aes(fill=Genotype)) + 
  theme_classic() + 
  scale_fill_manual(values = c("forestgreen","#66CCFF","#990066", "#FF3399","#FF99FF"), 
                    name="Equilibrium\nCondition")
Fig3_leg = get_legend(dummy_plot_Fig3)


Fig3 = plot_grid(Fig3a, Fig3b)
Fig3_wleg = plot_grid(Fig3, Fig3_leg, rel_widths = c(0.8,0.2))
Fig3_wleg 



######################
# Figures in supplementary materials

Run_I_R0= readRDS("./RDS_Runs to EQ/Run_I_R0.rds")
Run_II_R0= readRDS("./RDS_Runs to EQ/Run_II_R0.rds")
Run_III_R0= readRDS("./RDS_Runs to EQ/Run_III_R0.rds")

#Figure 3
Run_I_R0_2 = PREP_PHASEPLANE(Run_I_R0)

FigS3a = ggplot(data=Run_I_R0_2, aes(x=e_A, y=c_A)) + 
  ggtitle("a.") +
  ylim(c(0,1.05)) + xlim(0,1.05) +
  geom_tile(aes(fill=eqbm_condition)) + 
  theme_classic() + 
  theme(legend.position="none", plot.title = element_text(hjust = -0.1)) +
  scale_fill_manual(values = c("#CCCCCC","#FF3399","#FF99FF"), 
                    name="Equilibrium Condition",
                    labels=c("ab only","Ab only","Ab and ab")) +
  ylab(expression("Cost of avoidance (c"["A"]*")")) + xlab(expression("Effectiveness of avoidance (e"["A"]*")"))   + 
  geom_point(data=subset(compare_points, label=="I"), aes(x=x, y=y), col="white", size=4, pch=21,stroke=1.2, alpha=0.5) + 
  geom_point(data=subset(compare_points, label=="I"), aes(x=x, y=y), col="white", size=1, pch=19) + 
  geom_hline(data=subset(compare_points, label=="I"), aes(yintercept=y), col="white", lty=2, lwd=1.2, alpha=0.5) + 
  geom_vline(data=subset(compare_points, label=="I"), aes(xintercept=x), col="white", lty=2, lwd=1.2, alpha=0.5) + 
  annotate(geom="text",y=1.03, x=0.125, label=expression("e"["A"]*"<e"["B"])) +
  annotate(geom="text",y=1.03, x=0.575, label=expression("e"["A"]*">e"["B"])) +
  annotate(geom="text",x=1.03, y=0.85, angle=270, label=expression("c"["A"]*">c"["B"]))+
  annotate(geom="text",x=1.03, y=0.35, angle=270, label=expression("c"["A"]*"<c"["B"]))



Run_II_R0_2 = PREP_PHASEPLANE_R0(Run_II_R0)

FigS3b = ggplot(data=Run_II_R0_2, aes(x=e_A, y=c_A)) + 
  geom_tile(aes(fill=eqbm_condition)) + 
  theme_classic() + 
  ylab(expression("Cost of avoidance (c"["A"]*")")) + xlab(expression("Effectiveness of avoidance (e"["A"]*")")) + 
  scale_fill_manual(values = c( "#CCFFCC","#3366FF","#FF3399","#9900CC", "#FF99FF","#CCCCFF", "#000099", "#990066"), 
                    name="Equilibrium\nCondition"  ) +
  ggtitle("b.")  + 
  theme(legend.position="none", plot.title = element_text(hjust = -0.1)) + 
  geom_point(data=subset(compare_points, label=="II"), aes(x=x, y=y), col="white", size=4, pch=21,stroke=1.2, alpha=0.5) + 
  geom_point(data=subset(compare_points, label=="II"), aes(x=x, y=y), col="white", size=1, pch=19) + 
  geom_hline(data=subset(compare_points, label=="II"), aes(yintercept=y), col="white", lty=2, lwd=1.2, alpha=0.5) + 
  geom_vline(data=subset(compare_points, label=="II"), aes(xintercept=x), col="white", lty=2, lwd=1.2, alpha=0.5) + 
  annotate(geom="text",y=1.03, x=0.3, label=expression("e"["A"]*"<e"["B"])) +
  annotate(geom="text",y=1.03, x=0.8, label=expression("e"["A"]*">e"["B"])) +
  annotate(geom="text",x=1.03, y=0.6, angle=270, label=expression("c"["A"]*">c"["B"]))+
  annotate(geom="text",x=1.03, y=0.125, angle=270, label=expression("c"["A"]*"<c"["B"]))



Run_III_R0_2 = PREP_PHASEPLANE_R0(Run_III_R0)

FigS3c = ggplot(data=Run_III_R0_2, aes(x=e_A, y=c_A)) + 
  geom_tile(aes(fill=eqbm_condition)) + 
  theme_classic() + 
  ylab(expression("Cost of avoidance (c"["A"]*")")) + xlab(expression("Effectiveness of avoidance (e"["A"]*")")) + 
  scale_fill_manual(values = c( "forestgreen",  "#CCFFCC","#FF3399", "#66CCFF","#FF99FF","#CCCCFF","#990066"), 
                    name="Equilibrium\nCondition"  ) +
  ggtitle("c.") + 
  theme(legend.position="none", plot.title = element_text(hjust = -0.1))  + 
  geom_point(data=subset(compare_points, label=="III"), aes(x=x, y=y), col="white", size=4, pch=21,stroke=1.2, alpha=0.5) + 
  geom_point(data=subset(compare_points, label=="III"), aes(x=x, y=y), col="white", size=1, pch=19) + 
  geom_hline(data=subset(compare_points, label=="III"), aes(yintercept=y), col="white", lty=2, lwd=1.2, alpha=0.5) + 
  geom_vline(data=subset(compare_points, label=="III"), aes(xintercept=x), col="white", lty=2, lwd=1.2, alpha=0.5) + 
  annotate(geom="text",y=1.03, x=0.425, label=expression("e"["A"]*"<e"["B"])) +
  annotate(geom="text",y=1.03, x=0.925, label=expression("e"["A"]*">e"["B"])) +
  annotate(geom="text",x=1.03, y=0.325, angle=270, label=expression("c"["A"]*"<c"["B"]))+
  annotate(geom="text",x=1.03, y=0.825, angle=270, label=expression("c"["A"]*">c"["B"]))


dummy_dat_FigS3 = data.frame(x=c(seq(1:11)), y=c(seq(1:11)), 
                             Genotype = factor(c("All four genotypes", "Three genotypes", "aB and ab","aB only", "AB and aB", "AB only", "AB and Ab", "Ab only","Ab and ab", "Ab and aB","ab only"),
                                              levels=c("All four genotypes", "Three genotypes", "aB and ab","aB only", "AB and aB", "AB only", "AB and Ab", "Ab only","Ab and ab", "Ab and aB","ab only")
                             ))
dummy_plot_FigS3 =  ggplot(data=dummy_dat_FigS3,aes(x=x, y=y)) +
  geom_tile(aes(fill=Genotype)) + 
  theme_classic() + 
  scale_fill_manual(values = c(  "forestgreen",  "#CCFFCC", "#66CCFF","#3366FF","#000099", "#9900CC","#990066", "#FF3399","#FF99FF","#CCCCFF","#CCCCCC"), 
                    name="Equilibrium Condition")
FigS3_leg = get_legend(dummy_plot_FigS3)


FigS3 = plot_grid(FigS3a, FigS3b, FigS3c, nrow=1)
FigS3_wleg = plot_grid(FigS3, FigS3_leg, rel_widths = c(0.85,0.15))
FigS3_wleg 


###########################
# Figure S4 -  LD at equilibrium
### Point I LD is always zero at equilibrium

# panel a. Point II R=0
Run_II_R0_Dcorr = Run_II_R0_2 %>%
  mutate(
    A=(X_AB+X_Ab), 
    B=(X_AB+X_aB), 
    a=(X_aB+X_ab),
    b=(X_Ab+X_ab),
    D=(X_AB - (A*B)),
    D_corr=(D/sqrt(A*B*a*b)) ) %>%
  replace_na(list(D_corr=0)) 

Run_II_R0_Dcorr$D_corr[is.infinite(Run_II_R0_Dcorr$D_corr)]=0

FigS4a = ggplot(data=Run_II_R0_Dcorr, aes(x=e_A, y=c_A)) + 
  geom_tile(aes(fill=round(D_corr,10))) +  theme_classic() + 
  ylab(expression("Cost of avoidance (c"["A"]*")")) + xlab(expression("Effectiveness of avoidance (e"["A"]*")")) + 
  scale_fill_gradient2(low="firebrick1", mid="white", high="cornflowerblue", 
                       midpoint=0, limits=c(-1,1), name="Corrected D")+
  theme(legend.position = "none") + ggtitle("a. Point II, R=0")


# panel b. Point II R=0.01
Run_II_R0.01_Dcorr = Run_II_R0.01_2 %>%
  mutate(
    A=(X_AB+X_Ab), 
    B=(X_AB+X_aB), 
    a=(X_aB+X_ab),
    b=(X_Ab+X_ab),
    D=(X_AB - (A*B)),
    D_corr=(D/sqrt(A*B*a*b)) ) %>%
  replace_na(list(D_corr=0)) 

Run_II_R0.01_Dcorr$D_corr[is.infinite(Run_II_R0.01_Dcorr$D_corr)]=0

FigS4b = ggplot(data=Run_II_R0.01_Dcorr, aes(x=e_A, y=c_A)) + 
  geom_tile(aes(fill=round(D_corr,10))) +  theme_classic() + 
  ylab(expression("Cost of avoidance (c"["A"]*")")) + xlab(expression("Effectiveness of avoidance (e"["A"]*")")) + 
  scale_fill_gradient2(low="firebrick1", mid="white", high="cornflowerblue", 
                       midpoint=0, limits=c(-1,1), name="Corrected D")+
  theme(legend.position = "none") + ggtitle("b. Point II, R=0.01")

# panel c. Point II R=0.5
Run_II_R0.5_Dcorr = Run_II_R0.5_2 %>%
  mutate(
    A=(X_AB+X_Ab), 
    B=(X_AB+X_aB), 
    a=(X_aB+X_ab),
    b=(X_Ab+X_ab),
    D=(X_AB - (A*B)),
    D_corr=(D/sqrt(A*B*a*b)) ) %>%
  replace_na(list(D_corr=0)) 

Run_II_R0.5_Dcorr$D_corr[is.infinite(Run_II_R0.5_Dcorr$D_corr)]=0

FigS4c = ggplot(data=Run_II_R0.5_Dcorr, aes(x=e_A, y=c_A)) + 
  geom_tile(aes(fill=round(D_corr,10))) +  theme_classic() + 
  ylab(expression("Cost of avoidance (c"["A"]*")")) + xlab(expression("Effectiveness of avoidance (e"["A"]*")")) + 
  scale_fill_gradient2(low="firebrick1", mid="white", high="cornflowerblue", 
                       midpoint=0, limits=c(-1,1), name="Corrected D")+
  theme(legend.position = "none") + ggtitle("c. Point II, R=0.5")


# panel d. Point III R=0
Run_III_R0_Dcorr = Run_III_R0_2 %>%
  mutate(
    A=(X_AB+X_Ab), 
    B=(X_AB+X_aB), 
    a=(X_aB+X_ab),
    b=(X_Ab+X_ab),
    D=(X_AB - (A*B)),
    D_corr=(D/sqrt(A*B*a*b)) ) %>%
  replace_na(list(D_corr=0)) 

Run_III_R0_Dcorr$D_corr[is.infinite(Run_III_R0_Dcorr$D_corr)]=0

FigS4d = ggplot(data=Run_III_R0_Dcorr, aes(x=e_A, y=c_A)) + 
  geom_tile(aes(fill=round(D_corr,10))) +  theme_classic() + 
  ylab(expression("Cost of avoidance (c"["A"]*")")) + xlab(expression("Effectiveness of avoidance (e"["A"]*")")) + 
  scale_fill_gradient2(low="firebrick1", mid="white", high="cornflowerblue", 
                       midpoint=0, limits=c(-1,1), name="Corrected D")+
  theme(legend.position = "none") + ggtitle("d. Point III, R=0")


# panel e. Point III R=0.01
Run_III_R0.01_Dcorr = Run_III_R0.01_2 %>%
  mutate(
    A=(X_AB+X_Ab), 
    B=(X_AB+X_aB), 
    a=(X_aB+X_ab),
    b=(X_Ab+X_ab),
    D=(X_AB - (A*B)),
    D_corr=(D/sqrt(A*B*a*b)) ) %>%
  replace_na(list(D_corr=0)) 

Run_III_R0.01_Dcorr$D_corr[is.infinite(Run_III_R0.01_Dcorr$D_corr)]=0

FigS4e = ggplot(data=Run_III_R0.01_Dcorr, aes(x=e_A, y=c_A)) + 
  geom_tile(aes(fill=round(D_corr,10))) +  theme_classic() + 
  ylab(expression("Cost of avoidance (c"["A"]*")")) + xlab(expression("Effectiveness of avoidance (e"["A"]*")")) + 
  scale_fill_gradient2(low="firebrick1", mid="white", high="cornflowerblue", 
                       midpoint=0, limits=c(-1,1), name="Corrected D")+
  theme(legend.position = "none") + ggtitle("e. Point III, R=0.01")

# panel f. Point III R=0.5
Run_III_R0.5_Dcorr = Run_III_R0.5_2 %>%
  mutate(
    A=(X_AB+X_Ab), 
    B=(X_AB+X_aB), 
    a=(X_aB+X_ab),
    b=(X_Ab+X_ab),
    D=(X_AB - (A*B)),
    D_corr=(D/sqrt(A*B*a*b)) ) %>%
  replace_na(list(D_corr=0)) 

Run_III_R0.5_Dcorr$D_corr[is.infinite(Run_III_R0.5_Dcorr$D_corr)]=0

FigS4f = ggplot(data=Run_III_R0.5_Dcorr, aes(x=e_A, y=c_A)) + 
  geom_tile(aes(fill=round(D_corr,10))) +  theme_classic() + 
  ylab(expression("Cost of avoidance (c"["A"]*")")) + xlab(expression("Effectiveness of avoidance (e"["A"]*")")) + 
  scale_fill_gradient2(low="firebrick1", mid="white", high="cornflowerblue", 
                       midpoint=0, limits=c(-1,1), name="Corrected D")+
  theme(legend.position = "none") + ggtitle("f. Point III, R=0.5")

#put the whole grid together

FigS4_leg_dummy = ggplot(data=Run_III_R0.5_Dcorr, aes(x=e_A, y=c_A)) + 
  geom_tile(aes(fill=D_corr)) +  theme_classic() + 
  ylab(expression("Cost of avoidance (c"["A"]*")")) + xlab(expression("Effectiveness of avoidance (e"["A"]*")")) + 
  scale_fill_gradient2(low="firebrick2", mid="white", high="cornflowerblue", 
                       midpoint=0, limits=c(-1,1), name="D'") + 
  ggtitle("f. Point III, R=0.5")

legendS4 <- get_legend(FigS4_leg_dummy)

grid_figS4 = plot_grid(FigS4a, FigS4b, FigS4c,
                       FigS4d, FigS4e, FigS4f, nrow=2)

plot_grid(grid_figS4, legendS4, rel_widths = c(.9,.1))


###########################
# Figure S5

Run_III_R0_inv_trans = readRDS("./RDS_Runs to EQ/Run_III_R0_inv.trans.rds")
Run_III_R0_inv_cis = readRDS("./RDS_Runs to EQ/Run_III_R0_inv.cis.rds")
Run_III_R0.01_inv_trans = readRDS("./RDS_Runs to EQ/Run_III_R0.01_inv.trans.rds")
Run_III_R0.5_inv_trans = readRDS("./RDS_Runs to EQ/Run_III_R0.5_inv.trans.rds")

compare_points = data.frame(x=c(0.25, 0.60, 0.85), y=c(0.70, 0.25, 0.65), label=c("I","II","III"))

Run_III_R0_inv_trans_2 = PREP_PHASEPLANE_R0(Run_III_R0_inv_trans)

FigS5a = ggplot(data=Run_III_R0_inv_trans_2, aes(x=e_A, y=c_A)) + 
  ggtitle("a.") +
  ylim(c(0,1.05)) + xlim(0,1.05) +
  geom_tile(aes(fill=eqbm_condition)) + 
  theme_classic() + 
  theme(legend.position="none", plot.title = element_text(hjust = -0.1)) +
  scale_fill_manual(values = c("#CCFFCC", "#FF3399","#66CCFF","#FF99FF","#CCCCFF" ), 
                    name="Equilibrium Condition") +
  ylab(expression("Cost of avoidance (c"["A"]*")")) + xlab(expression("Effectiveness of avoidance (e"["A"]*")"))   + 
  geom_point(data=subset(compare_points, label=="III"), aes(x=x, y=y), col="white", size=4, pch=21,stroke=1.2, alpha=0.5) + 
  geom_point(data=subset(compare_points, label=="III"), aes(x=x, y=y), col="white", size=1, pch=19) + 
  geom_hline(data=subset(compare_points, label=="III"), aes(yintercept=y), col="white", lty=2, lwd=1.2, alpha=0.5) + 
  geom_vline(data=subset(compare_points, label=="III"), aes(xintercept=x), col="white", lty=2, lwd=1.2, alpha=0.5) + 
  annotate(geom="text",y=1.03, x=0.425, label=expression("e"["A"]*"<e"["B"])) +
  annotate(geom="text",y=1.03, x=0.925, label=expression("e"["A"]*">e"["B"])) +
  annotate(geom="text",x=1.03, y=0.325, angle=270, label=expression("c"["A"]*"<c"["B"]))+
  annotate(geom="text",x=1.03, y=0.825, angle=270, label=expression("c"["A"]*">c"["B"]))




Run_III_R0_inv_cis_2 = PREP_PHASEPLANE_R0(Run_III_R0_inv_cis) 
rownames(Run_III_R0_inv_cis_2[which(is.na(Run_III_R0_inv_cis_2$X_AB)),])



FigS5b = ggplot(data=Run_III_R0_inv_cis_2, aes(x=e_A, y=c_A)) + 
  ggtitle("b.") +
  ylim(c(0,1.05)) + xlim(0,1.05) +
  geom_tile(aes(fill=eqbm_condition)) + 
  theme_classic() + 
   theme(legend.position="none", plot.title = element_text(hjust = -0.1)) +
   scale_fill_manual(values = c("#CCFFCC","#66CCFF","#CC99FF"), 
                    name="Equilibrium Condition") +
  ylab(expression("Cost of avoidance (c"["A"]*")")) + xlab(expression("Effectiveness of avoidance (e"["A"]*")"))   + 
  geom_point(data=subset(compare_points, label=="III"), aes(x=x, y=y), col="white", size=4, pch=21,stroke=1.2, alpha=0.5) + 
  geom_point(data=subset(compare_points, label=="III"), aes(x=x, y=y), col="white", size=1, pch=19) + 
  geom_hline(data=subset(compare_points, label=="III"), aes(yintercept=y), col="white", lty=2, lwd=1.2, alpha=0.5) + 
  geom_vline(data=subset(compare_points, label=="III"), aes(xintercept=x), col="white", lty=2, lwd=1.2, alpha=0.5) + 
  annotate(geom="text",y=1.03, x=0.425, label=expression("e"["A"]*"<e"["B"])) +
  annotate(geom="text",y=1.03, x=0.925, label=expression("e"["A"]*">e"["B"])) +
  annotate(geom="text",x=1.03, y=0.325, angle=270, label=expression("c"["A"]*"<c"["B"]))+
  annotate(geom="text",x=1.03, y=0.825, angle=270, label=expression("c"["A"]*">c"["B"]))


Run_III_R0.01_inv_trans_2 = PREP_PHASEPLANE(Run_III_R0.01_inv_trans)

FigS5c = ggplot(data=Run_III_R0.01_inv_trans_2, aes(x=e_A, y=c_A)) + 
  ggtitle("c.") +
  ylim(c(0,1.05)) + xlim(0,1.05) +
  geom_tile(aes(fill=eqbm_condition)) + 
  theme_classic() + 
   theme(legend.position="none", plot.title = element_text(hjust = -0.1)) +
   scale_fill_manual(values = c("forestgreen","#FF3399","#66CCFF","#FF99FF","#990066"), 
                    name="Equilibrium Condition") +
  ylab(expression("Cost of avoidance (c"["A"]*")")) + xlab(expression("Effectiveness of avoidance (e"["A"]*")"))   + 
  geom_point(data=subset(compare_points, label=="III"), aes(x=x, y=y), col="white", size=4, pch=21,stroke=1.2, alpha=0.5) + 
  geom_point(data=subset(compare_points, label=="III"), aes(x=x, y=y), col="white", size=1, pch=19) + 
  geom_hline(data=subset(compare_points, label=="III"), aes(yintercept=y), col="white", lty=2, lwd=1.2, alpha=0.5) + 
  geom_vline(data=subset(compare_points, label=="III"), aes(xintercept=x), col="white", lty=2, lwd=1.2, alpha=0.5) + 
  annotate(geom="text",y=1.03, x=0.425, label=expression("e"["A"]*"<e"["B"])) +
  annotate(geom="text",y=1.03, x=0.925, label=expression("e"["A"]*">e"["B"])) +
  annotate(geom="text",x=1.03, y=0.325, angle=270, label=expression("c"["A"]*"<c"["B"]))+
  annotate(geom="text",x=1.03, y=0.825, angle=270, label=expression("c"["A"]*">c"["B"]))



Run_III_R0.5_inv_trans_2 = PREP_PHASEPLANE(Run_III_R0.5_inv_trans)

FigS5d = ggplot(data=Run_III_R0.5_inv_trans_2, aes(x=e_A, y=c_A)) + 
  ggtitle("d.") +
  ylim(c(0,1.05)) + xlim(0,1.05) +
  geom_tile(aes(fill=eqbm_condition)) + 
  theme_classic() + 
   theme(legend.position="none", plot.title = element_text(hjust = -0.1)) +
   scale_fill_manual(values = c(c("forestgreen", "#FF3399","#66CCFF","#FF99FF","#990066")), 
                    name="Equilibrium Condition") +
  ylab(expression("Cost of avoidance (c"["A"]*")")) + xlab(expression("Effectiveness of avoidance (e"["A"]*")"))   + 
  geom_point(data=subset(compare_points, label=="III"), aes(x=x, y=y), col="white", size=4, pch=21,stroke=1.2, alpha=0.5) + 
  geom_point(data=subset(compare_points, label=="III"), aes(x=x, y=y), col="white", size=1, pch=19) + 
  geom_hline(data=subset(compare_points, label=="III"), aes(yintercept=y), col="white", lty=2, lwd=1.2, alpha=0.5) + 
  geom_vline(data=subset(compare_points, label=="III"), aes(xintercept=x), col="white", lty=2, lwd=1.2, alpha=0.5) + 
  annotate(geom="text",y=1.03, x=0.425, label=expression("e"["A"]*"<e"["B"])) +
  annotate(geom="text",y=1.03, x=0.925, label=expression("e"["A"]*">e"["B"])) +
  annotate(geom="text",x=1.03, y=0.325, angle=270, label=expression("c"["A"]*"<c"["B"]))+
  annotate(geom="text",x=1.03, y=0.825, angle=270, label=expression("c"["A"]*">c"["B"]))


#Fig S5 put together
dummy_dat_FigS5 = data.frame(x=c(1,2,3,4,5,6,7,8), y=c(1,2,3,4,5,6,7,8), 
                            Genotype=factor(c("All four genotypes","Three genotypes", "aB and ab", "AB and Ab", "Ab only", "Ab and ab", "AB and ab", "Ab and aB"), 
                                            levels=c("All four genotypes","Three genotypes", "aB and ab", "AB and Ab", "Ab only", "Ab and ab", "AB and ab", "Ab and aB")))
dummy_plot_FigS5 =  ggplot(data=dummy_dat_FigS5,aes(x=x, y=y)) +
  geom_tile(aes(fill=Genotype)) + 
  theme_classic() + 
  scale_fill_manual(values = c("forestgreen","#CCFFCC","#66CCFF","#990066", "#FF3399","#FF99FF","#CC99FF","#CCCCFF"), 
                    name="Equilibrium\nCondition")
FigS5_leg = get_legend(dummy_plot_FigS5)


FigS5 = plot_grid(FigS5a, FigS5b, FigS5c, FigS5d, nrow=2)
FigS5_wleg = plot_grid(FigS5, FigS5_leg, rel_widths = c(0.8,0.2))
FigS5_wleg 





# Reed-Frost contact patterns govern avoidance
# Figure S6
avoidance_only_RF = readRDS("./RDS_Runs to EQ/RF Supplement_Fig S6a.rds")

avoidance_only_RF_eq = avoidance_only_RF  %>% mutate(eqbm_cond = ifelse(freqAB>0 & freqAb>0 & freqaB>0 & freqab>0, paste("All four genotypes"),
                                                                        ifelse(freqAB==0 & freqAb>0 & freqaB==0 & freqab>0, paste("freqAb, freqab"),
                                                                               ifelse(freqAB==0 & freqAb==0 & freqaB>0 & freqab>0, paste("freqaB, freqab"),
                                                                                      ifelse(freqAB==0 & freqAb==0 & freqaB==0 & freqab>0, paste("freqab only"),
                                                                                             ifelse(freqAB>0 & freqAb==0 & freqaB==0 & freqab==0, paste("freqAB only"),
                                                                                                    ifelse(freqAB==0 & freqAb>0 & freqaB==0 & freqab==0, paste("freqAb only"),
                                                                                                           ifelse(freqAB==0 & freqAb==0 & freqaB>0 & freqab==0, paste("freqaB only"),
                                                                                                                  ifelse(freqAB>0 & freqAb==0 & freqaB>0 & freqab==0, paste("freqAB, freqaB"),
                                                                                                                         ifelse(freqAB>0 & freqAb>0 & freqaB==0 & freqab==0, paste("freqAB, freqAb"),
                                                                                                                                ifelse(freqAB>0 & freqAb==0 & freqaB==0 & freqab>0, paste("freqAB, freqab"),
                                                                                                                                       ifelse(freqAB==0 & freqAb>0 & freqaB>0 & freqab==0, paste("freqAb, freqaB"),
                                                                                                                                              
                                                                                                                                              paste("All four genotypes")))))))))))))

avoid_plot_RF = ggplot(data=avoidance_only_RF_eq, aes(x=e_A, y=c_A)) + 
  theme_classic() + 
  geom_tile(aes(fill=eqbm_cond)) + 
  theme_classic() + 
  scale_fill_manual(values = c( "#CCCCCC",  "#FF3399", "#FF99FF"), 
                    name="Equilibrium Condition") +
  ylab(expression("Cost of avoidance (c"["A"]*")")) + xlab(expression("Effectiveness of avoidance (e"["A"]*")")) +
  theme(legend.position="none") + ggtitle("a.")


avoidance_resistfix_RF = readRDS("./RDS_Runs to EQ/RF Supplement_Fig S6b.rds")

avoidance_resistfix_RF_eq = avoidance_resistfix_RF  %>% mutate(eqbm_cond = ifelse(freqAB>0 & freqAb>0 & freqaB>0 & freqab>0, paste("All four genotypes"),
                                                                                  ifelse(freqAB==0 & freqAb>0 & freqaB==0 & freqab>0, paste("Ab, ab"),
                                                                                         ifelse(freqAB==0 & freqAb==0 & freqaB>0 & freqab>0, paste("aB, ab"),
                                                                                                ifelse(freqAB==0 & freqAb==0 & freqaB==0 & freqab>0, paste("ab only"),
                                                                                                       ifelse(freqAB>0 & freqAb==0 & freqaB==0 & freqab==0, paste("AB only"),
                                                                                                              ifelse(freqAB==0 & freqAb>0 & freqaB==0 & freqab==0, paste("Ab only"),
                                                                                                                     ifelse(freqAB==0 & freqAb==0 & freqaB>0 & freqab==0, paste("aB only"),
                                                                                                                            ifelse(freqAB>0 & freqAb==0 & freqaB>0 & freqab==0, paste("AB, aB"),
                                                                                                                                   ifelse(freqAB>0 & freqAb>0 & freqaB==0 & freqab==0, paste("AB, Ab"),
                                                                                                                                          ifelse(freqAB>0 & freqAb==0 & freqaB==0 & freqab>0, paste("AB, ab"),
                                                                                                                                                 ifelse(freqAB==0 & freqAb>0 & freqaB>0 & freqab==0, paste("All four genotypes"),
                                                                                                                                                        
                                                                                                                                                        paste("All four genotypes")))))))))))))
avoidance_resistfix_plot_RF = ggplot(data=avoidance_resistfix_RF_eq, aes(x=e_A, y=c_A)) + 
  theme_classic() + 
  geom_tile(aes(fill=eqbm_cond)) + 
  scale_fill_manual(values = c(  "#CCCCCC", "#3366FF", "#FF3399",  "#9900CC","#FF99FF","#000099","#990066","forestgreen"), 
                    name="Equilibrium\nCondition") +
  ylab(expression("Cost of avoidance (c"["A"]*")")) + xlab(expression("Effectiveness of avoidance (e"["A"]*")")) +
  theme(legend.position="none") + ggtitle("b.")



avoidance_resistpoly_RF = readRDS("./RDS_Runs to EQ/RF Supplement_Fig S6c.rds")

avoidance_resistpoly_RF_eq = avoidance_resistpoly_RF  %>% mutate(eqbm_cond = ifelse(freqAB>0 & freqAb>0 & freqaB>0 & freqab>0, paste("All four genotypes"),
                                                                                    ifelse(freqAB==0 & freqAb>0 & freqaB==0 & freqab>0, paste("Ab, ab"),
                                                                                           ifelse(freqAB==0 & freqAb==0 & freqaB>0 & freqab>0, paste("aB, ab"),
                                                                                                  ifelse(freqAB==0 & freqAb==0 & freqaB==0 & freqab>0, paste("ab only"),
                                                                                                         ifelse(freqAB>0 & freqAb==0 & freqaB==0 & freqab==0, paste("AB only"),
                                                                                                                ifelse(freqAB==0 & freqAb>0 & freqaB==0 & freqab==0, paste("Ab only"),
                                                                                                                       ifelse(freqAB==0 & freqAb==0 & freqaB>0 & freqab==0, paste("aB only"),
                                                                                                                              ifelse(freqAB>0 & freqAb==0 & freqaB>0 & freqab==0, paste("AB, aB"),
                                                                                                                                     ifelse(freqAB>0 & freqAb>0 & freqaB==0 & freqab==0, paste("AB, Ab"),
                                                                                                                                            ifelse(freqAB>0 & freqAb==0 & freqaB==0 & freqab>0, paste("AB, ab"),
                                                                                                                                                   ifelse(freqAB==0 & freqAb>0 & freqaB>0 & freqab==0, paste("All four genotypes"),
                                                                                                                                                          
                                                                                                                                                          paste("All four genotypes")))))))))))))


avoidance_resistpoly_RF_eq$eqbm_cond[is.na(avoidance_resistpoly_RF_eq$eqbm_cond)]="Ab, ab"

avoidance_resistpoly_RF_plot = ggplot(data=avoidance_resistpoly_RF_eq, aes(x=e_A, y=c_A)) + 
  theme_classic() + 
  geom_tile(aes(fill=eqbm_cond)) + 
  scale_fill_manual(values = c(   "#CCCCCC",  "#FF3399", "#66CCFF","#FF99FF","#990066","forestgreen"), 
                    name="Equilibrium Condition") +
  ylab(expression("Cost of avoidance (c"["A"]*")")) + xlab(expression("Effectiveness of avoidance (e"["A"]*")")) +
  theme(legend.position="none") + ggtitle("c.")



Fig_RF = plot_grid(avoid_plot_RF,avoidance_resistfix_plot_RF,avoidance_resistpoly_RF_plot, nrow=1)


legcols = data.frame(x=seq(1,9,by=1), y=seq(1,9,by=1), 
                     eq_cond = factor(c("All four genotypes", "aB and ab","aB only", "AB and aB", "AB only", "AB and Ab", "Ab only","Ab and ab","ab only"),
                                      levels=c("All four genotypes", "aB and ab","aB only", "AB and aB", "AB only", "AB and Ab", "Ab only","Ab and ab","ab only")
                     ))
leg_RF = ggplot(legcols, aes(x=x, y=y)) +
  geom_tile(aes(fill=eq_cond)) +
  scale_fill_manual(values = c(  "forestgreen", "#66CCFF","#3366FF","#000099", "#9900CC","#990066", "#FF3399","#FF99FF","#CCCCCC"), 
                    name="Equilibrium Condition"  ) 

legend_RF <- get_legend( leg_RF + theme(legend.box.margin = margin(0, 0, 0, 0)))

plot_grid(Fig_RF, legend_RF, rel_widths = c(2, 0.35))






