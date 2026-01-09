# Code to accompany "Disentangling host genetic variation for avoidance and resistance to pathogens"
# Caroline R. Amoroso - contact at cra2z@virginia.edu or caroline.r.amoroso@gmail.com
# and Janis Antonovics 
# Department of Biology, University of Virginia
# BMC Biology 2026

# Last updated 9 January 2026

# load packages
library(deSolve)
library(tidyverse)

#### define functions ####

#GENERATE_STARTING_NUM calculates the starting number of each genotype, given the desired 
# allele frequencies, linkage disequilibrium, and population size of the starting population.

GENERATE_STARTING_NUM = function(p_set, #allele frequency of A
                                 r_set, #allele frequency of B
                                 D, #linkage disequilibrium;  = D_AB = D_ab = -D_Ab = -D_aB
                                 N_S # population size 
){
  p = p_set # allele frequency of A
  q = 1-p # allele frequency of a
  
  r = r_set # allele frequency of B
  s = 1-r # allele frequency of b
  
  f_AB = p*r + D
  f_Ab = p*s - D
  f_aB = q*r - D
  f_ab = q*s + D
  f_AB+f_Ab+f_aB+ f_ab
  
  S_AB = f_AB*N_S
  S_Ab = f_Ab*N_S
  S_aB = f_aB*N_S
  S_ab = f_ab*N_S
  
  if(S_AB<0 | S_Ab<0 | S_aB<0 | S_ab <0){return(print(paste("D can not be greater than Dmax =", min(p*r, p*s, q*r, q*s))))}else(
    return(c(S_AB, S_Ab, S_aB, S_ab))
    
  )
}


#AR_MODEL is the main model function. It simulates the evolution of avoidance and resistance.
# It takes the following parameters
# b = 1, #baseline birth rate 
# recom = 0.01 or 0.5, 0 in supplement #recombination rate (R in manuscript)
# k = 10^-5, #density dependence (determines carrying capacity of population)
# mu = 0.1, #background mortality (not due to disease)
# delta = 0.8, #baseline probability of pathogen transmission
# c_A = 0.5, #cost of avoidance (allele A)
# c_B = 0.65, #cost of resistance (allele B)
# e_A = 0.9, #level of resistance A
# e_B = 0.85 #level of resistance B


AR_MODEL = function(t, y, pars){ 
  with(as.list(c(y, pars)),{
    
    #total population size
    N = S_AB + S_Ab + S_aB + S_ab + I
    
    
    #mating matrix - what proportion of each offspring genotype according to 
    #recombination rate
    mat = data.frame(Pairing=c("AB x AB", "AB x Ab", "AB x aB", "AB x ab",
                               "Ab x Ab", "Ab x aB", "Ab x ab",
                               "aB x aB", "aB x ab",
                               "ab x ab"), 
                     AB=c(1, 0.5, 0.5, 0.5*(1-recom), 0, 0.5*recom, 0, 0, 0, 0),
                     Ab=c(0, 0.5, 0, 0.5*recom, 1, 0.5*(1-recom), 0.5, 0, 0, 0), 
                     aB=c(0, 0, 0.5, 0.5*recom, 0, 0.5*(1-recom), 0, 1, 0.5, 0), 
                     ab=c(0, 0, 0, 0.5*(1-recom), 0, 0.5*recom, 0.5, 0, 0.5, 1))
    
    #figure out reproducing population size to calculate genotype frequencies...
    N_S = S_AB + S_Ab + S_aB + S_ab
    
    #...considering the frequency of each combination of parental genotypes 
    #according to the frequency of each genotype in the population
    #assuming random mating - no mate preferences
    #(this is represented in the mating matrix in Table S1 (Supplementary Materials) ) 
    mat$freq = c(
      (S_AB/N_S)*(S_AB/N_S), #AB x AB 
      2*(S_AB/N_S)*(S_Ab/N_S), # AB x Ab and Ab x AB
      2*(S_AB/N_S)*(S_aB/N_S), # AB x aB and aB x AB
      2*(S_AB/N_S)*(S_ab/N_S), # AB x ab and ab x AB
      (S_Ab/N_S)*(S_Ab/N_S), # Ab x Ab
      2*(S_Ab/N_S)*(S_aB/N_S), # Ab x aB and aB x Ab
      2*(S_Ab/N_S)*(S_ab/N_S), # Ab x ab and ab x Ab
      (S_aB/N_S)*(S_aB/N_S), # aB x aB
      2*(S_aB/N_S)*(S_ab/N_S), # aB x ab and ab x aB
      (S_ab/N_S)*(S_ab/N_S) # ab x ab
    )
    sum(mat$freq) #check = 1
    
    #based on frequencies of each parent and level of recombination, how many offspring 
    #created by each combination of parents, accounting for recombination
    nextgen_freqs = cbind(mat$freq*mat$AB, mat$freq*mat$Ab, mat$freq*mat$aB, mat$freq*mat$ab)
    colnames(nextgen_freqs) = colnames(mat[2:5])
    
    #total frequencies of each genotype, summed across origin parent combinations
    nextgen = colSums(nextgen_freqs)
    sum(nextgen)
    
    # numbers of births of each genotype according to recombination 
    S_AB_births = nextgen[[1]] * N_S * (b*(1-c_A)*(1-c_B)) / (1+k*N)
    S_Ab_births = nextgen[[2]] * N_S * (b*(1-c_A)) / (1+k*N)
    S_aB_births = nextgen[[3]]  * N_S * (b*(1-c_B)) /(1+k*N)
    S_ab_births = nextgen[[4]] * N_S * b / (1+k*N)
    
    # calculate change in number of each genotype based on births, deaths, and transmission
    dSAB = S_AB_births - mu*S_AB - delta*((1-e_A)*(1-e_B))*S_AB*(I/N)
    dSAb = S_Ab_births - mu*S_Ab - delta*(1-e_A)*S_Ab*(I/N)
    dSaB = S_aB_births - mu*S_aB - delta*(1-e_B)*S_aB*(I/N)
    dSab = S_ab_births - mu*S_ab - delta*S_ab*(I/N)
    dI =  delta*((1-e_A)*(1-e_B)) *S_AB*(I/N) + 
      delta*(1-e_A)*S_Ab*(I/N) +
      delta*(1-e_B)*S_aB*(I/N) +
      delta*S_ab*(I/N) - 
      mu*I

    return(list(c(dSAB, dSAb, dSaB, dSab, dI)))
  }
  )
}


#AR_MODEL_RF is the version of the model where contact rate is explicitly 
#reduced for avoidance using the Reed-Frost (RF) model of infection.
#Addressed in the Supplementary Materials
#This version of the code also has a simplified calculation for recombination
#that is equivalent to the mating matrix. This makes it run faster.

AR_MODEL_RF = function(t, y, pars){ 
  with(as.list(c(y, pars)),{
    
    N= S_AB + S_Ab + S_aB + S_ab + I          # total population size
    N_S = N-I                                # healthy (reproducing)             
    
    #calculate new births accounting for recombination
    
    #genotype frequencies
    s1=S_AB/N_S  
    s2=S_Ab/N_S
    s3=S_aB/N_S
    s4=S_ab/N_S 
    
    D= (s1*s4) - (s2*s3)
    
    #representation of each genotype in the next generation accounting for recombination
    s1g =(s1-recom*D)
    s2g =(s2+recom*D)
    s3g =(s3+recom*D)
    s4g =(s4-recom*D)
    
    nextgen=c(s1g,s2g,s3g,s4g)*N_S
    
    dd= 1+k*N #density dependence
    
    # numbers of births of each genotype with recombination 
    S_AB_births = nextgen[1] * b*(((1-c_A)*( 1-c_B)))/dd
    S_Ab_births = nextgen[2] * b*(1-c_A)/dd
    S_aB_births = nextgen[3] * b*(1-c_B)/dd
    S_ab_births = nextgen[4] * b/dd
    
    # calculate change in number of each genotype based on births, deaths, and transmission
    # force of infection
    F_AB=(1 -  (1-(I/N))^(gam*(1-e_A))) * delta * (1-e_B)
    F_Ab=(1 -  (1-(I/N))^(gam*(1-e_A))) * delta           
    F_aB=(1 -  (1-(I/N))^gam)           * delta * (1-e_B)
    F_ab=(1 -  (1-(I/N))^gam)           * delta 
    
    dSAB = S_AB_births - S_AB*(mu + F_AB)     
    dSAb = S_Ab_births - S_Ab*(mu + F_Ab)  
    dSaB = S_aB_births - S_aB*(mu + F_aB) 
    dSab = S_ab_births - S_ab*(mu + F_ab)
    
    dI = S_AB*F_AB + S_Ab*F_Ab + S_aB* F_aB + S_ab*F_ab - mu*I 
    
    return(list(c(dSAB, dSAb, dSaB, dSab, dI)))
  }
  )
}






#EQBM is a root function used to detect equilibrium 
#it shuts off the differential equation solver when 
#the max change across all genotype reaches within 1e-5 of zero
EQBM_ROOT = function(t, y, parms) {
  dy = AR_MODEL(t, y, parms)[[1]] #list of change in all the genotypes 
  max_change = max(abs(dy)) # maximum absolute value of the change
  return(max_change - 1e-5)  # triggers root when this equals 0 
}


# PLOT_SUMM_RECOM is a function for visualizing a model run over time,
# "out" is a data frame (converted from the output of the function ode(), see below )

PLOT_SUMM_RECOM=function(out){
  out$genotype=factor(out$genotype, levels=c("S_AB","S_Ab","S_aB","S_ab","I"))
  
  p1 = ggplot(data=out, aes(x=time, y=number, col=genotype)) + 
    geom_line(lwd=0.8,aes(lty=genotype)) + 
    scale_color_manual(values=c("#9900CC","#FF3399", "#3366FF","gray",  "black"),
                       label=c("AB","Ab","aB","ab","I")) +
    scale_linetype_manual(values=c(1,1,4,4,1),
                          label=c("AB","Ab","aB","ab","I")) + theme_minimal()  +
    ggtitle("a. Genotype number") + ylab("Number")
  
  out_freq = out %>% group_by(time) %>% 
    summarize(N=sum(number), 
              S_AB=number[genotype=="S_AB"] / sum(number[genotype!="I"]), 
              S_Ab=number[genotype=="S_Ab"] / sum(number[genotype!="I"]), 
              S_aB=number[genotype=="S_aB"] / sum(number[genotype!="I"]),
              S_ab=number[genotype=="S_ab"] / sum(number[genotype!="I"])) %>%
    pivot_longer(S_AB:S_ab, names_to = "genotype", values_to = "freq") 
  out_freq$genotype=factor(out_freq$genotype, levels=c("S_AB","S_Ab","S_aB","S_ab","I"))
  
  
  p2 = ggplot(data=out_freq, aes(x=time, y=freq, col=genotype)) + 
    geom_line(lwd=0.8,aes(lty=genotype)) + 
    scale_color_manual(values=c("#9900CC","#FF3399", "#3366FF","gray",  "black"),
                       label=c("AB","Ab","aB","ab","I")) +
    scale_linetype_manual(values=c(1,1,4,4,1),
                          label=c("AB","Ab","aB","ab","I")) + theme_minimal() + ylab("Frequency") + 
    theme(legend.position="none") + ylim(0,1) + ggtitle("b. Genotype frequency")
  
  
  
  out2 = out %>% group_by(time) %>% 
    summarize(N=sum(number), 
              A=(number[genotype=="S_AB"]+number[genotype=="S_Ab"]) / sum(number[genotype!="I"]), 
              B=(number[genotype=="S_AB"]+number[genotype=="S_aB"]) / sum(number[genotype!="I"]), 
              a=(number[genotype=="S_aB"]+number[genotype=="S_ab"]) / sum(number[genotype!="I"]),
              b=(number[genotype=="S_Ab"]+number[genotype=="S_ab"]) / sum(number[genotype!="I"])) %>%
    pivot_longer(A:b, names_to = "allele", values_to = "freq")
  
  
  p3 = ggplot(data=out2, aes(x=time, y=freq, col=allele)) + 
    geom_line(lwd=0.8,aes(lty=allele)) + 
    scale_color_manual(values=c("#FF3399","#FF3399", "#3366FF", "#3366FF")) + 
    scale_linetype_manual(values=c(4,1,4,1)) + theme_minimal() + ylab("Frequency")+ 
    ylim(0,1) + ggtitle("c. Allele frequency")
  
  
  out_D = out %>% group_by(time) %>% 
    summarize(N=sum(number), 
              A=(number[genotype=="S_AB"]+number[genotype=="S_Ab"]) / sum(number[genotype!="I"]), 
              B=(number[genotype=="S_AB"]+number[genotype=="S_aB"]) / sum(number[genotype!="I"]), 
              a=(number[genotype=="S_aB"]+number[genotype=="S_ab"]) / sum(number[genotype!="I"]),
              b=(number[genotype=="S_Ab"]+number[genotype=="S_ab"]) / sum(number[genotype!="I"]),
              D=(number[genotype=="S_AB"]/sum(number[genotype!="I"]) - (A*B)),
              D_corr=D/sqrt(A*B*a*b))
  
  p4 = ggplot(data=out_D, aes(x=time, y=D_corr)) +
    geom_line(col="goldenrod2", lwd=0.8) + theme_bw() + ylab("D'") + ggtitle("d. Linkage Disequilibrium (LD)")
  
  p5=plot_grid(p1,p2,p3,p4, nrow=2)
  return(p5)
  
}


####Example####


#run the model under one set of parameters for 1000 timesteps
times = seq(1:1000)

# set starting allele frequencies, linkage disequilibrium, and population size. 
iniX = GENERATE_STARTING_NUM(p_set= 0.5, r_set= 0.5, D= 0, N_S=1000) 
iniX
yini = c(iniX, 1) # initial value of Y, here it's 1 individual
names(yini)=c("S_AB", "S_Ab", "S_aB", "S_ab", "I") #label names
yini

# set parameters; vary these to explore the model. 
# base values (from Table 1):
# b = 1; recom (R) = 0.01; k = 10^-5; mu (µ) = 0.1; delta (δ) = 0.8
# example values (from Figure S2):
# c_A = 0.5; c_B = 0.65; e_A = 0.9; e_B = 0.85

pars = c(
  b = 1, #baseline birth rate 
  recom = 0.01, #recombination rate (R in manuscript)
  k = 10^-5, #degree density dependence (determines carrying capacity of population)
  mu = 0.1, #background mortality (not due to disease)
  delta = 0.8, #baseline probability of pathogen transmission
  
  c_A = 0.5, #cost of avoidance (allele A)
  c_B = 0.65, #cost of resistance (allele B)
   
  e_A = 0.9, #level of resistance A
  e_B = 0.85 #level of resistance B
)


# run the model and save it as a data frame

out = ode(y = yini, times = seq(1, 10000, by = 1), func = AR_MODEL, parms = pars, rootfunc = EQBM_ROOT) %>%
  as.data.frame()%>% 
  pivot_longer(S_AB:I, names_to = "genotype", values_to = "number")

PLOT_SUMM_RECOM(out) #flip through to see the four panels plotted




#> sessionInfo()
#R version 4.5.1 (2025-06-13)
#Platform: aarch64-apple-darwin20
#Running under: macOS Sequoia 15.7.3

#Matrix products: default
#BLAS:   /System/Library/Frameworks/Accelerate.framework/Versions/A/Frameworks/vecLib.framework/Versions/A/libBLAS.dylib 
#LAPACK: /Library/Frameworks/R.framework/Versions/4.5-arm64/Resources/lib/libRlapack.dylib;  LAPACK version 3.12.1

#locale:
#  [1] en_US.UTF-8/en_US.UTF-8/en_US.UTF-8/C/en_US.UTF-8/en_US.UTF-8

#time zone: America/New_York
#tzcode source: internal

#attached base packages:
#  [1] stats     graphics  grDevices utils     datasets  methods   base     

#other attached packages:
#  [1] deSolve_1.40    cowplot_1.2.0   posterior_1.6.1 rrBLUP_4.6.3    brms_2.23.0     Rcpp_1.1.0      DHARMa_0.4.7    glmmTMB_1.1.13 
#[9] lme4_1.1-37     Matrix_1.7-3    car_3.1-3       carData_3.0-5   lubridate_1.9.4 forcats_1.0.1   stringr_1.5.2   dplyr_1.1.4    
#[17] purrr_1.1.0     readr_2.1.5     tidyr_1.3.1     tibble_3.3.0    ggplot2_4.0.0   tidyverse_2.0.0









