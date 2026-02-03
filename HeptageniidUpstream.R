#Packages ####
setwd("C:/Users/Sam/OneDrive/Upstream")
library(readxl)
library(dplyr)
library(ggplot2)
library(glmmTMB)
library(ggeffects)
library(tidyverse)
library(nnet)
library(brms)

# One individual per channel ####

# Read each sheet into its own object
exp3 <- read_excel("upstream.xlsx", sheet = "ExperimentThree")
exp4 <- read_excel("upstream.xlsx", sheet = "ExperimentFour")
exp5 <- read_excel("upstream.xlsx", sheet = "ExperimentFive")
exp6 <- read_excel("upstream.xlsx", sheet = "ExperimentSix")

exp3id <- read_excel("upstream.xlsx", sheet = "ExperimentThreeID")
exp4id <- read_excel("upstream.xlsx", sheet = "ExperimentFourID")
exp5id <- read_excel("upstream.xlsx", sheet = "ExperimentFiveID")
exp6id <- read_excel("upstream.xlsx", sheet = "ExperimentSixID")

# Combine the datasets
combined_data <- rbind(exp3, exp4, exp5, exp6)

# Combine the datasets
combined_data_id <- rbind(exp3id, exp4id, exp5id, exp6id)


# Filter for rows where Observation == "final"
data <- filter(combined_data, Observation == "final")

#cause I can't spell
data <- data %>%
  mutate(Taxa.y = if_else(Taxa.y == "Stenocron", "Stenacron", Taxa.y))

data$Speed.mph <- ((data$Position-1) * (data$Factor*0.01))/(data$Triallength)
data$Speed.cpm <- ((data$Position-1) * data$Factor)/(data$Triallength*60)

data <- data %>% mutate(Channel = case_when(`Channel Type` == "C" ~ "Concrete",
                                            `Channel Type` == "S" ~ "Sand"))

data <- data %>% mutate(Move = case_when(Position < 2 ~ "Did not move",
                                         Position >= 17 & Channel=="Sand" ~ "Completed",
                                   Position > 1 & Position < 43 ~ "Moved",
                                 Position > 43 ~ "Completed"))

data <- left_join(data, combined_data_id, by="UID", keep = FALSE)


chi.data <- data

move_vectors <- split(chi.data$Move, interaction(chi.data$Channel, chi.data$Taxa.y))


# Initialize a list to store chi-square results
chi_results <- list()

# Get all pairwise combinations of the vector names
combinations <- combn(names(move_vectors), 2, simplify = FALSE)

# Loop through each combination and run chi-square test
chi_results <- list()
fish_results <- list()
combinations <- combn(names(move_vectors), 2, simplify = FALSE)

for (pair in combinations) {
  group1 <- move_vectors[[pair[1]]]
  group2 <- move_vectors[[pair[2]]]
  
  # Create data frame with labels
  df <- data.frame(
    Move = c(group1, group2),
    Group = factor(rep(pair, times = c(length(group1), length(group2))))
  )
  
  # Create contingency table
  tab <- table(df$Move, df$Group)
  
  # Run fisher test
  test <- tryCatch(fisher.test(tab), error = function(e) NA)
  
  fish_results[[paste(pair, collapse = "_vs_")]] <- data.frame(Test = "Fisher",
                                                               Group1=pair[1],
                                                               Group2=pair[2],
                                                               Stat = NA,
                                                               P=test$p.value)
  
  # Run chi square test
  test2 <- tryCatch(chisq.test(tab), error = function(e) NA)
  
  chi_results[[paste(pair, collapse = "_vs_")]] <- data.frame(Test = "Chi Square",
                                                              Group1=pair[1],
                                                              Group2=pair[2],
                                                              Stat =test2$statistic,
                                                              P=test2$p.value)
}

fish <- do.call(rbind, fish_results)
chi <- do.call(rbind, chi_results)

all.prop.stats <- rbind(fish,chi)
View(all.prop.stats)

#merge data with ids
#data <- left_join(data, combined_data_id, by="UID", keep = FALSE)


#plot
data <- data %>% mutate(Channel = case_when(`Channel Type.x` == "C" ~ "Concrete",
                                            `Channel Type.x` == "S" ~ "Sand"))
data <- data %>% filter(is.na(Taxa.y) != TRUE) %>%
  filter(is.na(Move) != TRUE)




#Move proportion plot 
data$Move <- factor(data$Move, levels=rev(c("Did not move",
                                            "Moved",
                                            "Completed")))
ggplot(data, aes(x="", 
                 fill=Move))+
geom_bar(position = "fill",color="black", na.rm = TRUE) +
  facet_grid(Channel~Taxa.y)+
  scale_y_continuous(labels = scales::percent) + 
  labs(fill="", x="",y="Proportion of nymphs")+
  theme_classic()+
  scale_fill_brewer(palette = "Blues")+
  
    theme(text = element_text(size=24),
          axis.text.x = element_text(hjust=1,angle=45, size=18),
          axis.text.y = element_text(size=18))



#Move proportion model ####
data$Move <- factor(data$Move, levels=c("Did not move",
                                            "Moved",
                                            "Completed"))
multi.model <- multinom(Move~1+Channel+Source,data=data)
multi.model.null <- multinom(Move~1,data=data)

priors <- c(
  # # Intercepts for all groups
  # prior(normal(0, 2), class = "Intercept", dpar = "muCompleted"),
  # prior(normal(0, 2), class = "Intercept", dpar = "muDidnotmove"),
  # prior(normal(0, 2), class = "Intercept", dpar = "muMoved"),
  # 
  # Coefficients for all groups
  prior(normal(0, 2), class = "b", dpar = "muCompleted"),
  prior(normal(0, 2), class = "b", dpar = "muDidnotmove"),
  prior(normal(0, 2), class = "b", dpar = "muMoved")
)

bayes.model <- brms::brm(Move~1+Channel*Source,data=data, 
                         prior = priors,
                         family = brms::categorical(refcat = NA),
                         iter = 5000,
                         control = list(max_treedepth = 100) )

summary(bayes.model)
summary(multi.model.null)

odds.ratios <- exp(coef(multi.model))

lower <- exp(coef(multi.model) - 1.96 * summary(multi.model)$standard.errors)
upper <- exp(coef(multi.model) + 1.96 * summary(multi.model)$standard.errors)

z <- summary(multi.model)$coefficients/summary(multi.model)$standard.errors

p <- (1 - pnorm(abs(z), 0, 1)) * 2
odds.ratios
p





#plot
ggplot(data, aes(x=`Channel Type.x`,y=Speed.mph,shape=`Channel Type.x`, color=Source))+
  geom_jitter()+
  geom_vline(xintercept = 1.5,color="gray50",linetype="dashed")+
  facet_wrap(~Source)+
  labs(y="Upstream movement (meters per hour)")+
  theme_classic()+theme(legend.position = "none")


#plot model ####

epsilon <- 1e-5

data$Speed.mph <- ifelse(data$Speed.mph == 0, epsilon, data$Speed.mph)

data$Eggs <- factor(data$Eggs, levels=c("No","Little","Lots"))
model <- glmmTMB(Speed.mph~1+Taxa.y+`Channel Type.x`+(1|Trial.x),
              #   ziformula = ~1+Taxa.y+(1|Trial.x),
                 control=glmmTMBControl(optimizer=optim,
                                        optCtrl=list(maxit=10000),
                                        optArgs=list(method="BFGS")),
                 family=Gamma(link="log"),data=data, na.action = "na.omit")



#AIC(model2) # AIC = -1738


predicted <- as.data.frame(ggpredict(model,
                                     type="random", 
                                     terms=c("Channel Type.x","Taxa.y","Trial.x")))
predicted <- predicted %>%
          rename(
            `Channel Type.x` = x,
              Speed.mph = predicted,
              LowerCI = conf.low,
              UpperCI = conf.high,
              Taxa.y = group,
              Trial.x = facet)
                        
data <- data %>% filter(is.na(Taxa.y) != TRUE)
data <- data %>% mutate(Channel = case_when(`Channel Type.x` == "C" ~ "Concrete",
                                            `Channel Type.x` == "S" ~ "Sand"))

predicted <- predicted %>% mutate(Channel = case_when(`Channel Type.x` == "C" ~ "Concrete",
                                            `Channel Type.x` == "S" ~ "Sand"))


ggplot(data, aes(x=Channel,y=Speed.mph, color=Source))+
  geom_jitter(size=3,alpha=0.5)+
  geom_vline(xintercept = 1.5,color="gray50",linetype="dashed")+
  geom_line(data=predicted, aes(x=Channel,y=Speed.mph, group=Trial.x),
            color="black", linewidth=1)+
  facet_wrap(~Taxa.y)+
  labs(y="Upstream movement (meters per hour)", x="")+
  theme_classic()+
  theme(text=element_text(size=14), axis.text.x = element_text(angle = 45, hjust=1))

ggplot(data, aes(x=Taxa.y,y=Speed.mph,color=Source))+
  geom_jitter(size=2.5,alpha=0.8)+
  geom_vline(xintercept = 1.5, color="gray50", linetype="dashed") +
  #geom_vline(xintercept = 2.5,color="gray50",linetype="dashed")+
  geom_line(data=predicted, aes(x=Taxa.y,y=Speed.mph, group=Trial.x),
            color="black",linewidth=1.5)+
  facet_wrap(~Channel) +
  labs(y="Upstream movement (meters/hour)",x="", color="") +
  theme_classic() +
  theme( text = element_text(size=24),
        axis.text.x = element_text(hjust=1,angle=45, size=18),
        axis.text.y = element_text(size=18))


#violin
data <- data %>% mutate(Taxa.y = factor(Taxa.y,levels = c("Stenonema","Stenacron")))
data <- data %>% mutate(Channel = case_when(`Channel Type.x` == "C" ~ "Concrete",
                                            `Channel Type.x` == "S" ~ "Sand"))


ggplot(data, aes(x=Taxa.y,y=Speed.mph))+
  geom_violin(color = "black", adjust = 15,width=1.5,fill="white",
              position = position_dodge(width = 5)) +
  geom_jitter(aes(fill = Source,shape=Source),position = position_jitterdodge(jitter.width = 0.2,dodge.width = 0.1),
              size = 4, alpha = 1,color="black") +
  # geom_vline(xintercept = 1.5,color="gray50",linetype="dashed")+
  # geom_line(data=predicted, aes(x=Channel,y=Speed.mph, group=Trial.x),
  #           color="black", linewidth=1)+
  geom_line(data=predicted, aes(x=Taxa.y,y=Speed.mph, group=Trial.x),
            color="black",linewidth=1.2)+
  
  facet_grid(~Channel)+
  scale_shape_manual(values = c(21, 22, 24)) +
  labs(y="Upstream movement (meters per hour)", x="",shape="",fill="")+
  theme_classic()+theme(text = element_text(size=20),
                        axis.text.x = element_text(hjust=1,angle=45, size=18),
                        axis.text.y = element_text(size=18))

ggplot(data, aes(x=Taxa.y,y=Speed.mph,color=Source))+
  geom_jitter(size=2.5,alpha=0.6)+
  geom_vline(xintercept = 1.5, color="gray50", linetype="dashed") +
  #geom_vline(xintercept = 2.5,color="gray50",linetype="dashed")+
  geom_line(data=predicted, aes(x=Taxa.y,y=Speed.mph, group=Trial.x),
            color="black",linewidth=0.75)+
  facet_wrap(~Channel) +
  labs(y="Upstream movement (meters/hour)",x="", color="") +
  theme_classic() +
  theme( text = element_text(size=22),
         axis.text.x = element_text(hjust=1,angle=45, size=18),
         axis.text.y = element_text(size=18))

summary(model)

model.df <- ggpredict(model)


#for model2

data$ChannelType <- data$`Channel Type.x`
model2 <- glmmTMB(Speed.mph~1+Size+
                    Stomach+ Eggs+ChannelType+Taxa.y+Parasite+
                    (1|Trial.x),
                  #   ziformula = ~1+Taxa.y+(1|Trial.x),
                  control=glmmTMBControl(optimizer=optim,
                                         optCtrl=list(maxit=10000),
                                         optArgs=list(method="BFGS")),
                  family=Gamma(link="log"),data=data, na.action = "na.omit")

predicted <- as.data.frame(ggpredict(model2,
                                     type="random", 
                                     terms=c("ChannelType","Taxa.y","Trial.x", "Size")))
predicted <- predicted %>%
  rename(
    ChannelType = x,
    Speed.mph = predicted,
    LowerCI = conf.low,
    UpperCI = conf.high,
    Taxa.y = group,
    Trial.x = facet,
    Size = panel)

data <- data %>% filter(is.na(Taxa.y) != TRUE)
data <- data %>% mutate(Channel = case_when(ChannelType == "C" ~ "Concrete",
                                            ChannelType == "S" ~ "Sand"))

predicted <- predicted %>% mutate(Channel = case_when(ChannelType == "C" ~ "Concrete",
                                                      ChannelType == "S" ~ "Sand"))

pred_trial <- predicted %>%
  group_by(Channel, Trial.x, Size) %>%   # average over taxa
  summarise(
    Speed.mph = mean(Speed.mph),
    # optional: average CIs too, if you want ribbons later
    LowerCI   = mean(LowerCI),
    UpperCI   = mean(UpperCI),
    .groups = "drop"
  )


ggplot(data, aes(x=Size,y=Speed.mph))+
  geom_violin(color = "black", adjust = 15,width=1.5,fill="white",
              position = position_dodge(width = 5)) +
  geom_jitter(aes(fill = Source,shape=Source),position = position_jitterdodge(jitter.width = 0.2,dodge.width = 0.1),
              size = 4, alpha = 1,color="black") +
  # geom_vline(xintercept = 1.5,color="gray50",linetype="dashed")+
  # geom_line(data=predicted, aes(x=Channel,y=Speed.mph, group=Trial.x),
  #           color="black", linewidth=1)+
  geom_line(data = pred_trial,
            aes(x = Size, y = Speed.mph, group = Trial.x),
            color = "black", linewidth = 1.2) +
  
  facet_grid(~Channel)+
  scale_shape_manual(values = c(21, 22, 24)) +
  labs(y="Upstream movement (meters per hour)", x="",shape="",fill="")+
  theme_classic()+theme(text = element_text(size=20),
                        axis.text.x = element_text(hjust=1,angle=45, size=18),
                        axis.text.y = element_text(size=18))






for (x in unique(data$Source)) {
  df <- dred %>% filter(Source == x)
  print(x)
  print(mean(df$Speed.mph > 0.1))
  print(nrow(filter(df,df$Speed.mph > 0.1)))
  print(nrow(df))
}


# Flow rate #####
flow <- read_excel("upstream.xlsx", sheet = "flowsum")

flowlong <- pivot_longer(data=flow, 
                       cols=c("0-40cm",	"40-80cm",	"80-120cm",	"120-160cm"),
                       names_to="Section",values_to="Flow")


data2 <- data %>%
  mutate(Section = case_when(
    `Channel Type.y` == "C" & Position > 40 ~ ">160cm",
    `Channel Type.y` == "C" & Position > 30 & Position <= 40 ~ "120-160cm",
    `Channel Type.y` == "C" & Position > 20 & Position <= 30 ~ "80-120cm",
    `Channel Type.y` == "C" & Position > 10 & Position <= 20 ~ "40-80cm",
    `Channel Type.y` == "C" & Position >= 0 & Position <= 10 ~ "0-40cm",
    
    `Channel Type.y` == "S" & Position > 16 ~ ">160cm",
    `Channel Type.y` == "S" & Position > 12 & Position <= 16 ~ "120-160cm",
    `Channel Type.y` == "S" & Position > 8 & Position <= 12 ~ "80-120cm",
    `Channel Type.y` == "S" & Position > 4 & Position <= 8 ~ "40-80cm",
    `Channel Type.y` == "S" & Position >= 0 & Position <= 4 ~ "0-40cm",
    
    TRUE ~ NA_character_
  )) %>% filter(is.na(Section) != TRUE)



flowlong$Section <- factor(flowlong$Section, 
                           levels = c("0-40cm","40-80cm","80-120cm","120-160cm",">160cm"))

flowlong$Flow <- flowlong$Flow*0.4 

flowlong$Chann
  
ggplot(data=flowlong)+
  geom_tile(aes(x=`Channel ID`,y=Section,fill = Flow),color='black')+
  # geom_segment(aes(x=0.5, y=5.5, xend=0.5, yend=0.5),
  #              arrow=arrow(length=unit(0.3, "cm")),
  #              color="blue", size=1) +
  geom_jitter(data=data2,aes(x=ChannelID,y=Section, shape=Source))+
  #facet_wrap(~`Channel Type.x`)+
  scale_fill_gradient(low="gray90", high="darkblue") +
 theme_classic()


#Experiment 2 ####
exp2 <- read_excel("upstream.xlsx", sheet = "ExperimentTwo")
ids <- read_excel("upstream.xlsx", sheet = "ExTwoID")

data <- exp2 %>% pivot_longer(cols = c("Position 1", "Position 2","Position 3", "Position 4", "Position 5"),
                              names_to = "Individual", values_to = "Position")
data$Speed.mph <- ((data$Position-1) * (data$Factor*0.01))/(data$Triallength)
data$Location <- data$Position*data$Factor

data$Observation <- factor(data$Observation, levels=c("initial","final"))
data <- data %>% filter(is.na(Observation) != TRUE)
data <- data %>% mutate(Channel = case_when(`Channel Type` == "C" ~ "Concrete",
                                            `Channel Type` == "S" ~ "Sand"))

#Some basic stats 
  
data <- data %>% mutate(topbottom = case_when(Location <= 10 ~ "Bottom",
                                         Location > 10 & Location < 60 ~ "Downstream",
                                         Location >= 60 & Location <= 90 ~ "Midstream",
                                         Location > 90 & Location < 160 ~ "Upstream",
                                         Location >= 160 ~ "Top")) %>%
  mutate(topbottom = factor(topbottom,
                            levels = rev(c("Bottom", "Downstream", "Midstream", "Upstream", "Top")))) %>%
  mutate(Trial = case_when(Trial == 3 ~ "308-324 min",
                           Trial == 2 ~ "367-379 min",
                           Trial == 4 ~ "754-783 min")) %>%
  mutate(Move = case_when(Position < 2 ~ "Top",
                          Position >= 17 & Channel=="Sand" ~ "Bottom",
                          Position > 1 & Position < 43 ~ "Middle",
                          Position > 43 ~ "Top"))



table(na.omit(data[,c("Observation")]))


#Proportion groups plot
ggplot(data %>% filter(!is.na(topbottom)), aes(x = Observation,
                 fill = topbottom)) +
  geom_bar(position = "fill",color="black", na.rm = TRUE) +
  facet_wrap( ~ ChannelID, nrow=2) + 
  theme_classic()+labs(x="", y="Proportion of nymphs", fill="")+
  scale_y_continuous(labels = scales::percent) + 
  scale_fill_brewer(palette = "Blues" , direction = 1)+
  theme( text = element_text(size=24),
         axis.text.x = element_text(hjust=1,angle=45, size=18),
         axis.text.y = element_text(size=18))


#Proportion groups plot 2
ggplot(data %>% filter(!is.na(Move)), aes(x = Observation,
                                               fill = Move)) +
  geom_bar(position = "fill",color="black", na.rm = TRUE) +
  facet_grid(Channel ~ Trial) + 
  theme_classic()+labs(x="", y="Proportion of nymphs", fill="")+
  scale_y_continuous(labels = scales::percent) + 
  scale_fill_brewer(palette = "Blues" , direction = 1)+
  theme( text = element_text(size=24),
         axis.text.x = element_text(hjust=1,angle=45, size=18),
         axis.text.y = element_text(size=18))

ggplot(data, aes(x = Location, 
                 fill = Observation)) +
  geom_density(color="black", alpha=0.5) +
  facet_wrap(~Channel) +
  theme_classic()+labs(x="")+
  theme(text = element_text(size=24),
        axis.text.x = element_text(hjust=1,angle=45, size=18),
        axis.text.y = element_text(size=18))


#Get the absolute deviations
data <- data %>%
  group_by(Observation, Channel, Trial) %>%
  mutate(
    group_mean = mean(Location, na.rm = TRUE),
    abs_dev = abs(Location - 85)
  ) %>%
  ungroup()

#stats initial --> final: location
data$Trial <- as.factor(data$Trial)
location.gamma <- glmmTMB(Location~1+Observation+(1 | Channel:Trial),
                         ziformula = ~0,
                         control=glmmTMBControl(optimizer=optim,
                                                optCtrl=list(maxit=10000),
                                                optArgs=list(method="BFGS")),
                         family=Gamma(link="log"),data=data, na.action = "na.omit")

location.null <- glmmTMB(Location~1+(1 | Channel:Trial),
                          ziformula = ~0,
                          control=glmmTMBControl(optimizer=optim,
                                                 optCtrl=list(maxit=10000),
                                                 optArgs=list(method="BFGS")),
                          family=Gamma(link="log"),data=data, na.action = "na.omit")

AIC(location.gamma,location.null)

summary(location.gamma)

#model it
loc.predicted <- as.data.frame(ggpredict(location.gamma,
                                     type="random",
                                     terms=c("Observation","Channel","Trial")))
loc.predicted <- loc.predicted %>%
  rename(
    Observation = x,
    Location = predicted,
    LowerCI = conf.low,
    UpperCI = conf.high,
    Channel = group,
    Trial = facet)

loc.predicted$cilow <- loc.predicted$Location - (1.96*loc.predicted$std.error)
loc.predicted$cihigh <- loc.predicted$Location + (1.96*loc.predicted$std.error)
#plot initial --> final: location
ggplot(data, aes(x = Observation, 
                 y = Location, 
                 shape = Channel,
                 color = as.factor(Trial))) +
  geom_violin(aes(group = interaction(Observation, Trial), 
                  fill = as.factor(Observation)), 
              color = "black", adjust = 4,width=1,
              position = position_dodge(width = 0.9)) +
  geom_jitter(aes(group = interaction(Observation, Trial)), 
              position = position_jitterdodge(jitter.width = 0.2, dodge.width = 0.9),
              size = 1.5, alpha = 0.7,color="black") +
  # geom_ribbon(data=loc.predicted,aes(x = Observation,
  #                                    ymin = cilow,
  #                                    ymax = cihigh,
  #                                    group = Trial),
  #             color="gray",alpha=0.3) +
  geom_line(data=loc.predicted,aes(x = Observation,
                                     y = Location,
                                     group = Trial),
            color="black", linewidth=1.5) +
  facet_grid(Channel~Trial) +
  labs(x="",y="Location in channel (in cm)")+
  scale_fill_manual(values = c("forestgreen","red3"))+
  theme_classic()+
  theme(legend.position = "none", text = element_text(size=24),
        axis.text.x = element_text(hjust=1,angle=45, size=18),
        axis.text.y = element_text(size=18))

#stats initial --> final: deviations
data$Trial <- as.factor(data$Trial)
dev.gamma <- glmmTMB(abs_dev~1+Observation+(1 | Channel:Trial),
                          ziformula = ~0,
                          control=glmmTMBControl(optimizer=optim,
                                                 optCtrl=list(maxit=10000),
                                                 optArgs=list(method="BFGS")),
                          family=Gamma(link = "log"),data=data, na.action = "na.omit")

dev.null <- glmmTMB(abs_dev~1+(1 | Channel:Trial),
                         ziformula = ~0,
                         control=glmmTMBControl(optimizer=optim,
                                                optCtrl=list(maxit=10000),
                                                optArgs=list(method="BFGS")),
                         family=Gamma(link="log"),data=data, na.action = "na.omit")

AIC(dev.gamma,dev.null)

summary(dev.gamma)

dev.predicted <- as.data.frame(ggpredict(dev.gamma,
                                         type="random",
                                         terms=c("Observation","Channel","Trial")))
dev.predicted <- dev.predicted %>%
  rename(
    Observation = x,
    abs_dev = predicted,
    LowerCI = conf.low,
    UpperCI = conf.high,
    Channel = group,
    Trial = facet)

#plot initial --> final deviations
ggplot(data, aes(x = Observation, 
                 y = abs_dev, 
                 shape = Channel,
                 color = as.factor(Trial))) +
  geom_violin(aes(group = interaction(Observation, Trial), 
                  fill = as.factor(Observation)), 
              color = "black", adjust = 4,width=1,
              position = position_dodge(width = 0.9)) +
  geom_jitter(aes(group = interaction(Observation, Trial)), 
              position = position_jitterdodge(jitter.width = 0.2, dodge.width = 0.9),
              size = 1.5, alpha = 0.7,color="black") +
  # geom_ribbon(data=dev.predicted,aes(x = Observation,
  #                                    ymin = LowerCI,
  #                                    ymax = UpperCI,
  #                                    group = Trial),
  #             color="gray",alpha=0.3) +
  geom_line(data=dev.predicted,aes(x = Observation,
                                   y = abs_dev,
                                   group = Trial),
            color="black", linewidth=1.5) +
  
  facet_grid(Channel~Trial) +
  labs(x="",y="Absolute deviation from center")+
  scale_fill_manual(values = c("forestgreen","red3"))+
  theme_classic()+
  theme(legend.position = "none", text = element_text(size=24),
        axis.text.x = element_text(hjust=1,angle=45, size=18),
        axis.text.y = element_text(size=18))


# histogram
ggplot(data, aes(x = Location,
                 fill = Observation)) +
  geom_histogram(color="black") +
  facet_grid(Trial~ChannelID) + 
  theme_classic()+labs(x="Location (in cm)",fill="",y="Number of nymphs")+
  scale_fill_manual(values = c("forestgreen","red3"))+
  coord_flip() +
  theme(text = element_text(size=24),
        axis.text.x = element_text(hjust=1,angle=45, size=18),
        axis.text.y = element_text(size=18))

ggplot(data, aes(x = Location, 
                 fill = Observation)) +
  geom_density(color="black", alpha=0.5) +
  facet_wrap(~Channel) +
  theme_classic()+labs(x="")+
  theme(text = element_text(size=24),
        axis.text.x = element_text(hjust=1,angle=45, size=18),
        axis.text.y = element_text(size=18))




#Experiment 2, but Bayesian ####
# Install and load necessary packages
#install.packages("brms")

library(brms)
library(tidyverse)

exp2 <- read_excel("upstream.xlsx", sheet = "ExperimentTwo")
ids <- read_excel("upstream.xlsx", sheet = "ExTwoID")

data <- exp2 %>% pivot_longer(cols = c("Position 1", "Position 2","Position 3", "Position 4", "Position 5"),
                              names_to = "Individual", values_to = "Position")
data$Speed.mph <- ((data$Position-1) * (data$Factor*0.01))/(data$Triallength)
data$Location <- data$Position*data$Factor

data$Observation <- factor(data$Observation, levels=c("initial","final"))
data <- data %>% filter(is.na(Observation) != TRUE)
data <- data %>% mutate(Channel = case_when(`Channel Type` == "C" ~ "Concrete",
                                            `Channel Type` == "S" ~ "Sand"))

#Some basic stats 

data <- data %>% mutate(topbottom = case_when(Location <= 10 ~ "Bottom",
                                              Location > 10 & Location < 60 ~ "Downstream",
                                              Location >= 60 & Location <= 90 ~ "Midstream",
                                              Location > 90 & Location < 160 ~ "Upstream",
                                              Location >= 160 ~ "Top")) %>%
  mutate(topbottom = factor(topbottom,
                            levels = rev(c("Bottom", "Downstream", "Midstream", "Upstream", "Top")))) %>%
  mutate(Trial = case_when(Trial == 3 ~ "308-324 min",
                           Trial == 2 ~ "367-379 min",
                           Trial == 4 ~ "754-783 min")) %>%
  mutate(Move = case_when(Position < 2 ~ "Top",
                          Position >= 17 & Channel=="Sand" ~ "Bottom",
                          Position > 1 & Position < 43 ~ "Middle",
                          Position > 43 ~ "Top"))


?facet_wrap


# Ensure variables are factors
data <- data %>%
  mutate(
    Trial = factor(Trial),
    ChannelID = factor(ChannelID),
    Observation = factor(Observation)
  )

# Split into Initial and Final datasets
data_initial <- filter(data, Observation == "initial")
data_final   <- filter(data, Observation == "final")

# ----- Define mixture families 
mix_bi   <- mixture(gaussian(), gaussian())
mix_skew <- mixture(skew_normal(), skew_normal())

# ----- Fit models for INITIAL 

# Unimodal
fit_uni_initial <- brm(
  Location ~ 1 + (1 | Trial/ChannelID),
  data = data_initial,
  family = gaussian(),
  prior = c(
    set_prior("normal(90, 30)", class = "Intercept"),
    set_prior("student_t(3, 0, 20)", class = "sigma")
  )
)

pairs(fit_uni_initial)

# Bimodal
fit_bi_initial <- brm(
  Location ~ 1 + (1 | Trial/ChannelID),
  data = data_initial,
  family = mix_bi,
  prior = c(
    set_prior("normal(60, 30)", class = "Intercept", dpar = "mu1"),
    set_prior("normal(120, 30)", class = "Intercept", dpar = "mu2"),
    set_prior("student_t(3, 0, 20)", class = "sigma1"),
    set_prior("student_t(3, 0, 20)", class = "sigma2"),
    set_prior("dirichlet(1)", class = "theta")
  ),
  control = list(adapt_delta = 0.95)
)

# Skewed bimodal
fit_skew_initial <- brm(
  Location ~ 1 + (1 | Trial/ChannelID),
  data = data_initial,
  family = mix_skew,
  prior = c(
    set_prior("normal(60, 30)", class = "mu1"),
    set_prior("normal(120, 30)", class = "mu2"),
    set_prior("student_t(3, 0, 20)", class = "sigma1"),
    set_prior("student_t(3, 0, 20)", class = "sigma2"),
    set_prior("normal(-5, 2)", class = "alpha1"),
    set_prior("normal(5, 2)", class = "alpha2"),
    set_prior("beta(2, 2)", class = "theta1")
  ),
  control = list(adapt_delta = 0.99)
)

# ----- Fit models for FINAL 

# Unimodal
fit_uni_final <- brm(
  Location ~ 1 + (1 | Trial/ChannelID),
  data = data_final,
  family = gaussian(),
  prior = c(
    set_prior("normal(90, 30)", class = "Intercept"),
    set_prior("student_t(3, 0, 20)", class = "sigma")
  )
)

# Bimodal
fit_bi_final <- brm(
  Location ~ 1 + (1 | Trial/ChannelID),
  data = data_final,
  family = mix_bi,
  prior = c(
    set_prior("normal(60, 30)", class = "mu1"),
    set_prior("normal(120, 30)", class = "mu2"),
    set_prior("student_t(3, 0, 20)", class = "sigma1"),
    set_prior("student_t(3, 0, 20)", class = "sigma2"),
    set_prior("beta(2, 2)", class = "theta1")
  ),
  control = list(adapt_delta = 0.95)
)

# Skewed bimodal
fit_skew_final <- brm(
  Location ~ 1 + (1 | Trial/ChannelID),
  data = data_final,
  family = mix_skew,
  prior = c(
    set_prior("normal(60, 30)", class = "mu1"),
    set_prior("normal(120, 30)", class = "mu2"),
    set_prior("student_t(3, 0, 20)", class = "sigma1"),
    set_prior("student_t(3, 0, 20)", class = "sigma2"),
    set_prior("normal(-5, 2)", class = "alpha1"),
    set_prior("normal(5, 2)", class = "alpha2"),
    set_prior("beta(2, 2)", class = "theta1")
  ),
  control = list(adapt_delta = 0.99)
)

# ----- Model comparison via LOO 

# Initial
loo_compare(
  loo(fit_uni_initial, moment_match = TRUE),
  loo(fit_bi_initial, moment_match = TRUE)),
  loo(fit_skew_initial)
)

# Final
loo_compare(
  loo(fit_uni_final),
  loo(fit_bi_final),
  loo(fit_skew_final)
)

# ----- Posterior predictive checks 
pp_check(fit_uni_initial)
pp_check(fit_bi_initial)
pp_check(fit_skew_initial)

pp_check(fit_uni_final)
pp_check(fit_bi_final)
pp_check(fit_skew_final)

#dredge ####
dred <- na.omit(data[,c("Speed.mph","Source", "Channel Type.x", "Experiment", "Parasite", 
                        "Size", "Eggs", "Stomach", "Taxa.y", "Trial.x")])
dred$Source <- factor(dred$Source)
dred <- dred %>% filter(is.na(Speed.mph) != TRUE)
dred$Trial <- as.factor(dred$Trial.x)
dred.nz <- dred %>% filter(Speed.mph > 0 & is.na(Speed.mph) != TRUE)
model <- glmmTMB(Speed.mph~1+Source*`Channel Type.x`*Taxa.y+
                   Eggs+(1|Trial),ziformula = ~.,
                 control=glmmTMBControl(optimizer=optim,
                                        optCtrl=list(maxit=10000),
                                        optArgs=list(method="BFGS")),
                 family=ziGamma,data=dred, na.action = "na.fail")


dred.output <-MuMIn::dredge(model, m.max = 4)

dred.output

View(dred.output)

