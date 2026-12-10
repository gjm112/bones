# Pb, Ca, Sr, Zn, Fe
# 
# They each have a % and significant difference. I’ll get in contact with the rep at Thermo Fisher who lent us the device for more information on what the percentage is out of to be sure. There was an option for the machine to take readings in PPM as well. If you’d like the documents of the machine output as well I can forward those to you. Just let me know!
#   
#   Sara Brownlee

library(tidyverse)
library(xlsx)
library(energy)
library(proxy)

dat <- read.xlsx("./data/7.20 Scans.xlsx",1)

#Pb, Ca, Sr, Zn, Fe
datclean <- dat %>% filter(Scan.. != "Average") %>%
  select(Bone, Ca.., Fe.., Pb.., Zn.., Mg..) %>% 
  mutate(Mg.. = ifelse(Mg.. == "<LOD",0,Mg..) %>% as.numeric()) %>% 
  group_by(Bone) %>% summarize(Ca = mean(Ca..),
                               Fe = mean(Fe..),
                               Pb = mean(Pb..),
                               Zn = mean(Zn..),
                               Mg = mean(Mg..)) %>% 
  mutate(body_part = case_when(str_detect(Bone, "Tibia") ~ "tibia",
                               str_detect(Bone, "Femur") ~ "femur",
                               str_detect(Bone, "Humerus") ~ "arm",
                               .default = "other")) %>% arrange(body_part)

datclean %>% ggplot(aes(x = Ca)) + geom_histogram()
datclean %>% ggplot(aes(x = Fe)) + geom_histogram()
datclean %>% ggplot(aes(x = Pb)) + geom_histogram()
datclean %>% ggplot(aes(x = Zn)) + geom_histogram()
datclean %>% ggplot(aes(x = Mg)) + geom_histogram()

datclean %>% ggplot(aes(y = Ca, color = body_part)) + geom_boxplot()
datclean %>% ggplot(aes(y = Fe, color = body_part)) + geom_boxplot()
datclean %>% ggplot(aes(y = Pb, color = body_part)) + geom_boxplot()
datclean %>% ggplot(aes(y = Zn, color = body_part)) + geom_boxplot()
datclean %>% ggplot(aes(y = Mg, color = body_part)) + geom_boxplot()

sizes <- datclean %>% group_by(body_part) %>% summarize(n = n()) %>% filter(body_part %in% c("arm","leg")) %>% pull(n)

#Compoute distance matrix
ddd <- datclean %>% filter(body_part %in% c("arm","leg")) %>% select(Ca:Mg) %>% proxy::dist(method = "cosine")
ddd <- datclean %>% filter(body_part %in% c("arm","leg")) %>% select(Ca:Mg) %>% proxy::dist()
#ddd <- datclean %>% select(Ca:S) %>% stats::dist()

res_eqdist <- eqdist.etest(ddd, sizes = sizes, R = 10000, distance = TRUE)
res_eqdist
datclean %>% view()

#Let's do tests on individual elements.  
wilcox.test(Fe ~ body_part, data = datclean %>% 
  filter(body_part %in% c("arm","leg"))) 

wilcox.test(Mg ~ body_part, data = datclean %>% 
              filter(body_part %in% c("arm","leg"))) 

wilcox.test(Ca ~ body_part, data = datclean %>% 
              filter(body_part %in% c("arm","leg"))) 

wilcox.test(Zn ~ body_part, data = datclean %>% 
              filter(body_part %in% c("arm","leg"))) 
  
wilcox.test(Pb ~ body_part, data = datclean %>% 
              filter(body_part %in% c("arm","leg"))) 


#Can we do mixed effects modeling? 

