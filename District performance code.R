library (tidyverse)
library(olsrr)
library(ggplot2)
library(ggfortify)
imd2025 = read_csv('imd2025_individual.csv')
colnames(imd2025)
#[1] "LAD24CD"    "LAD24NM"   
#[3] "Overall"    "Rank"      
#[5] "Income"     "Employment"
#[7] "Education"  "Health"    
#[9] "Crime"      "Barriers"  
#[11] "Living"     "Region"  

model = lm(Overall~Employment+Living, data=imd2025)
summary(model)
autoplot(model, data=imd2025)
ols_step_best_subset(model, MAX=2)

autoplot(model1, data = imd2025, colour = "Region", label = TRUE, label.size = 3) +
  ggplot2::labs(title = "Model #1 diagnostics: Overall ~ Employment + Living")




imd2025 = read_csv('imd2025_individual.csv')
model2 = lm(Overall~Income + Employment + Education+ Health + Crime+ Barriers+ Living, data=imd2025)
summary(model2)
ols_step_best_subset(model2)
autoplot(model2)

library (tidyverse)
library(olsrr)
imd2025 = read_csv('imd2025_individual.csv')
imd_london = imd2025 %>% 
  filter(Region == "London")
model_london = lm( Overall~Income+Crime+Health+Employment+Living+Barriers+Education, data=imd_london)
summary(model_london)
ols_step_best_subset(model_london)

autoplot(model2, data = imd2025) +
  geom_text(aes(label = Rank))
            


library (tidyverse)
library(olsrr)
imd2025 = read_csv('imd2025_individual.csv')
imd_NotLondon = imd2025 %>% 
  filter(Region == "Not London")
model_NotLondon = lm(Overall~Income+Crime+Health+Employment+Living+Barriers+Education, data=imd_london)
summary(model_NotLondon)
ols_step_best_subset(model_NotLondon)

autoplot(model2, data = imd2025, label = TRUE, label.size = 3)
label.id = df$Rank
 