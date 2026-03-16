install.packages("dae")
library(dae)

install.packages("pwr")
library(pwr)

library(tidyverse)


#using no reps for p analysis. This is necessasary as I will most likely do anova,
#therefore using an F distribution:

 no.reps(df.num = 1, delta = 10, sigma = 5, power = 0.8)


 
##I might use a t-test to compare the means of diet diversity between two pops or 
##two spp, Would have to work out which kind of diversity metric to use. 
##higher end of the values that lyle gave me for comparing species, lower for pops 
##and probably lowest is comparing seasonality. 
##probably not using a t test though and therefore no.reps above is most likely a better 
##function to use. however when there are only 2 levels anova is same as t test

  #using the pwr.t.test 
 power.t.test(delta=0.8, sd=8, power=0.8, sig.level=0.05)
 
 
###trying power analysis with the range of values 
 
 #setting the paramter ranges- sigma and delta

 delta_vals <- seq(0.15, 3.0, by = 0.1)       
 sigma_vals <- seq(0.6, 8, by = 0.2)        
 power <- 0.8                          
 alpha <- 0.05
 dfnum<- 1
 
 #creating the grid of all possible values
 
 param_grid <- expand.grid(delta = delta_vals,
                           sigma = sigma_vals,
                           power = power,
                           df= dfnum)
 
 
 
 # calculating the sample size and putting this into to param_grid 
 
 param_grid <- param_grid %>%
   mutate(
     N = pmap_dbl(
       list(df, delta, sigma, power),
       # unlist() converts the list to a simple vector so we can grab the number
       #no.reps reports a list, so unlist and [1] makes sure to just extract first value- N
       ~ unlist(no.reps(df.num = ..1, delta = ..2, sigma = ..3, power = ..4))[1]
     )
   ) 
 


 #plotting these with a power curve. A lot of big replicate values were generated 
 #so i focus on the smaller values by setting the upper limit of samples to 20, since this
 #is probably the most samples i could have 
 
 ggplot(param_grid, aes(x = delta, y = N, color = as.factor(sigma))) +
   geom_line(aes(group = sigma), alpha = 0.5) +
   coord_cartesian(ylim = c(0, 20)) + # cropping to realistic amount samples
   labs(title = "Power Analysis Sensitivity",
        x = "Effect Size",
        y = " N per group",
        color = "SD") +
   theme_minimal()
 