library(tidyverse)
View(starwars)
filter(species%in%c("Gungan","Human"))
t.test(starwars~species,data= .)






  