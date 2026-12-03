source('R/download.R')
s <- ecb('SUP','Q.GR.W0._Z.._T.SII._Z.ALL.LE.E.C','supervisory_levels')
print(unique(s[,c('KEY','TITLE','UNIT_MULT')]))
r <- read.csv('data/raw/supervisory_items.csv'); r <- r[grepl('I4002',r$KEY),]
print(r[,intersect(c('TIME_PERIOD','OBS_VALUE','OBS_STATUS','OBS_PRE_BREAK','BREAKS'),names(r))])
print(names(s))
