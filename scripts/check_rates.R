z<-read.csv('data/raw/nfc_rates.csv')
print(do.call(rbind,lapply(split(z,z$KEY),function(v) {
 o<-is.finite(v$OBS_VALUE);data.frame(key=v$KEY[1],n=sum(o),first=if(any(o))min(v$TIME_PERIOD[o])else NA,title=v$TITLE[1])
})),row.names=FALSE)
print(subset(z,KEY=='MIR.M.GR.B.A2A.A.R.A.2240.EUR.N',c(TIME_PERIOD,OBS_VALUE,OBS_STATUS))[150:165,])
