#----------------------------------------------------------------------
# Function to select the appropriate database and subset population  
#----------------------------------------------------------------------
select.database=function(temp.var){ 
  if (temp.var %in% child.vacc){
    svy.2014<-svydesign(id=~qhgrappe, strata=~site, weights=~wmweight, data=children.2014)
    svy.2016<-svydesign(id=~qhgrappe, strata=~site, weights=~wmweight, data=children.2016)
    svy.2018<-svydesign(id=~qhgrappe, strata=~site, weights=~wmweight, data=children.2018)
    svy.2021<-svydesign(id=~qhgrappe, strata=~site, weights=~wmweight, data=children.2021)
    svy.did<-svydesign(id=~qhgrappe, strata=~site, weights=~wmweight, data=children.did)
    temp.2014=subset(svy.2014 , age.12.23==1)     
    temp.2016=subset(svy.2016 , age.12.23==1)
    temp.2018=subset(svy.2018 , age.12.23==1)
    temp.2021=subset(svy.2021 , age.12.23==1)
    temp.did=subset(svy.did , age.12.23==1)} 
  
  if (temp.var %in% child.vitA){
    svy.2014<-svydesign(id=~qhgrappe, strata=~site, weights=~wmweight, data=children.2014)
    svy.2016<-svydesign(id=~qhgrappe, strata=~site, weights=~wmweight, data=children.2016)
    svy.2018<-svydesign(id=~qhgrappe, strata=~site, weights=~wmweight, data=children.2018)
    svy.2021<-svydesign(id=~qhgrappe, strata=~site, weights=~wmweight, data=children.2021)
    svy.did<-svydesign(id=~qhgrappe, strata=~site, weights=~wmweight, data=children.did)
    temp.2014=subset(svy.2014 , age.6.59==1)     
    temp.2016=subset(svy.2016 , age.6.59==1)
    temp.2018=subset(svy.2018 , age.6.59==1)
    temp.2021=subset(svy.2021 , age.6.59==1)
    temp.did=subset(svy.did , age.6.59==1)}
  
  if (temp.var %in% child.disease){
    svy.2014<-svydesign(id=~qhgrappe, strata=~site, weights=~wmweight, data=children.2014)
    svy.2016<-svydesign(id=~qhgrappe, strata=~site, weights=~wmweight, data=children.2016)
    svy.2018<-svydesign(id=~qhgrappe, strata=~site, weights=~wmweight, data=children.2018)
    svy.2021<-svydesign(id=~qhgrappe, strata=~site, weights=~wmweight, data=children.2021)
    svy.did<-svydesign(id=~qhgrappe, strata=~site, weights=~wmweight, data=children.did)
    temp.2014=subset(svy.2014 , birth5yr==1)     
    temp.2016=subset(svy.2016 , birth5yr==1)
    temp.2018=subset(svy.2018 , birth5yr==1)
    temp.2021=subset(svy.2021 , birth5yr==1)
    temp.did=subset(svy.did , birth5yr==1)
    # Correct sample sizes for child diseases: subset again for those who were sick
    if(temp.var=='h.illness.csb'| temp.var=='h.illness.public' | temp.var=='h.illness.all' | temp.var=='diarrea.ORS'){temp.2014=subset(temp.2014 , child.illness==1) ; temp.2016=subset(temp.2016 , child.illness==1) ; temp.2018=subset(temp.2018 , child.illness==1) ; temp.2021=subset(temp.2021 , child.illness==1) ;temp.did=subset(temp.did , child.illness==1)}
    if(temp.var=='h.diarrea.csb'| temp.var=='h.diarrea.public' | temp.var=='h.diarrea.all' | temp.var=='diarrea.ORS'){temp.2014=subset(temp.2014 , child.diarrea==1) ; temp.2016=subset(temp.2016 , child.diarrea==1) ; temp.2018=subset(temp.2018 , child.diarrea==1) ; temp.2021=subset(temp.2021 , child.diarrea==1) ; temp.did=subset(temp.did , child.diarrea==1)}
    if(temp.var=='h.fever.csb'| temp.var=='h.fever.public' | temp.var=='h.fever.all' | temp.var=='antimalarial'){temp.2014=subset(temp.2014 , child.fever==1) ; temp.2016=subset(temp.2016 , child.fever==1) ; temp.2018=subset(temp.2018 , child.fever==1) ; temp.2021=subset(temp.2021 , child.fever==1) ; temp.did=subset(temp.did , child.fever==1)}
    if(temp.var=='h.ari.csb'| temp.var=='h.ari.public' | temp.var=='h.ari.all'){temp.2014=subset(temp.2014 , child.ari==1) ; temp.2016=subset(temp.2016 , child.ari==1) ; temp.2018=subset(temp.2018 , child.ari==1) ; temp.2021=subset(temp.2021 , child.ari==1) ; temp.did=subset(temp.did , child.ari==1)}
  } 
  
  if (temp.var %in% maternal.care){
    svy.2014<-svydesign(id=~qhgrappe, strata=~site, weights=~wmweight, data=children.2014)
    svy.2016<-svydesign(id=~qhgrappe, strata=~site, weights=~wmweight, data=children.2016)
    svy.2018<-svydesign(id=~qhgrappe, strata=~site, weights=~wmweight, data=children.2018)
    svy.2021<-svydesign(id=~qhgrappe, strata=~site, weights=~wmweight, data=children.2021)
    svy.did<-svydesign(id=~qhgrappe, strata=~site, weights=~wmweight, data=children.did)
    temp.2014=subset(svy.2014 , last.birth2yr==1)    
    temp.2016=subset(svy.2016 , last.birth2yr==1)
    temp.2018=subset(svy.2018 , last.birth2yr==1)
    temp.2021=subset(svy.2021 , last.birth2yr==1)
    temp.did=subset(svy.did , last.birth2yr==1)
    # Correct sample sizes for cesarian birth: subset again for those who have info (went to a health center/hospital)
    #if(temp.var=="cesarian.birth"){temp.2014=subset(temp.2014 , !is.na(cesarian.birth)) ; temp.2016=subset(temp.2016 , !is.na(cesarian.birth)) ; temp.2018=subset(temp.2018 , !is.na(cesarian.birth)) ; temp.did=subset(temp.did , !is.na(cesarian.birth))}
  } 
  
  if (temp.var %in% co.coverage){
    svy.2014<-svydesign(id=~qhgrappe, strata=~site, weights=~wmweight, data=children.2014)
    svy.2016<-svydesign(id=~qhgrappe, strata=~site, weights=~wmweight, data=children.2016)
    svy.2018<-svydesign(id=~qhgrappe, strata=~site, weights=~wmweight, data=children.2018)
    svy.2021<-svydesign(id=~qhgrappe, strata=~site, weights=~wmweight, data=children.2021)
    svy.did<-svydesign(id=~qhgrappe, strata=~site, weights=~wmweight, data=children.did)
    temp.2014=subset(svy.2014 , age.12.59==1 & last.birth2yr==1)     
    temp.2016=subset(svy.2016 , age.12.59==1 & last.birth2yr==1)
    temp.2018=subset(svy.2018 , age.12.59==1 & last.birth2yr==1)
    temp.2021=subset(svy.2021 , age.12.59==1 & last.birth2yr==1)
    temp.did=subset(svy.did , age.12.59==1 & last.birth2yr==1)
  } 
  
  if (temp.var %in% infant.breastf){
    svy.2014<-svydesign(id=~qhgrappe, strata=~site, weights=~wmweight, data=women.2014)
    svy.2016<-svydesign(id=~qhgrappe, strata=~site, weights=~wmweight, data=women.2016)
    svy.2018<-svydesign(id=~qhgrappe, strata=~site, weights=~wmweight, data=women.2018)
    svy.2021<-svydesign(id=~qhgrappe, strata=~site, weights=~wmweight, data=women.2021)
    svy.did<-svydesign(id=~qhgrappe, strata=~site, weights=~wmweight, data=women.did)
    temp.2014=subset(svy.2014 , age.0.5==1)    
    temp.2016=subset(svy.2016 , age.0.5==1)
    temp.2018=subset(svy.2018 , age.0.5==1)
    temp.2021=subset(svy.2021 , age.0.5==1)
    temp.did=subset(svy.did , age.0.5==1)}
  
  if (temp.var %in% ind.disease){
    svy.2014<-svydesign(id=~qhgrappe, strata=~site, weights=~hhweight, data=ind.2014)
    svy.2016<-svydesign(id=~qhgrappe, strata=~site, weights=~hhweight, data=ind.2016)
    svy.2018<-svydesign(id=~qhgrappe, strata=~site, weights=~hhweight, data=ind.2018)
    svy.2021<-svydesign(id=~qhgrappe, strata=~site, weights=~hhweight, data=ind.2021)
    svy.did<-svydesign(id=~qhgrappe, strata=~site, weights=~hhweight, data=ind.did)
    temp.2014=svy.2014
    temp.2016=subset(svy.2016 , indiv2016==1)
    temp.2018=subset(svy.2018 , indiv2018==1)   
    temp.2021=subset(svy.2021 , indiv2021==1)   
    temp.did=svy.did
    # Correct sample sizes for child diseases: subset again for those who were sick
    if(temp.var=='sought.treatment'| temp.var=='consultation.csb' | temp.var=='consultation.public'){temp.2014=subset(temp.2014 , ind.sick==1) ; temp.2016=subset(temp.2016 , ind.sick==1) ; temp.2018=subset(temp.2018 , ind.sick==1) ; temp.2021=subset(temp.2021 , ind.sick==1) ;temp.did=subset(temp.did , ind.sick==1)}
  }
  
  if (temp.var %in% hh.disease){
    svy.2014<-svydesign(id=~qhgrappe, strata=~site, weights=~hhweight, data=house.2014)
    svy.2016<-svydesign(id=~qhgrappe, strata=~site, weights=~hhweight, data=house.2016)
    svy.2018<-svydesign(id=~qhgrappe, strata=~site, weights=~hhweight, data=house.2018)
    svy.2021<-svydesign(id=~qhgrappe, strata=~site, weights=~hhweight, data=house.2021)
    svy.did<-svydesign(id=~qhgrappe, strata=~site, weights=~hhweight, data=house.did)
    temp.2014=svy.2014
    temp.2016=svy.2016
    temp.2018=svy.2018
    temp.2021=svy.2021
    temp.did=svy.did}
  # Store objects in a list
  # if(is.data.frame(temp.2014) && is.data.frame(temp.2016) && is.data.frame(temp.2018)){
  db.list=list("temp.2014"=temp.2014,"temp.2016"=temp.2016,"temp.2018"=temp.2018,"temp.2021"=temp.2021,"temp.did"=temp.did)
  # }else{
  #   db.list=list("temp.2014"=NULL,"temp.2016"=NULL,"temp.2018"=NULL,"temp.did"=NULL)
  # }
  return(db.list)
}

#---------------------
# Concentration index
#---------------------
RCI.function=function(temp.var, ineq.var, database){
  library(decomp)
  jj=grep("weight", colnames(database$variables))
  ii=which(database$variables$intervention=='Inside Catchment') 
  my.wt=database$variables[ii,jj] 
  my.y=database$variables[ii,temp.var]
  my.x=database$variables[ii,ineq.var]
  myRCI.cas=RCI(x=my.x,y=my.y,wt=my.wt)
  
  ii=which(database$variables$intervention=='Outside Catchment') 
  my.wt=database$variables[ii,jj] 
  my.y=database$variables[ii,temp.var]
  my.x=database$variables[ii,ineq.var]
  myRCI.temoin=RCI(x=my.x,y=my.y,wt=my.wt)
  
  myRCI=c(myRCI.cas$concentrationIndex,myRCI.temoin$concentrationIndex) 
  return(myRCI)
}

#-------------------------------------------------
# Slope index of inequality (absolute inequality)
#-------------------------------------------------
SII.function=function(temp.var, ineq.var,database){
database_int=subset(database,intervention=='Inside Catchment')
ii=order(as.numeric(database_int$variables[,ineq.var])) 
jj=grep("weight", colnames(database_int$variables))
my.wt=database_int$variables[,jj] 
database_int$variables$cum.population[ii]=cumsum(my.wt[ii])/sum(my.wt[ii])

temp.formula=as.formula(paste(temp.var,'~cum.population'))
m1.cas=svyglm(temp.formula, design=database_int, family=quasibinomial(link="logit"))
logit.to.prob=function(x){exp(x)/(1+exp(x))}
prob.poorest=logit.to.prob(coef(m1.cas)[1])
prob.richest=logit.to.prob(coef(m1.cas)[1]+coef(m1.cas)[2])
SII_cas=prob.richest-prob.poorest

database_tem=subset(database,intervention=='Outside Catchment')
ii=order(as.numeric(database_tem$variables[,ineq.var])) 
jj=grep("weight", colnames(database_tem$variables))
my.wt=database_tem$variables[,jj] 
database_tem$variables$cum.population[ii]=cumsum(my.wt[ii])/sum(my.wt[ii])

m1.temoin=svyglm(temp.formula, design=database_tem, family=quasibinomial(link="logit"))
prob.poorest=logit.to.prob(coef(m1.temoin)[1])
prob.richest=logit.to.prob(coef(m1.temoin)[1]+coef(m1.temoin)[2])
SII_temoin=prob.richest-prob.poorest
return(c(SII_cas, SII_temoin))
}
#----------------------------------------------------
# Relative index of inequality (relative inequality)
#----------------------------------------------------
RII.function=function(temp.var, ineq.var, database){
  database_int=subset(database,intervention=='Inside Catchment')
  ii=order(as.numeric(database_int$variables[,ineq.var])) 
  jj=grep("weight", colnames(database_int$variables))
  my.wt=database_int$variables[,jj] 
  database_int$variables$cum.population[ii]=cumsum(my.wt[ii])/sum(my.wt[ii])
  
  temp.formula=as.formula(paste(temp.var,'~cum.population'))
  m1.cas=svyglm(temp.formula, design=database_int, family=quasibinomial(link="logit"))
  logit.to.prob=function(x){exp(x)/(1+exp(x))}
  prob.poorest=logit.to.prob(coef(m1.cas)[1])
  prob.richest=logit.to.prob(coef(m1.cas)[1]+coef(m1.cas)[2])
  RII_cas=prob.richest/prob.poorest
  
  database_tem=subset(database,intervention=='Outside Catchment')
  ii=order(as.numeric(database_tem$variables[,ineq.var])) 
  jj=grep("weight", colnames(database_tem$variables))
  my.wt=database_tem$variables[,jj] 
  database_tem$variables$cum.population[ii]=cumsum(my.wt[ii])/sum(my.wt[ii])
  
  m1.temoin=svyglm(temp.formula, design=database_tem, family=quasibinomial(link="logit"))
  prob.poorest=logit.to.prob(coef(m1.temoin)[1])
  prob.richest=logit.to.prob(coef(m1.temoin)[1]+coef(m1.temoin)[2])
  RII_temoin=prob.richest/prob.poorest
  return(c(RII_cas, RII_temoin))
}

#-------------------------------------------------------
# PLOT: Coverage for Ifanadiana district and catchments 
#-------------------------------------------------------
ifd.plot=function(temp.var, select.var, label.translation, yearData){
  
  library(ggplot2);
  
  if (yearData==2020) {
    
    # Transform ifd data for ggplot2
    ifd=rbind(ifd.results,ifd.results,ifd.results,ifd.results)
    ifd$year=c(2014,2016,2018, 2021); ifd$year=as.factor(ifd$year)
    ifd$mean=c(ifd.results$m_2014,ifd.results$m_2016,ifd.results$m_2018,ifd.results$m_2021)
    ifd$ci.low=c(ifd.results$ci.low_2014,ifd.results$ci.low_2016,ifd.results$ci.low_2018,ifd.results$ci.low_2021)
    ifd$ci.up=c(ifd.results$ci.up_2014,ifd.results$ci.up_2016,ifd.results$ci.up_2018,ifd.results$ci.up_2021)
    temp.cols=c('indicator','year','mean','ci.low','ci.up')
    ifd=ifd[,temp.cols]
    
    catchment=rbind(catch.results,catch.results,catch.results,catch.results)
    catchment$year=rep(c(2014,2016,2018, 2021),each=nrow(catch.results)) ; catchment$year=as.factor(catchment$year)
    catchment$mean=c(catchment$m_2014[1:nrow(catch.results)],catchment$m_2016[1:nrow(catch.results)],catchment$m_2018[1:nrow(catch.results)],catchment$m_2021[1:nrow(catch.results)])
    catchment$ci.low=c(catchment$ci.low_2014[1:nrow(catch.results)],catchment$ci.low_2016[1:nrow(catch.results)],catchment$ci.low_2018[1:nrow(catch.results)],catchment$ci.low_2021[1:nrow(catch.results)])
    catchment$ci.up=c(catchment$ci.up_2014[1:nrow(catch.results)],catchment$ci.up_2016[1:nrow(catch.results)],catchment$ci.up_2018[1:nrow(catch.results)],catchment$ci.up_2021[1:nrow(catch.results)])
    
    
  } else {
    
    # Transform ifd data for ggplot2
    ifd=rbind(ifd.results,ifd.results,ifd.results)
    ifd$year=c(2014,2016,2018) ; ifd$year=as.factor(ifd$year)
    ifd$mean=c(ifd.results$m_2014,ifd.results$m_2016,ifd.results$m_2018)
    ifd$ci.low=c(ifd.results$ci.low_2014,ifd.results$ci.low_2016,ifd.results$ci.low_2018)
    ifd$ci.up=c(ifd.results$ci.up_2014,ifd.results$ci.up_2016,ifd.results$ci.up_2018)
    temp.cols=c('indicator','year','mean','ci.low','ci.up')
    ifd=ifd[,temp.cols]
    
    catchment=rbind(catch.results,catch.results,catch.results)
    catchment$year=rep(c(2014,2016,2018),each=nrow(catch.results)) ; catchment$year=as.factor(catchment$year)
    catchment$mean=c(catchment$m_2014[1:nrow(catch.results)],catchment$m_2016[1:nrow(catch.results)],catchment$m_2018[1:nrow(catch.results)])
    catchment$ci.low=c(catchment$ci.low_2014[1:nrow(catch.results)],catchment$ci.low_2016[1:nrow(catch.results)],catchment$ci.low_2018[1:nrow(catch.results)])
    catchment$ci.up=c(catchment$ci.up_2014[1:nrow(catch.results)],catchment$ci.up_2016[1:nrow(catch.results)],catchment$ci.up_2018[1:nrow(catch.results)])
    
  }
  
  temp.cols=c('indicator','catchment','year','mean','ci.low','ci.up')
  catchment=catchment[,temp.cols]
  
  # Set y scale for both plots
  temp.min=min(c(ifd$ci.low,catchment$ci.low),na.rm=T)
  temp.max=max(c(ifd$ci.up,catchment$ci.up),na.rm=T)
  temp.range=c(temp.min-0.05, temp.max+0.05)
  
  # Plot results
  temp.ylab=ifelse(temp.var%in%c('child.diarrea','child.fever','child.ari','ind.sick', 'child.illness'),'Prevalence','Health Care access')
  
  if (temp.ylab == "Health Care access") {
    temp.ylab = label.translation$plot.title.y1.labs
  } else if(temp.ylab == "Prevalence") {
    temp.ylab = label.translation$plot.title.y2.labs
  }
  
  ifd.plot = ggplotly( ggplot(ifd,aes(x=year,y=mean, group=1, text = paste0(label.translation$plot.title.year.labs, " : ", year, "<br>", 
                                                                            label.translation$plot.title.mean.labs ," : ", mean))) +
                         geom_point(size=2.5) + 
                         scale_fill_brewer(palette="Paired")+
                         geom_errorbar(aes(ymin=ci.low,ymax=ci.up), 
                                       width=0.2,size=0.25,colour='darkgrey') +
                         
                         labs(x='',y=temp.ylab, title=label.translation$plot.title.ifd) + ylim(temp.range)+ theme(plot.title = element_text(hjust = 0.5)) + 
                         geom_line(), tooltip= c("text") )
  
  
  pd=position_dodge(.05)
  catchment.plot=ggplotly( ggplot(catchment,aes(x=year,y=mean,linetype=catchment,group=catchment, shape=catchment, text = paste0(label.translation$plot.title.year.labs, " : ", year, "<br>", 
                                                                                                                                 label.translation$plot.title.mean.labs ," : ", mean, "<br>",
                                                                                                                                 label.translation$plot.title.catchment.labs ," : ", catchment))) + #, shape=catchment 
                             
                             geom_point(position=pd, size=2.5) +
                             #scale_fill_brewer(palette="Paired")+
                             geom_errorbar(aes(ymin=ci.low,ymax=ci.up),
                                           width=0.2,size=0.25,colour='darkgrey',position=pd, show.legend = FALSE) +
                             
                             labs(x='',y=temp.ylab, title=label.translation$plot.title.catchment) + ylim(temp.range)+ theme(#legend.key = element_line(),
                               plot.title = element_text(hjust = 0.5),
                               legend.title = element_blank(),
                               axis.ticks.x = element_blank(),
                               legend.position = 'top') +geom_line(position=pd), tooltip = c("text") )  %>% #config(displayModeBar = F)  %>% #, tooltip = c("x","y", "group") 
    layout(legend = list( orientation = "h"), showlegend = TRUE ) #, x = 0.2, y = -0.2  #, showlegend = TRUE 
  
  # grid.arrange(ifd.plot, catchment.plot,nrow=1,
  #              top = textGrob(plot.label,gp=gpar(fontsize=16)))
  
  if(select.var == 1){
    ifd.plot
  }else if(select.var == 2){
    catchment.plot
  }else{
    subplot(ifd.plot, catchment.plot)
  }
  
  
}

ifd.plot.composite =function(temp.var, select.var, label.translation, yearData){
  
  library(ggplot2);
  
  if (yearData==2020) {
    
    # Transform ifd data for ggplot2
    ifd=rbind(ifd.results,ifd.results,ifd.results, ifd.results)
    ifd$year=c(2014,2016,2018,2021) ; ifd$year=as.factor(ifd$year)
    ifd$mean=c(ifd.results$m_2014,ifd.results$m_2016,ifd.results$m_2018,ifd.results$m_2021)
    # ifd$ci.low=c(ifd.results$ci.low_2014,ifd.results$ci.low_2016,ifd.results$ci.low_2018)
    # ifd$ci.up=c(ifd.results$ci.up_2014,ifd.results$ci.up_2016,ifd.results$ci.up_2018)
    temp.cols=c('indicator','year','mean')
    ifd=ifd[,temp.cols]
    
    catchment=rbind(catch.results,catch.results,catch.results, catch.results)
    catchment$year=rep(c(2014,2016,2018,2021),each=nrow(catch.results)) ; catchment$year=as.factor(catchment$year)
    catchment$mean=c(catchment$m_2014[1:nrow(catch.results)],catchment$m_2016[1:nrow(catch.results)],catchment$m_2018[1:nrow(catch.results)],catchment$m_2021[1:nrow(catch.results)])
    #catchment$ci.low=c(catchment$ci.low_2014[1:nrow(catch.results)],catchment$ci.low_2016[1:nrow(catch.results)],catchment$ci.low_2018[1:nrow(catch.results)])
    #catchment$ci.up=c(catchment$ci.up_2014[1:nrow(catch.results)],catchment$ci.up_2016[1:nrow(catch.results)],catchment$ci.up_2018[1:nrow(catch.results)])
    
  } else{
    
    # Transform ifd data for ggplot2
    ifd=rbind(ifd.results,ifd.results,ifd.results)
    ifd$year=c(2014,2016,2018) ; ifd$year=as.factor(ifd$year)
    ifd$mean=c(ifd.results$m_2014,ifd.results$m_2016,ifd.results$m_2018)
    # ifd$ci.low=c(ifd.results$ci.low_2014,ifd.results$ci.low_2016,ifd.results$ci.low_2018)
    # ifd$ci.up=c(ifd.results$ci.up_2014,ifd.results$ci.up_2016,ifd.results$ci.up_2018)
    temp.cols=c('indicator','year','mean')
    ifd=ifd[,temp.cols]
    
    catchment=rbind(catch.results,catch.results,catch.results)
    catchment$year=rep(c(2014,2016,2018),each=nrow(catch.results)) ; catchment$year=as.factor(catchment$year)
    catchment$mean=c(catchment$m_2014[1:nrow(catch.results)],catchment$m_2016[1:nrow(catch.results)],catchment$m_2018[1:nrow(catch.results)])
    #catchment$ci.low=c(catchment$ci.low_2014[1:nrow(catch.results)],catchment$ci.low_2016[1:nrow(catch.results)],catchment$ci.low_2018[1:nrow(catch.results)])
    #catchment$ci.up=c(catchment$ci.up_2014[1:nrow(catch.results)],catchment$ci.up_2016[1:nrow(catch.results)],catchment$ci.up_2018[1:nrow(catch.results)])

  }
  
  temp.cols=c('indicator','catchment','year','mean')
  catchment=catchment[,temp.cols]
  
  # Set y scale for both plots
  temp.min=min(c(ifd$mean,catchment$mean),na.rm=T)
  temp.max=max(c(ifd$mean,catchment$mean),na.rm=T)
  temp.range=c(temp.min-0.05, temp.max+0.05)
  
  # Plot results
  temp.ylab=ifelse(temp.var%in%c('child.diarrea','child.fever','child.ari','ind.sick', 'child.illness'),'Prevalence','Health Care access')
  
  if (temp.ylab == "Health Care access") {
    temp.ylab = label.translation$plot.title.y1.labs
  } else if(temp.ylab == "Prevalence") {
    temp.ylab = label.translation$plot.title.y2.labs
  }
  
  ifd.plot = ggplotly( ggplot(ifd,aes(x=year,y=mean, group=1, text = paste0(label.translation$plot.title.year.labs, " : ", year, "<br>", 
                                                                            label.translation$plot.title.mean.labs ," : ", mean))) +
                         geom_point(size=2.5) + 
                         scale_fill_brewer(palette="Paired")+
                         # geom_errorbar(aes(ymin=ci.low,ymax=ci.up), 
                         #               width=0.2,size=0.25,colour='darkgrey') +
                         
                         labs(x='',y=temp.ylab, title=label.translation$plot.title.ifd) + ylim(temp.range)+ theme(plot.title = element_text(hjust = 0.5)) + 
                         geom_line(), tooltip= c("text") )
  
  
  pd=position_dodge(.05)
  catchment.plot=ggplotly( ggplot(catchment,aes(x=year,y=mean,linetype=catchment,group=catchment, shape=catchment, text = paste0(label.translation$plot.title.year.labs, " : ", year, "<br>", 
                                                                                                                                 label.translation$plot.title.mean.labs ," : ", mean, "<br>",
                                                                                                                                 label.translation$plot.title.catchment.labs ," : ", catchment))) + #, shape=catchment 
                             
                             geom_point(position=pd, size=2.5) +
                             #scale_fill_brewer(palette="Paired")+
                             # geom_errorbar(aes(ymin=ci.low,ymax=ci.up),
                             #               width=0.2,size=0.25,colour='darkgrey',position=pd, show.legend = FALSE) +
                             
                             labs(x='',y=temp.ylab, title=label.translation$plot.title.catchment) + ylim(temp.range)+  theme(#legend.key = element_line(), #ylim(temp.range)+
                               plot.title = element_text(hjust = 0.5),
                               legend.title = element_blank(),
                               axis.ticks.x = element_blank(),
                               legend.position = 'top') +geom_line(position=pd), tooltip = c("text") )  %>% #config(displayModeBar = F)  %>% #, tooltip = c("x","y", "group") 
    layout(legend = list( orientation = "h"), showlegend = TRUE ) #, x = 0.2, y = -0.2  #, showlegend = TRUE 
  
  # grid.arrange(ifd.plot, catchment.plot,nrow=1,
  #              top = textGrob(plot.label,gp=gpar(fontsize=16)))
  
  if(select.var == 1){
    ifd.plot
  }else if(select.var == 2){
    catchment.plot
  }else{
    subplot(ifd.plot, catchment.plot)
  }
  
}
#------------------------------------------------------------------
# PLOT: Inequalities in Coverage per catchment (wealth or distance)  
#------------------------------------------------------------------
equity.plot=function(temp.var, type.plot, select.var, label.translation, yearData){
  library(ggplot2); library(grid) ; library(gridExtra); 
  if(type.plot=="wealth"){
    quantile.db=ses5.results ; equity.db=ses.results
    #x.lab=label.translation$plot.title.xeco.labs 
    g.title = label.translation$plot.title.equity.eco
  }else{
    quantile.db=dist3.results ; equity.db=dist.results
    quantile.db$dist.cat=factor(quantile.db$dist.cat, labels=c("(0,5]", "(5,10]","(10,15]"))
    #x.lab=label.translation$plot.title.xdst.labs 
    g.title = label.translation$plot.title.equity.dst}
  
  if (yearData == 2020) {
    
    # Transform wealth data for ggplot2
    quantile=rbind(quantile.db,quantile.db,quantile.db,quantile.db)
    quantile$quantile=as.factor(quantile[,2])
    quantile$year=rep(c(2014,2016,2018,2021),each=nrow(quantile.db)) ; quantile$year=as.factor(quantile$year)
    quantile$mean=c(quantile$m_2014[1:nrow(quantile.db)],quantile$m_2016[1:nrow(quantile.db)],quantile$m_2018[1:nrow(quantile.db)],quantile$m_2021[1:nrow(quantile.db)])
    quantile$ci.low=c(quantile$ci.low_2014[1:nrow(quantile.db)],quantile$ci.low_2016[1:nrow(quantile.db)],quantile$ci.low_2018[1:nrow(quantile.db)],quantile$ci.low_2021[1:nrow(quantile.db)])
    quantile$ci.up=c(quantile$ci.up_2014[1:nrow(quantile.db)],quantile$ci.up_2016[1:nrow(quantile.db)],quantile$ci.up_2018[1:nrow(quantile.db)],quantile$ci.up_2021[1:nrow(quantile.db)])
    temp.cols=c('indicator','catchment','quantile' ,'year','mean','ci.low','ci.up')
    quantile=quantile[,temp.cols]
    
    # Transform equity data for ggplot2
    equity=rbind(equity.db,equity.db,equity.db,equity.db)
    equity$year=rep(c(2014,2016,2018,2021),each=nrow(equity.db)) ; equity$year=as.factor(equity$year)
    equity$RCI=c(equity$RCI_2014[1:nrow(equity.db)],equity$RCI_2016[1:nrow(equity.db)],equity$RCI_2018[1:nrow(equity.db)],equity$RCI_2021[1:nrow(equity.db)])
    equity$SII=c(equity$SII_2014[1:nrow(equity.db)],equity$SII_2016[1:nrow(equity.db)],equity$SII_2018[1:nrow(equity.db)],equity$SII_2021[1:nrow(equity.db)])
    equity$RII=c(equity$RII_2014[1:nrow(equity.db)],equity$RII_2016[1:nrow(equity.db)],equity$RII_2018[1:nrow(equity.db)],equity$RII_2021[1:nrow(equity.db)])
    temp.cols=c('indicator','catchment','year','RCI','SII','RII')
    equity=equity[!is.na(equity$RCI),temp.cols]
    equity=equity[!is.na(equity$SII),temp.cols]
  
  } else {
    
    # Transform wealth data for ggplot2
    quantile=rbind(quantile.db,quantile.db,quantile.db)
    quantile$quantile=as.factor(quantile[,2])
    quantile$year=rep(c(2014,2016,2018),each=nrow(quantile.db)) ; quantile$year=as.factor(quantile$year)
    quantile$mean=c(quantile$m_2014[1:nrow(quantile.db)],quantile$m_2016[1:nrow(quantile.db)],quantile$m_2018[1:nrow(quantile.db)])
    quantile$ci.low=c(quantile$ci.low_2014[1:nrow(quantile.db)],quantile$ci.low_2016[1:nrow(quantile.db)],quantile$ci.low_2018[1:nrow(quantile.db)])
    quantile$ci.up=c(quantile$ci.up_2014[1:nrow(quantile.db)],quantile$ci.up_2016[1:nrow(quantile.db)],quantile$ci.up_2018[1:nrow(quantile.db)])
    temp.cols=c('indicator','catchment','quantile' ,'year','mean','ci.low','ci.up')
    quantile=quantile[,temp.cols]
    
    #quantile.temp <<- quantile
    
    # Transform equity data for ggplot2
    equity=rbind(equity.db,equity.db,equity.db)
    equity$year=rep(c(2014,2016,2018),each=nrow(equity.db)) ; equity$year=as.factor(equity$year)
    equity$RCI=c(equity$RCI_2014[1:nrow(equity.db)],equity$RCI_2016[1:nrow(equity.db)],equity$RCI_2018[1:nrow(equity.db)])
    equity$SII=c(equity$SII_2014[1:nrow(equity.db)],equity$SII_2016[1:nrow(equity.db)],equity$SII_2018[1:nrow(equity.db)])
    equity$RII=c(equity$RII_2014[1:nrow(equity.db)],equity$RII_2016[1:nrow(equity.db)],equity$RII_2018[1:nrow(equity.db)])
    temp.cols=c('indicator','catchment','year','RCI','SII','RII')
    equity=equity[!is.na(equity$RCI),temp.cols]
    equity=equity[!is.na(equity$SII),temp.cols]
  }
  
  # Plot the graph
  temp.ylab=ifelse(temp.var%in%c('child.diarrea','child.fever','child.ari','ind.sick', 'child.illness'),'Prevalence','Health Care access')
  
  if (temp.ylab == "Health Care access") {
    temp.ylab = label.translation$plot.title.y1.labs
  } else if(temp.ylab == "Prevalence") {
    temp.ylab = label.translation$plot.title.y2.labs
  }
  
  pd=position_dodge(.1) ;   pd2=position_dodge()

  # Valeur margin plot
  m <- list( l = 55, r = 10, b = 0, t = 60, pad = 4 )

  # 2. Equity plot
  quantile.plot= ggplotly(ggplot(quantile,aes(x= quantile ,y=mean,colour=year,group=interaction(year,catchment),linetype=catchment, shape=catchment, text = paste0(label.translation$plot.title.quantile.labs, " : ", quantile, "<br>",
                                                                                                                                                                   label.translation$plot.title.mean.labs ," : ", mean, "<br>",
                                                                                                                                                                   label.translation$plot.title.year.labs, " : ", year, "<br>", 
                                                                                                                                                                   label.translation$plot.title.group.labs, " : ", interaction(year,catchment), "<br>",
                                                                                                                                                                   label.translation$plot.title.catchment.labs ," : ", catchment))) +

    geom_errorbar(aes(ymin=ci.low,ymax=ci.up), 
                width=0.2,size=0.25,colour='grey',position=pd, show.legend = FALSE) +
    geom_line(position=pd) +
    geom_point(position=pd, size=2.5) +
    scale_color_manual(values=c('darkred','darkblue','darkgreen', 'purple'))+
    # x.lab
    labs(x="",y=temp.ylab, title=g.title) + theme(plot.title = element_text(hjust = 0.5, 
                                                                               margin = margin(t=10, b=10)),
                                                     legend.title = element_blank(),
                                                     axis.title.x = element_text(margin = margin(t = 10)),
                                                     legend.position = 'bottom') + 
      
    facet_grid(. ~catchment), tooltip= c("text")) %>% 
    layout(legend = list( orientation = "h", x = 0.05, y = -0.2), 
           showlegend = FALSE, 
           margin = m ) 
  
      #%>% add_annotations(
      #   text = "",
      #   x = 0,
      #   y = 1,
      #   yref = "paper",
      #   xref = "paper",
      #   xanchor = "left",
      #   yanchor = "top",
      #   yshift = 20,
      #   showarrow = FALSE,
      #   font = list(size = 12)
      # )
  
  SII.plot= ggplotly(ggplot(equity,aes(x=catchment,y=SII,fill=year, text = paste0(label.translation$plot.title.catchment.labs ," : ", catchment, "<br>",
                                                                                  label.translation$plot.title.sii.labs, " : ", SII, "<br>",
                                                                                  label.translation$plot.title.year.labs, " : ", year))) +
    geom_bar(stat="identity", position=pd2)+
    scale_fill_brewer(palette="Paired") +
      labs(x='',y=label.translation$plot.title.y1.labsSII) + theme(plot.title = element_text(hjust = 0.5),
                                                                   legend.title = element_blank(),
                                                                   legend.position = 'top'), tooltip= c("text") ) %>%
    layout(legend = list( orientation = "h"))
  
  RCI.plot= ggplotly(ggplot(equity,aes(x=catchment,y=RCI,fill=year, text = paste0(label.translation$plot.title.catchment.labs ," : ", catchment, "<br>",
                                                                                  label.translation$plot.title.rci.labs, " : ", RCI, "<br>",
                                                                                  label.translation$plot.title.year.labs, " : ", year))) +
    geom_bar(stat="identity", position=pd2)+
    scale_fill_brewer(palette="Paired") +
    labs(x='',y=label.translation$plot.title.y2.labsRCI) + theme(plot.title = element_text(hjust = 0.5),
                                                                 legend.title = element_blank(),
                                                                 legend.position = 'top'), tooltip= c("text") )  %>%
    layout(legend = list( orientation = "h"))
  
  if(select.var == 1){
    quantile.plot
  }else if(select.var == 2){
    SII.plot
  }else{
    RCI.plot
  }
  
}

equity.plot.composite=function(temp.var, type.plot, label.translation, yearData){
  library(ggplot2); library(grid) ; library(gridExtra); 
  if(type.plot=="wealth"){
    quantile.db=ses.results
    names(quantile.db)[names(quantile.db) == 'w.quantile'] = 'quantile'
    #x.lab=label.translation$plot.title.xeco.labs 
    g.title = label.translation$plot.title.equity.eco
  }else{
    quantile.db=dist.results
    names(quantile.db)[names(quantile.db) == 'dist.quantile'] = 'quantile'
    #x.lab=label.translation$plot.title.xdst.labs 
    g.title = label.translation$plot.title.equity.dst}
  
  if (yearData == 2020) {
    
    # Transform wealth data for ggplot2
    quantile=rbind(quantile.db,quantile.db,quantile.db,quantile.db)
    quantile$quantile=as.factor(quantile[,2])
    quantile$year=rep(c(2014,2016,2018,2021),each=nrow(quantile.db)) ; quantile$year=as.factor(quantile$year)
    quantile$mean=c(quantile$m_2014[1:nrow(quantile.db)],quantile$m_2016[1:nrow(quantile.db)],quantile$m_2018[1:nrow(quantile.db)],quantile$m_2021[1:nrow(quantile.db)])

  } else {
    
    # Transform wealth data for ggplot2
    quantile=rbind(quantile.db,quantile.db,quantile.db)
    quantile$quantile=as.factor(quantile[,2])
    quantile$year=rep(c(2014,2016,2018),each=nrow(quantile.db)) ; quantile$year=as.factor(quantile$year)
    quantile$mean=c(quantile$m_2014[1:nrow(quantile.db)],quantile$m_2016[1:nrow(quantile.db)],quantile$m_2018[1:nrow(quantile.db)])
    
  }
  
  temp.cols=c('indicator','catchment','quantile' ,'year','mean')
  quantile=quantile[,temp.cols]

  # Plot the graph
  temp.ylab=ifelse(temp.var%in%c('child.diarrea','child.fever','child.ari','ind.sick', 'child.illness'),'Prevalence','Health Care access')
  
  if (temp.ylab == "Health Care access") {
    temp.ylab = label.translation$plot.title.y1.labs
  } else if(temp.ylab == "Prevalence") {
    temp.ylab = label.translation$plot.title.y2.labs
  }
  
  pd=position_dodge(.1) ;   pd2=position_dodge()
  
  # Valeur margin plot
  m <- list( l = 55, r = 10, b = 0, t = 60, pad = 4 )
  
  # 2. Equity plot
  quantile.plot= ggplotly(ggplot(quantile,aes(x= year ,y=mean,colour=quantile,group=interaction(quantile,catchment),linetype=catchment, shape=catchment, 
                                              text = paste0(label.translation$plot.title.quantile.labs, " : ", quantile, "<br>",
                                                             label.translation$plot.title.mean.labs ," : ", mean, "<br>",
                                                             label.translation$plot.title.year.labs, " : ", year, "<br>", 
                                                             label.translation$plot.title.group.labs, " : ", interaction(year,catchment), "<br>",
                                                             label.translation$plot.title.catchment.labs ," : ", catchment))) +
                            
                            geom_line(position=pd) +
                            geom_point(position=pd, size=2.5) +
                            scale_color_manual(values=c('darkred','darkblue','darkgreen', 'purple'))+
                            # x.lab
                            labs(x="",y=temp.ylab, title=g.title) + theme(plot.title = element_text(hjust = 0.5, 
                                                                                                    margin = margin(t=10, b=10)),
                                                                          legend.title = element_blank(),
                                                                          axis.title.x = element_text(margin = margin(t = 10)),
                                                                          legend.position = 'bottom') + 
                            
                            facet_grid(. ~catchment), tooltip= c("text")) %>% 
                            layout(legend = list( orientation = "h", x = 0.05, y = -0.2), 
                                   showlegend = FALSE, 
                                   margin = m ) 

  # Show graphique
  quantile.plot
}
#------------------------------------------------------------------
# PLOT: Coverage per catchment, wealth group and/or distance group  
#------------------------------------------------------------------
trends.plot=function(temp.var){
  library(ggplot2); library(grid) ; library(gridExtra); 
  # Transform catchment data for ggplot2
  catchment = rbind(catch.results,catch.results,catch.results, catch.results) #merge(catch.results,catch.results,catch.results)
  catchment$year=rep(c(2014,2016,2018,2021),each=nrow(catch.results)) ; catchment$year=as.factor(catchment$year)
  catchment$mean=c(catchment$m_2014[1:nrow(catch.results)],catchment$m_2016[1:nrow(catch.results)],catchment$m_2018[1:nrow(catch.results)],catchment$m_2021[1:nrow(catch.results)])
  catchment$ci.low=c(catchment$ci.low_2014[1:nrow(catch.results)],catchment$ci.low_2016[1:nrow(catch.results)],catchment$ci.low_2018[1:nrow(catch.results)],catchment$ci.low_2021[1:nrow(catch.results)])
  catchment$ci.up=c(catchment$ci.up_2014[1:nrow(catch.results)],catchment$ci.up_2016[1:nrow(catch.results)],catchment$ci.up_2018[1:nrow(catch.results)],catchment$ci.up_2021[1:nrow(catch.results)])
  temp.cols=c('indicator','catchment','year','mean','ci.low','ci.up')
  catchment=catchment[,temp.cols]
  
  # Transform equity data for ggplot2
  equity=rbind(ses5.results,ses5.results,ses5.results,ses5.results)
  equity$w.quantile=as.factor(equity$w.quantile)
  equity$year=rep(c(2014,2016,2018,2021),each=nrow(ses5.results)) ; equity$year=as.factor(equity$year)
  equity$mean=c(equity$m_2014[1:nrow(ses5.results)],equity$m_2016[1:nrow(ses5.results)],equity$m_2018[1:nrow(ses5.results)],equity$m_2021[1:nrow(ses5.results)])
  equity$ci.low=c(equity$ci.low_2014[1:nrow(ses5.results)],equity$ci.low_2016[1:nrow(ses5.results)],equity$ci.low_2018[1:nrow(ses5.results)],equity$ci.low_2021[1:nrow(ses5.results)])
  equity$ci.up=c(equity$ci.up_2014[1:nrow(ses5.results)],equity$ci.up_2016[1:nrow(ses5.results)],equity$ci.up_2018[1:nrow(ses5.results)],equity$ci.up_2021[1:nrow(ses5.results)])
  temp.cols=c('indicator','catchment','w.quantile' ,'year','mean','ci.low','ci.up')
  equity=equity[,temp.cols]
  
  # Transform sp data for ggplot2
  sp=rbind(dist3.results,dist3.results,dist3.results, dist3.results)
  sp$dist.cat=factor(sp$dist.cat, labels=c("(0,5]", "(5,10]","(10,15]"))
  sp$year=rep(c(2014,2016,2018,2021),each=nrow(dist3.results)) ; sp$year=as.factor(sp$year)
  sp$mean=c(sp$m_2014[1:nrow(dist3.results)],sp$m_2016[1:nrow(dist3.results)],sp$m_2018[1:nrow(dist3.results)],sp$m_2021[1:nrow(dist3.results)])
  sp$ci.low=c(sp$ci.low_2014[1:nrow(dist3.results)],sp$ci.low_2016[1:nrow(dist3.results)],sp$ci.low_2018[1:nrow(dist3.results)],sp$ci.low_2021[1:nrow(dist3.results)])
  sp$ci.up=c(sp$ci.up_2014[1:nrow(dist3.results)],sp$ci.up_2016[1:nrow(dist3.results)],sp$ci.up_2018[1:nrow(dist3.results)],sp$ci.up_2021[1:nrow(dist3.results)])
  temp.cols=c('indicator','catchment','dist.cat','year','mean','ci.low','ci.up')
  sp=sp[,temp.cols]
  
  # Plot the graph
  temp.ylab=ifelse(temp.var%in%c('child.diarrea','child.fever','child.ari','ind.sick', 'child.illness'),'Prevalence','Health Care access')
  catchment.temp=catchment[catchment$indicator==temp.var,]
  equity.temp=equity[equity$indicator==temp.var,]
  sp.temp=sp[sp$indicator==temp.var,]
  
  # Set y scale for all plots
  temp.min=min(c(catchment.temp$ci.low,equity.temp$ci.low,sp.temp$ci.low),na.rm=T)
  temp.max=max(c(catchment.temp$ci.up,equity.temp$ci.up,sp.temp$ci.up),na.rm=T)
  temp.range=c(temp.min-0.05, temp.max+0.05)
  
  # 1. Overall plot
  pd=position_dodge(.05)
  overall.plot= ggplotly(ggplot(catchment.temp,aes(x=year,y=mean,linetype=catchment,group=catchment)) +
    geom_errorbar(aes(ymin=ci.low,ymax=ci.up), 
                  width=0.2,size=0.25,colour='darkgrey',position=pd) +
    geom_line(position=pd) + 
    geom_point(position=pd, size=2.5) +
    labs(x='',y=temp.ylab)+ ylim(temp.range)+theme(plot.margin=unit(c(0,10,0,10), "cm")) )# (top, right, bottom, left margins)
  
  # 2. Equity plot
  pd=position_dodge(.1)
  equity.plot= ggplotly(ggplot(equity.temp,aes(x= w.quantile ,y=mean,colour=year,group=interaction(year,catchment),linetype=catchment)) +
    geom_errorbar(aes(ymin=ci.low,ymax=ci.up), 
                  width=0.2,size=0.25,colour='darkgrey',position=pd) +
    geom_line(position=pd) + 
    geom_point(position=pd, size=2.5)+
    scale_color_manual(values=c('darkred','darkblue','darkgreen', 'purple'))+
    labs(x='Wealth Quantiles (1 = Poorest ; 5 = Richest)',y=temp.ylab)+ ylim(temp.range) +
    facet_grid(. ~catchment))
  
  # 3. sp plot
  sp.plot= ggplotly( ggplot(sp.temp,aes(x=dist.cat,y=mean,colour=year,group=interaction(year,catchment),linetype=catchment)) +
    geom_errorbar(aes(ymin=ci.low,ymax=ci.up), 
                  width=0.2,size=0.25,colour='darkgrey',position=pd) +
    geom_line(position=pd) + 
    geom_point(position=pd, size=2.5)+
    scale_color_manual(values=c('darkred','darkblue','darkgreen', 'purple'))+
    labs(x='Distance to CSB (km)',y=temp.ylab)+ ylim(temp.range) +
    facet_grid(. ~catchment))
  
  # Put them all together
  # grid.arrange(arrangeGrob(overall.plot,top=plot.label), arrangeGrob(equity.plot,top='COMPARISON ACROSS SOCIO-ECONOMIC GROUPS'), 
  #              arrangeGrob(sp.plot,top='COMPARISON ACROSS GEOGRAPHICAL DISTANCE'), nrow=3)
  subplot(overall.plot, equity.plot,sp.plot, nrows = 3)
}

#----------------------------------
# PLOT spatialized results by year
#----------------------------------
maps.plot=function(temp.var, yearData){
  # NOTE: Only those indicators and years with >300 observations have estimations; the rest are coded as NAs 
  library(gstat) ; library(rgdal); library(RColorBrewer) ; library(spdep) ; library(maptools) ; library(dplyr) ; library(SDMTools);
  
  if (yearData == 2020) {
    
    #-------------------------------------
    # Create a ggplot compatible database
    #-------------------------------------
    sp=rbind(gis.results,gis.results,gis.results,gis.results)
    sp$year=rep(c(2014,2016,2018,2021),each=nrow(gis.results)) ; sp$year=as.factor(sp$year)
    sp$total=c(sp$n_2014[1:nrow(gis.results)],sp$n_2016[1:nrow(gis.results)],sp$n_2018[1:nrow(gis.results)],sp$n_2021[1:nrow(gis.results)])
    sp$mean=c(sp$m_2014[1:nrow(gis.results)],sp$m_2016[1:nrow(gis.results)],sp$m_2018[1:nrow(gis.results)],sp$m_2021[1:nrow(gis.results)])
    sp$success=round(sp$total*sp$mean/100,0)
    sp$ci.low=c(sp$ci.low_2014[1:nrow(gis.results)],sp$ci.low_2016[1:nrow(gis.results)],sp$ci.low_2018[1:nrow(gis.results)],sp$ci.low_2021[1:nrow(gis.results)])
    sp$ci.up=c(sp$ci.up_2014[1:nrow(gis.results)],sp$ci.up_2016[1:nrow(gis.results)],sp$ci.up_2018[1:nrow(gis.results)],sp$ci.up_2021[1:nrow(gis.results)])
    temp.cols=c('indicator','cluster','year','total','mean','success','ci.low','ci.up')
    sp=sp[,temp.cols]
    
    #------------------------------
    # Get layers for the maps
    #------------------------------
    cluster.centroid = varClustercentroid
    fokontany = varFokontany
    commune = varCommune
    villages = varVillages
    healthcare = varHealthcare
    ii=which(healthcare@data$LIB_INFRA=="CSB 2 Public") ; healthcare.csb2=healthcare[ii,]
    ii=which(healthcare@data$LIB_INFRA=="CSB 1 Public") ; healthcare.csb1=healthcare[ii,]
    roads = varRoads
    main.roads=roads[roads@data$Road_type=="Paved road",]
    sec.roads=roads[roads@data$Road_type=="Paved road 2" | roads@data$Road_type=="Non-paved road",]
    
    #-----------------------------------
    # Create grid with the shape of IFD
    #-----------------------------------
    F.grid <- function(MaCarte, lengt=100) 
    {
      MaCarte <- unionSpatialPolygons(MaCarte, ID = rep(0, times=length(MaCarte@polygons)))
      minx = bbox(MaCarte)[1,1];maxx = bbox(MaCarte)[1,2]
      miny = bbox(MaCarte)[2,1];maxy = bbox(MaCarte)[2,2]
      X <- seq(minx, maxx, length.out=lengt) 
      Y <- seq(miny, maxy, length.out=lengt)
      x <- rep(X, length(Y))
      y <- rep(Y, length(X))
      y <- sort(y, decreasing=F)
      # Construction de la grille des points limites par fronti?re
      grid.coords  <- data.frame("Longitude"=x, "Latitude"=y)
      #Preparation de la region de lissage
      grid.sp <- grid.coords
      coordinates(grid.sp) = ~ Longitude+Latitude
      proj4string(grid.sp)=proj4string(MaCarte)
      trouve <- over(grid.sp, MaCarte)
      ind <- which(trouve==1)
      grid.sp <- grid.sp[ind, ]
      gridded(grid.sp) <- TRUE
      grid.coords  <- as.data.frame(grid.sp)
      return(list("grid.coords"= grid.coords, "grid.sp"=grid.sp))
    }
    my.grid=F.grid(fokontany)
    my.grid.coords <- my.grid$grid.coords 
    my.grid.sp <- my.grid$grid.sp 
    
    #---------------------------------------
    # Estimate Bayesian Empirical Estimates
    #---------------------------------------
    sp$resI=NA
    # Need to do it by indicator and year
    for (temp.year in c(2014,2016,2018,2021)){
      pos=which(sp$year==temp.year)
      sp.temp=sp[pos,]
      
      # Get Bayesian empirical estimates
      pos.na=which(!is.na(sp.temp$total) & !sp.temp$total==0)
      pos.abs=pos[1]-1+pos.na
      sp.temp=sp.temp[pos.na,]
      res=EBest(sp.temp$success,sp.temp$total,family = 'binomial')
      
      # Create model
      sp$resI[pos.abs]=res$estmm
      
    }
    
    #----------------
    # Create the map  
    #----------------
    
    temp.ylab=ifelse(temp.var%in%c('child.diarrea','child.fever','child.ari','ind.sick', 'child.illness'),'Preval.','Access')
    temp.zmax=max(sp$resI, na.rm=T) ; temp.zmax=round(temp.zmax,2)
    temp.zmin=min(sp$resI, na.rm=T) ; temp.zmin=round(temp.zmin,2)
    
    # # List of data Z plot to RasterLayers
    # dt.z = list()
    
    # Add file details for saving the image
    par(mfrow=c(1,3),mar=c(1,1,1,1))
    for (temp.year in c(2014,2016,2018,2021)){
      # Subset information for the year
      sp.temp=sp[sp$year==temp.year,]
      # Plot blank and a warning if not enough data (<300 observations)
      if(all(is.na(sp.temp$total))){
        
        plot(fokontany)
        plot(commune,add = TRUE, lwd=2)
        lines(main.roads,col='black', lwd=5, lty=1) ; lines(main.roads,col='yellow', lwd=2, lty=1) ; lines(main.roads,col='black', lwd=1, lty=1)
        lines(sec.roads,col='black', lwd=3, lty=1) ; lines(sec.roads,col='yellow', lwd=1.5, lty=1)
        points(villages,pch=16,cex=0.3)
        points(healthcare.csb2,pch=3,col="darkblue",lwd=5) 
        points(healthcare.csb1,pch=3,col="blue",lwd=5) ; points(healthcare.csb1,pch=3,col="white",lwd=3) 
        text(x=510000,y=610000,temp.year, cex=3.5, col='darkred', font=4)
        text(x=520000,y=555000,'Not enough data', cex=5, col='darkred', font=4)
        if(temp.year==2016){text(x=530000,y=626000,toupper(temp.var), cex=3.5, col='black', font=4)}
      }
      #Plot normal map if we have data (>300 observations)
      else{
        # Add cluster centroid coordinates and convert into spatial object
        sp.temp=merge(cluster.centroid,sp.temp,by='cluster',all=T)
        xy=sp.temp[,c(2,3)]
        sp.temp <- SpatialPointsDataFrame(coords = xy, data = sp.temp)
        
        # Create model
        resI=cbind(sp.temp$resI,Longitude=coordinates(sp.temp)[,1],Latitude=coordinates(sp.temp)[,2])
        resI =as.data.frame(resI)
        names(resI)=c('temp.var',"Longitude","Latitude")
        resI=resI[!is.na(resI$temp.var),]
        m.gstat <- gstat(id ="temp.var", formula = temp.var ~ 1, locations = ~Longitude  + Latitude,	data =resI , nmax = 7, set = list(idp = .5))
        
        # Predict in the grid
        z=data.frame(predict(m.gstat, my.grid.coords))
        coordinates(z) <- c("Longitude", "Latitude") 
        gridded(z) <- TRUE 
        
        # # Add to list the value pixel to RasterLayer
        # pixelToRaster = raster(z, "temp.var.pred")
        # crs(pixelToRaster) = "+proj=longlat +datum=WGS84 +no_defs +ellps=WGS84 +towgs84=0,0,0"
        # #pixelToRaster <<- projectExtent(pixelToRaster, crs)
        # dt.z[[length(dt.z)+1]] = pixelToRaster
        
        # Create appropriate breaks for the color scale
        breaks <- seq(temp.zmin, temp.zmax,length.out=101)
        
        # plot the map and save it
        my.plot=image(z, col=rev(terrain.colors(100)),breaks=breaks)
        
        plot(fokontany, add=T)
        plot(commune,add = TRUE, lwd=2)
        lines(main.roads,col='black', lwd=5, lty=1) ; lines(main.roads,col='yellow', lwd=2, lty=1) ; lines(main.roads,col='black', lwd=1, lty=1)
        lines(sec.roads,col='black', lwd=3, lty=1) ; lines(sec.roads,col='yellow', lwd=1.5, lty=1)
        points(villages,pch=16,cex=0.3)
        points(healthcare.csb2,pch=3,col="darkblue",lwd=5) 
        points(healthcare.csb1,pch=3,col="blue",lwd=5) ; points(healthcare.csb1,pch=3,col="white",lwd=3) 
        text(x=510000,y=610000,temp.year, cex=3.5, col='black', font=4)
        if(temp.year==2016){text(x=530000,y=626000, "Geographic distribution", cex=3, col='black', font=4)} #plot.label
      }
    }
    
    # # Assined to variable global
    # assign("data.raster", dt.z , envir=.GlobalEnv)
    # 
    # print(dt.z)
    
    # Add legend to the right of third plot 
    x = c(545000, 550000, 550000, 545000)
    y = c(500000, 540000, 540000, 500000)
    legend.gradient(cbind(x, y), cols = rev(terrain.colors(100)), title = toupper(temp.ylab), cex=1.5, limits = c(temp.zmin,temp.zmax))
    
  } else {
    
    #-------------------------------------
    # Create a ggplot compatible database
    #-------------------------------------
    sp=rbind(gis.results,gis.results,gis.results)
    sp$year=rep(c(2014,2016,2018),each=nrow(gis.results)) ; sp$year=as.factor(sp$year)
    sp$total=c(sp$n_2014[1:nrow(gis.results)],sp$n_2016[1:nrow(gis.results)],sp$n_2018[1:nrow(gis.results)])
    sp$mean=c(sp$m_2014[1:nrow(gis.results)],sp$m_2016[1:nrow(gis.results)],sp$m_2018[1:nrow(gis.results)])
    sp$success=round(sp$total*sp$mean/100,0)
    sp$ci.low=c(sp$ci.low_2014[1:nrow(gis.results)],sp$ci.low_2016[1:nrow(gis.results)],sp$ci.low_2018[1:nrow(gis.results)])
    sp$ci.up=c(sp$ci.up_2014[1:nrow(gis.results)],sp$ci.up_2016[1:nrow(gis.results)],sp$ci.up_2018[1:nrow(gis.results)])
    temp.cols=c('indicator','cluster','year','total','mean','success','ci.low','ci.up')
    sp=sp[,temp.cols]
    
    #------------------------------
    # Get layers for the maps
    #------------------------------
    cluster.centroid = varClustercentroid
    fokontany = varFokontany
    commune = varCommune
    villages = varVillages
    healthcare = varHealthcare
    ii=which(healthcare@data$LIB_INFRA=="CSB 2 Public") ; healthcare.csb2=healthcare[ii,]
    ii=which(healthcare@data$LIB_INFRA=="CSB 1 Public") ; healthcare.csb1=healthcare[ii,]
    roads = varRoads
    main.roads=roads[roads@data$Road_type=="Paved road",]
    sec.roads=roads[roads@data$Road_type=="Paved road 2" | roads@data$Road_type=="Non-paved road",]
    
    #-----------------------------------
    # Create grid with the shape of IFD
    #-----------------------------------
    F.grid <- function(MaCarte, lengt=100) 
    {
      MaCarte <- unionSpatialPolygons(MaCarte, ID = rep(0, times=length(MaCarte@polygons)))
      minx = bbox(MaCarte)[1,1];maxx = bbox(MaCarte)[1,2]
      miny = bbox(MaCarte)[2,1];maxy = bbox(MaCarte)[2,2]
      X <- seq(minx, maxx, length.out=lengt) 
      Y <- seq(miny, maxy, length.out=lengt)
      x <- rep(X, length(Y))
      y <- rep(Y, length(X))
      y <- sort(y, decreasing=F)
      # Construction de la grille des points limites par fronti?re
      grid.coords  <- data.frame("Longitude"=x, "Latitude"=y)
      #Preparation de la region de lissage
      grid.sp <- grid.coords
      coordinates(grid.sp) = ~ Longitude+Latitude
      proj4string(grid.sp)=proj4string(MaCarte)
      trouve <- over(grid.sp, MaCarte)
      ind <- which(trouve==1)
      grid.sp <- grid.sp[ind, ]
      gridded(grid.sp) <- TRUE
      grid.coords  <- as.data.frame(grid.sp)
      return(list("grid.coords"= grid.coords, "grid.sp"=grid.sp))
    }
    my.grid=F.grid(fokontany)
    my.grid.coords <- my.grid$grid.coords 
    my.grid.sp <- my.grid$grid.sp 
    
    #---------------------------------------
    # Estimate Bayesian Empirical Estimates
    #---------------------------------------
    sp$resI=NA
    # Need to do it by indicator and year
    for (temp.year in c(2014,2016,2018)){
      pos=which(sp$year==temp.year)
      sp.temp=sp[pos,]
      
      # Get Bayesian empirical estimates
      pos.na=which(!is.na(sp.temp$total) & !sp.temp$total==0)
      pos.abs=pos[1]-1+pos.na
      sp.temp=sp.temp[pos.na,]
      res=EBest(sp.temp$success,sp.temp$total,family = 'binomial')
      
      # Create model
      sp$resI[pos.abs]=res$estmm
    }
    
    #----------------
    # Create the map  
    #----------------
    
    temp.ylab=ifelse(temp.var%in%c('child.diarrea','child.fever','child.ari','ind.sick', 'child.illness'),'Preval.','Access')
    temp.zmax=max(sp$resI, na.rm=T) ; temp.zmax=round(temp.zmax,2)
    temp.zmin=min(sp$resI, na.rm=T) ; temp.zmin=round(temp.zmin,2)
    
    # # List of data Z plot to RasterLayers
    # dt.z = list()
    
    # Add file details for saving the image
    par(mfrow=c(1,3),mar=c(1,1,1,1))
    for (temp.year in c(2014,2016,2018)){
      # Subset information for the year
      sp.temp=sp[sp$year==temp.year,]
      # Plot blank and a warning if not enough data (<300 observations)
      if(all(is.na(sp.temp$total))){
        
        plot(fokontany)
        plot(commune,add = TRUE, lwd=2)
        lines(main.roads,col='black', lwd=5, lty=1) ; lines(main.roads,col='yellow', lwd=2, lty=1) ; lines(main.roads,col='black', lwd=1, lty=1)
        lines(sec.roads,col='black', lwd=3, lty=1) ; lines(sec.roads,col='yellow', lwd=1.5, lty=1)
        points(villages,pch=16,cex=0.3)
        points(healthcare.csb2,pch=3,col="darkblue",lwd=5) 
        points(healthcare.csb1,pch=3,col="blue",lwd=5) ; points(healthcare.csb1,pch=3,col="white",lwd=3) 
        text(x=510000,y=610000,temp.year, cex=3.5, col='darkred', font=4)
        text(x=520000,y=555000,'Not enough data', cex=5, col='darkred', font=4)
        if(temp.year==2016){text(x=530000,y=626000,toupper(temp.var), cex=3.5, col='black', font=4)}
      }
      #Plot normal map if we have data (>300 observations)
      else{
        # Add cluster centroid coordinates and convert into spatial object
        sp.temp=merge(cluster.centroid,sp.temp,by='cluster',all=T)
        xy=sp.temp[,c(2,3)]
        sp.temp <- SpatialPointsDataFrame(coords = xy, data = sp.temp)
        
        # Create model
        resI=cbind(sp.temp$resI,Longitude=coordinates(sp.temp)[,1],Latitude=coordinates(sp.temp)[,2])
        resI =as.data.frame(resI)
        names(resI)=c('temp.var',"Longitude","Latitude")
        resI=resI[!is.na(resI$temp.var),]
        m.gstat <- gstat(id ="temp.var", formula = temp.var ~ 1, locations = ~Longitude  + Latitude,	data =resI , nmax = 7, set = list(idp = .5))
        
        # Predict in the grid
        z=data.frame(predict(m.gstat, my.grid.coords))
        coordinates(z) <- c("Longitude", "Latitude") 
        gridded(z) <- TRUE 
        
        # # Add to list the value pixel to RasterLayer
        # pixelToRaster = raster(z, "temp.var.pred")
        # crs(pixelToRaster) = "+proj=longlat +datum=WGS84 +no_defs +ellps=WGS84 +towgs84=0,0,0"
        # #pixelToRaster <<- projectExtent(pixelToRaster, crs)
        # dt.z[[length(dt.z)+1]] = pixelToRaster
        
        # Create appropriate breaks for the color scale
        breaks <- seq(temp.zmin, temp.zmax,length.out=101)
        
        # plot the map and save it
        my.plot=image(z, col=rev(terrain.colors(100)),breaks=breaks)
        
        plot(fokontany, add=T)
        plot(commune,add = TRUE, lwd=2)
        lines(main.roads,col='black', lwd=5, lty=1) ; lines(main.roads,col='yellow', lwd=2, lty=1) ; lines(main.roads,col='black', lwd=1, lty=1)
        lines(sec.roads,col='black', lwd=3, lty=1) ; lines(sec.roads,col='yellow', lwd=1.5, lty=1)
        points(villages,pch=16,cex=0.3)
        points(healthcare.csb2,pch=3,col="darkblue",lwd=5) 
        points(healthcare.csb1,pch=3,col="blue",lwd=5) ; points(healthcare.csb1,pch=3,col="white",lwd=3) 
        text(x=510000,y=610000,temp.year, cex=3.5, col='black', font=4)
        if(temp.year==2016){text(x=530000,y=626000, "Geographic distribution", cex=3, col='black', font=4)} #plot.label
      }
    }
    
    # # Assined to variable global
    # assign("data.raster", dt.z , envir=.GlobalEnv)
    # 
    # print(dt.z)
    
    # Add legend to the right of third plot 
    x = c(545000, 550000, 550000, 545000)
    y = c(500000, 540000, 540000, 500000)
    legend.gradient(cbind(x, y), cols = rev(terrain.colors(100)), title = toupper(temp.ylab), cex=1.5, limits = c(temp.zmin,temp.zmax))
    
  }
  
}

#-----------------------
# PLOT: Commune results
#-----------------------
commune.plot=function(temp.var, label.translation, yearData){
  library(ggplot2);
  
  if (yearData == 2020) {
    
    # Transform commune data for ggplot2
    commune=rbind(commune.results,commune.results,commune.results,commune.results)
    commune$year=rep(c(2014,2016,2018,2021),each=nrow(commune.results)) ; commune$year=as.factor(commune$year)
    commune$mean=c(commune$m_2014[1:nrow(commune.results)],commune$m_2016[1:nrow(commune.results)],commune$m_2018[1:nrow(commune.results)],commune$m_2021[1:nrow(commune.results)])
    commune$ci.low=c(commune$ci.low_2014[1:nrow(commune.results)],commune$ci.low_2016[1:nrow(commune.results)],commune$ci.low_2018[1:nrow(commune.results)],commune$ci.low_2021[1:nrow(commune.results)])
    commune$ci.up=c(commune$ci.up_2014[1:nrow(commune.results)],commune$ci.up_2016[1:nrow(commune.results)],commune$ci.up_2018[1:nrow(commune.results)],commune$ci.up_2021[1:nrow(commune.results)])
    
    
  } else {
    
    # Transform commune data for ggplot2
    commune=rbind(commune.results,commune.results,commune.results)
    commune$year=rep(c(2014,2016,2018),each=nrow(commune.results)) ; commune$year=as.factor(commune$year)
    commune$mean=c(commune$m_2014[1:nrow(commune.results)],commune$m_2016[1:nrow(commune.results)],commune$m_2018[1:nrow(commune.results)])
    commune$ci.low=c(commune$ci.low_2014[1:nrow(commune.results)],commune$ci.low_2016[1:nrow(commune.results)],commune$ci.low_2018[1:nrow(commune.results)])
    commune$ci.up=c(commune$ci.up_2014[1:nrow(commune.results)],commune$ci.up_2016[1:nrow(commune.results)],commune$ci.up_2018[1:nrow(commune.results)])
    
  }
  
  temp.cols=c('indicator','commune','year','mean','ci.low','ci.up')
  commune=commune[,temp.cols]
  # Put commune names in same order as in the database
  commune$commune=c('AMBOHIMANGA DU SUD','ANALAMPASINA','ANDRORANGAVOLA','ANTARETRA','ANTSINDRA','FASINTSARA','MAROHARATRA','MAROTOKO','IFANADIANA','KELILALINA','RANOMAFANA','TSARATANANA','AMBOHIMIERA')
  commune$commune=as.factor(commune$commune)
  
  # Plot the graph
  temp.ylab=ifelse(temp.var%in%c('child.diarrea','child.fever','child.ari','ind.sick', 'child.illness'),'Prevalence','Health Care access')
  
  if (temp.ylab == "Health Care access") {
    temp.ylab = label.translation$plot.title.y1.labs
  } else if(temp.ylab == "Prevalence") {
    temp.ylab = label.translation$plot.title.y2.labs
  }
  
  pd=position_dodge()
  commune.plot=ggplotly(ggplot(commune,aes(x=commune,y=mean,fill=year, text = paste0(label.translation$plot.title.ciLow.labs, " : ", ci.low, "<br>",
                                                                                     label.translation$plot.title.ciUp.labs, " : ", ci.up, "<br>",
                                                                                     label.translation$plot.title.commune.labs, " : ", commune, "<br>",
                                                                                     label.translation$plot.title.mean.labs ," : ", mean, "<br>",
                                                                                     label.translation$plot.title.year.labs, " : ", year, "<br>"))) +
                          geom_bar(stat="identity", position=pd)+
                          scale_fill_brewer(palette="Paired")+
                          geom_errorbar(aes(ymin=ci.low,ymax=ci.up), 
                                        width=0.2,size=0.25,colour='grey',position=position_dodge(.9)) +
                          labs(x='',y=temp.ylab, title=label.translation$plot.title.commune) + theme(axis.text.x = element_text(angle = -45 , hjust = 1), 
                                                                                                     plot.title = element_text(hjust = 0.5),
                                                                                                     legend.title = element_blank(),
                                                                                                     #axis.text.x = element_text(angle = 45, hjust = 1)
                                                                                                     axis.ticks.x = element_blank(),
                                                                                                     legend.position = 'top' ), tooltip= c("text") ) %>%
    layout(legend = list(
      orientation = "h"
    )
    )
  
  commune.plot
  
}