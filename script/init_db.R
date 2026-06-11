# Load datasets RDS et loop pour extracter les données
variableIndicators <- readRDS("./data/rds/indicateurs/variableIndicators.rds")
filename <- readRDS("./data/rds/indicateurs/filenameRDS.rds")

# Importation les données .RDS dans un dossier
for (nameRds in filename) {
  labelName <- readRDS(paste0("./data/rds/indicateurs/", nameRds, ".rds"))
  assign(nameRds, labelName, envir=.GlobalEnv)
}

# Non des fichiers à importer Shapefile Indicateurs
nameFileIndicateurs <- list(cluster.centroid="./data/information/ClusterCentroidsWGS84.rds", 
                            fokontany="./data/information/Limite_FKT_Distr_IfanadianaWGS84.rds", 
                            commune="./data/information/Limite_Com_Distr_IfanadianaWGS84.rds", 
                            villages="./data/information/Localite_Distr_IfanadianaWGS84.rds", 
                            healthcare="./data/information/Centre_de_sante_IfanadianaWGS84.rds", 
                            roads="./data/information/Ifanadiana_roads_projectedWGS84_2.rds")
class(nameFileIndicateurs)

# Lire les données à importer pour l'indicateurs
varLabelsData <- c("varClustercentroid", "varFokontany", "varCommune", 
                   "varVillages", "varHealthcare", "varRoads")
exists.m <- function(x) { all(sapply(x, exists)) }
if (!exists.m(varLabelsData)) {
  
  varClustercentroid <<- readRDS(nameFileIndicateurs$cluster.centroid)
  varFokontany <<- readRDS(nameFileIndicateurs$fokontany)
  varCommune <<- readRDS(nameFileIndicateurs$commune)
  varVillages <<- readRDS(nameFileIndicateurs$villages)
  varHealthcare <<- readRDS(nameFileIndicateurs$healthcare)
  varRoads <<- readRDS(nameFileIndicateurs$roads)
  
}

# Importation de données moratlitées
mortality <- readRDS("./data/rds/indicateurs/Mortality_estimates_for_graph.rds")
mortality.table <- readRDS("./data/rds/indicateurs/mortalityTable.rds")
mortality$Indicator <- factor(mortality$Indicator, levels(mortality$Indicator)[c(3,1,2)])
composite.df <- readRDS("./data/rds/indicateurs/composite.rds")

# Lancer le script fonction des indicateurs 
source("./script/fonctions.R")

# Recuperation données sous format liste
r.db.list <- function(temp.var, year) { 
  #print(temp.var); print(year);
  db.list <<- select.database(temp.var)
  
  # Renommer une colonne 'qhcommune' à 'qwcommune'
  if("qhcommune" %in% colnames(db.list[["temp.2014"]][["variables"]]) | 
     "qhcommune" %in% colnames(db.list[["temp.2016"]][["variables"]]) |
     "qhcommune" %in% colnames(db.list[["temp.2018"]][["variables"]]) |
     "qhcommune" %in% colnames(db.list[["temp.2021"]][["variables"]]) ){
    
    names(db.list[["temp.2014"]][["variables"]])[names(db.list[["temp.2014"]][["variables"]])=="qhcommune"] <<- "qwcommune"
    names(db.list[["temp.2016"]][["variables"]])[names(db.list[["temp.2016"]][["variables"]])=="qhcommune"] <<- "qwcommune"
    names(db.list[["temp.2018"]][["variables"]])[names(db.list[["temp.2018"]][["variables"]])=="qhcommune"] <<- "qwcommune"
    names(db.list[["temp.2021"]][["variables"]])[names(db.list[["temp.2021"]][["variables"]])=="qhcommune"] <<- "qwcommune"
    
  }
  
  # Missing column 'sought.treatment', 'consultation.csb', 'consultation.public' in data 2014 - ind.2014
  if (temp.var == 'sought.treatment' & 'sought.treatment' %in% names(db.list[["temp.2014"]][["variables"]]) == FALSE) {
    db.list[["temp.2014"]][["variables"]]$sought.treatment <<- NA
  }
  if (temp.var == 'consultation.csb' & 'consultation.csb' %in% names(db.list[["temp.2014"]][["variables"]]) == FALSE) {
    db.list[["temp.2014"]][["variables"]]$consultation.csb <<- NA
  }
  if (temp.var == 'consultation.public' & 'consultation.public' %in% names(db.list[["temp.2014"]][["variables"]]) == FALSE) {
    db.list[["temp.2014"]][["variables"]]$consultation.public <<- NA
  }
  
  # Missing column 'breastfeeding' in data 2021 - women.2021
  if (temp.var == 'breastfeeding' & 'breastfeeding' %in% names(db.list[["temp.2021"]][["variables"]]) == FALSE) {
    db.list[["temp.2021"]][["variables"]]$breastfeeding <<- NA
  }
  
  # Données à utiliser pour la visualisation de l'I-HOPE
  if (year == 2018) {
    db.list <<- db.list[c(1:3,5)] #data 2014,2016 et 2018
  }
  
  temp.lab <<- as.formula(paste('~',temp.var,sep=''))
  plot.label <<- indicator.labels[which(coverage.indicators==temp.var)]
  
}

# Initialisation function plot1
r.ifd.plot <- function(temp.var, lang.translation, composite, year) { 
  
  # Nettoyer le dataframe
  ifd.results[] <<- NA; catch.results[] <<- NA
  
  if (year== 2020) {
    
    # Ajouter d'autres colonnes -> ifd.results
    if (ncol(ifd.results)==15) {
      ifd.2021 <<- c("n_2021","m_2021","ci.low_2021","ci.up_2021", names(ifd.results)[14:15])
      ifd.results <<- cbind(ifd.results[, 1:13], setNames( lapply(ifd.2021, function(x) x=as.numeric(NA)), ifd.2021) )
    }
    
    # Ajouter d'autres colonnes -> catch.results
    if (ncol(catch.results)==25) {
      catch.2021 <<- c("n_2021","m_2021","ci.low_2021","ci.up_2021","dif_2021","p-val_2021" , names(catch.results)[21:25])
      catch.results <<- cbind(catch.results[, 1:20], setNames( lapply(catch.2021, function(x) x=as.numeric(NA)), catch.2021) )
    }
    
    if (composite == FALSE) {
      
      r.db.list(temp.var, year)
      
      # Remove unnecessary objects
      #rm(ind.2014,house.2014,women.2014,children.2014,ind.2016,house.2016,women.2016,children.2016,malnut.2014,malnut.2016,ind.2018,house.2018,women.2018,children.2018,malnut.2018,
      #children.did,house.did,ind.did,women.did,hh.info,children.info,ind.info,women.info,ii,jj)
      
      #-------------------------
      # A. Ifanadiana 2014-2016 
      #-------------------------
      ifd.results[1,1] <<- temp.var
      
      verif.ifd <<- svymean(temp.lab, design=db.list$temp.2014, keep.var=T, na.rm=T)[1]
      if (verif.ifd==0) {
        
        # Estimate values for 2014 
        ifd.results[1,2] <<- svytotal(~effectif, design=db.list$temp.2014, keep.var=F, na.rm=T)     # 'n_2014'
        ifd.results[1,3:5] <<- NA
        
      }else{
        
        # Estimate values for 2014 
        ifd.results[1,2] <<- svytotal(~effectif, design=db.list$temp.2014, keep.var=F, na.rm=T)     # 'n_2014'
        ifd.results[1,3] <<- svymean(temp.lab, design=db.list$temp.2014, keep.var=T, na.rm=T)       # 'm_2014'
        ifd.results[1,4:5] <<- confint(svymean(temp.lab, design=db.list$temp.2014, keep.var=T, na.rm=T))   # 'ci.low_2014' 'ci.up_2014'
        
      }
      
      # Estimate values for 2016
      ifd.results[1,6] <<- svytotal(~effectif, design=db.list$temp.2016, keep.var=F, na.rm=T)     # 'n_2016'
      ifd.results[1,7] <<- svymean(temp.lab, design=db.list$temp.2016, keep.var=T, na.rm=T)       # 'm_2016'
      ifd.results[1,8:9] <<- confint(svymean(temp.lab, design=db.list$temp.2016, keep.var=T, na.rm=T))   # 'ci.low_2016' 'ci.up_2016'
      
      # Estimate values for 2018
      ifd.results[1,10] <<- svytotal(~effectif, design=db.list$temp.2018, keep.var=F, na.rm=T)     # 'n_2018'
      ifd.results[1,11] <<- svymean(temp.lab, design=db.list$temp.2018, keep.var=T, na.rm=T)       # 'm_2018'
      ifd.results[1,12:13] <<- confint(svymean(temp.lab, design=db.list$temp.2018, keep.var=T, na.rm=T))   # 'ci.low_2018' 'ci.up_2018'
      
      # print(is.object(svymean(temp.lab, design=db.list$temp.2021, keep.var=T, na.rm=T)))
      if (svymean(temp.lab, design=db.list$temp.2021, keep.var=T, na.rm=T)[1]==0) {
        
        # Estimate values for 2021
        ifd.results[1,14] <<- svytotal(~effectif, design=db.list$temp.2021, keep.var=F, na.rm=T)     # 'n_2021'
        ifd.results[1,15:17] <<- NA
        
        # Estimate values for trends 2014-2018
        ifd.results[1,18] <<- ifd.results[1,11]-ifd.results[1,3]                              # 'trends_abs'
        ifd.results[1,19] <<- (ifd.results[1,11]-ifd.results[1,3])/ifd.results[1,3]           # 'trends_rel'
        
      } else {
        
        # Estimate values for 2021
        ifd.results[1,14] <<- svytotal(~effectif, design=db.list$temp.2021, keep.var=F, na.rm=T)     # 'n_2021'
        ifd.results[1,15] <<- svymean(temp.lab, design=db.list$temp.2021, keep.var=T, na.rm=T)       # 'm_2021'
        ifd.results[1,16:17] <<- confint(svymean(temp.lab, design=db.list$temp.2021, keep.var=T, na.rm=T))   # 'ci.low_2021' 'ci.up_2021'
        
        if (verif.ifd==0) {
          # Estimate values for trends 2016-2021
          ifd.results[1,18] <<- ifd.results[1,15]-ifd.results[1,7]                              # 'trends_abs'
          ifd.results[1,19] <<- (ifd.results[1,15]-ifd.results[1,7])/ifd.results[1,7]           # 'trends_rel'
        } else {
          # Estimate values for trends 2014-2021
          ifd.results[1,18] <<- ifd.results[1,15]-ifd.results[1,3]                              # 'trends_abs'
          ifd.results[1,19] <<- (ifd.results[1,15]-ifd.results[1,3])/ifd.results[1,3]           # 'trends_rel'
        }
        
      }
      
      # Improve database
      ifd.results[,2:ncol(ifd.results)] <<- as.data.frame(lapply(ifd.results[,2:ncol(ifd.results)], as.numeric))
      ifd.results[,c('n_2014','n_2016','n_2018','n_2021')] <<- round(ifd.results[,c('n_2014','n_2016','n_2018','n_2021')],0)
      ifd.results[,c('m_2014','ci.low_2014', 'ci.up_2014', 'm_2016','ci.low_2016', 'ci.up_2016', 'm_2018','ci.low_2018', 'ci.up_2018', 'm_2021','ci.low_2021', 'ci.up_2021','trends_abs','trends_rel')] <<- 100*round(ifd.results[,c('m_2014','ci.low_2014', 'ci.up_2014', 'm_2016','ci.low_2016', 'ci.up_2016', 'm_2018','ci.low_2018', 'ci.up_2018', 'm_2021','ci.low_2021', 'ci.up_2021','trends_abs','trends_rel')],4)
      ifd.results[ifd.results$indicator=='sought.treatment'|ifd.results$indicator=='consultation.csb'|ifd.results$indicator=='consultation.public',c('n_2014', 'm_2014', 'ci.low_2014', 'ci.up_2014','trends_rel','trends_abs')] <<- NA      #remove made up values 
      
      #-------------------------------
      # B. Catchment Trends 2014-2016
      #-------------------------------
      catch.results[c(1,2),1] <<- temp.var
      catch.results[c(1,2),2] <<- svyby(~effectif, by=~intervention, design=db.list$temp.2014, FUN=svytotal, keep.var=T, na.rm=T)$ intervention
      
      verif.catch <<- sum(as.numeric(coef(svyby(temp.lab, by=~intervention, design=db.list$temp.2014, FUN=svymean, keep.var=T, na.rm=T))[1:2]))
      if ( verif.catch == 0) { 
        
        # Estimate values for 2014 
        catch.results[c(1,2),3] <<- coef(svyby(~effectif, by=~intervention, design=db.list$temp.2014, FUN=svytotal, keep.var=T, na.rm=T))   # 'n_2014'
        catch.results[c(1,2),4:8] <<- NA
        
      }else {
        
        # Estimate values for 2014 
        catch.results[c(1,2),3] <<- coef(svyby(~effectif, by=~intervention, design=db.list$temp.2014, FUN=svytotal, keep.var=T, na.rm=T))   # 'n_2014'
        catch.results[c(1,2),4] <<- coef(svyby(temp.lab, by=~intervention, design=db.list$temp.2014, FUN=svymean, keep.var=T, na.rm=T))     # 'm_2014'
        catch.results[c(1,2),5:6] <<- confint(svyby(temp.lab, by=~intervention, design=db.list$temp.2014, FUN=svymean, keep.var=T, na.rm=T))       # 'ci.low_2014' 'ci.up_2014'
        catch.results[2,7] <<- catch.results[1,4]-catch.results[2,4]                                                     # 'dif_2014'
        
        # Estimate p-value of the 2014 difference with a Chi2 test
        temp.formula <<- as.formula(paste('~',temp.var,'+','intervention',sep=''))
        catch.results[2,8] <<- svychisq(temp.formula,design=db.list$temp.2014)$p.value
        
      }
      
      # Estimate values for 2016
      catch.results[c(1,2),9] <<- coef(svyby(~effectif, by=~intervention, design=db.list$temp.2016, FUN=svytotal, keep.var=T, na.rm=T))    # 'n_2016'
      catch.results[c(1,2),10] <<- coef(svyby(temp.lab, by=~intervention, design=db.list$temp.2016, FUN=svymean, keep.var=T, na.rm=T))      # 'm_2016'
      catch.results[c(1,2),11:12] <<- confint(svyby(temp.lab, by=~intervention, design=db.list$temp.2016, FUN=svymean, keep.var=T, na.rm=T))       # 'ci.low_2016' 'ci.up_2016'
      catch.results[2,13] <<- catch.results[1,10]-catch.results[2,10]                                                     # 'dif_2016'
      
      # Estimate p-value of the 2016 difference with a Chi2 test
      temp.formula <<- as.formula(paste('~',temp.var,'+','intervention',sep=''))
      catch.results[2,14] <<- svychisq(temp.formula,design=db.list$temp.2016)$p.value
      
      # Estimate values for 2018
      catch.results[c(1,2),15] <<- coef(svyby(~effectif, by=~intervention, design=db.list$temp.2018, FUN=svytotal, keep.var=T, na.rm=T))    # 'n_2018'
      catch.results[c(1,2),16] <<- coef(svyby(temp.lab, by=~intervention, design=db.list$temp.2018, FUN=svymean, keep.var=T, na.rm=T))      # 'm_2018'
      catch.results[c(1,2),17:18] <<- confint(svyby(temp.lab, by=~intervention, design=db.list$temp.2018, FUN=svymean, keep.var=T, na.rm=T))       # 'ci.low_2018' 'ci.up_2018'
      catch.results[2,19] <<- catch.results[1,16]-catch.results[2,16]                                                     # 'dif_2018'
      
      # Estimate p-value of the 2018 difference with a Chi2 test
      temp.formula <<- as.formula(paste('~',temp.var,'+','intervention',sep=''))
      catch.results[2,20] <<- svychisq(temp.formula,design=db.list$temp.2018)$p.value
      
      if (sum(as.numeric(coef(svyby(temp.lab, by=~intervention, design=db.list$temp.2021, FUN=svymean, keep.var=T, na.rm=T))[1:2])) == 0) {
        
        # Estimate values for 2021
        catch.results[c(1,2),21] <<- coef(svyby(~effectif, by=~intervention, design=db.list$temp.2021, FUN=svytotal, keep.var=T, na.rm=T))    # 'n_2021'
        catch.results[c(1,2),22:26] <<- NA
        
        # Estimate values for trends 2014-2018
        catch.results[c(1,2),27] <<- (catch.results[c(1,2),16]-catch.results[c(1,2),4])/catch.results[c(1,2),4]   # 'trends_rel'
        catch.results[c(1,2),28] <<- catch.results[c(1,2),16]-catch.results[c(1,2),4]                                   # 'trends_abs'
        catch.results[2,29] <<- catch.results[1,28]-catch.results[2,28] # 'dif.in.dif(man)'
        
      }else {
        
        # Estimate values for 2021
        catch.results[c(1,2),21] <<- coef(svyby(~effectif, by=~intervention, design=db.list$temp.2021, FUN=svytotal, keep.var=T, na.rm=T))    # 'n_2021'
        catch.results[c(1,2),22] <<- coef(svyby(temp.lab, by=~intervention, design=db.list$temp.2021, FUN=svymean, keep.var=T, na.rm=T))      # 'm_2021'
        catch.results[c(1,2),23:24] <<- confint(svyby(temp.lab, by=~intervention, design=db.list$temp.2021, FUN=svymean, keep.var=T, na.rm=T))       # 'ci.low_2021' 'ci.up_2021'
        catch.results[2,25] <<- catch.results[1,22]-catch.results[2,22]                                                     # 'dif_2021'
        
        # Estimate p-value of the 2021 difference with a Chi2 test
        temp.formula <<- as.formula(paste('~',temp.var,'+','intervention',sep=''))
        catch.results[2,26] <<- svychisq(temp.formula,design=db.list$temp.2021)$p.value
        
        if (verif.catch == 0) {
          
          # Estimate values for trends 2016-2021
          catch.results[c(1,2),27] <<- (catch.results[c(1,2),22]-catch.results[c(1,2),10])/catch.results[c(1,2),10]   # 'trends_rel'
          catch.results[c(1,2),28] <<- catch.results[c(1,2),22]-catch.results[c(1,2),10]                                   # 'trends_abs'
          catch.results[2,29] <<- catch.results[1,28]-catch.results[2,28] # 'dif.in.dif(man)'
          
        } else {
          
          # Estimate values for trends 2014-2021
          catch.results[c(1,2),27] <<- (catch.results[c(1,2),22]-catch.results[c(1,2),4])/catch.results[c(1,2),4]   # 'trends_rel'
          catch.results[c(1,2),28] <<- catch.results[c(1,2),22]-catch.results[c(1,2),4]                                   # 'trends_abs'
          catch.results[2,29] <<- catch.results[1,28]-catch.results[2,28] # 'dif.in.dif(man)'
          
        }
        
      }
      
      # Perform difference in differences
      if (temp.var %in% child.vacc | temp.var %in% child.vitA  | temp.var %in% child.disease | temp.var %in% maternal.care | temp.var %in% co.coverage |temp.var %in% infant.breastf){
        temp.formula <<- as.formula(paste(temp.var,'~qwannee+intervention+qwannee*intervention'))}else{
          temp.formula <<- as.formula(paste(temp.var,'~qhannee+intervention+qhannee*intervention'))
        }
      m1 <<- svyglm(temp.formula, design=db.list$temp.did, family=gaussian)
      catch.results[2,30] <<- summary(m1)$coefficients[4,1] # 'dif.in.dif(coef)': Coefficient of Difference-in-Differences comparison (CHANGE IF WE ADD CONTROL VARIABLES)
      catch.results[2,31] <<- summary(m1)$coefficients[4,4] # 'p-val_did': p-value of Difference-in-Differences comparison
      
      # Improve database
      catch.results[,3:ncol(catch.results)] <<- as.data.frame(lapply(catch.results[,3:ncol(catch.results)], as.numeric))
      catch.results[,c('n_2014','n_2016','n_2018', 'n_2021')] <<- round(catch.results[,c('n_2014','n_2016','n_2018', 'n_2021')],0)
      catch.results[,c('p-val_2014','p-val_2016','p-val_2018','p-val_2021','p-val_did')] <<- round(catch.results[,c('p-val_2014','p-val_2016','p-val_2018','p-val_2021','p-val_did')],3)
      catch.results[,c('m_2014','ci.low_2014', 'ci.up_2014', 'dif_2014','m_2016','ci.low_2016', 'ci.up_2016','dif_2016','m_2018','ci.low_2018', 'ci.up_2018','dif_2018','m_2021','ci.low_2021', 'ci.up_2021','dif_2021','trends_abs','dif.in.dif(man)','dif.in.dif(coef)','trends_rel')] <<- 100*round(catch.results[,c('m_2014','ci.low_2014', 'ci.up_2014', 'dif_2014','m_2016','ci.low_2016', 'ci.up_2016','dif_2016','m_2018','ci.low_2018', 'ci.up_2018','dif_2018','m_2021','ci.low_2021', 'ci.up_2021','dif_2021','trends_abs','dif.in.dif(man)','dif.in.dif(coef)','trends_rel')],4)
      catch.results[catch.results$indicator=='sought.treatment'|catch.results$indicator=='consultation.csb'|catch.results$indicator=='consultation.public',c('n_2014', 'm_2014', 'ci.low_2014', 'ci.up_2014', 'dif_2014', 'p-val_2014','trends_rel','trends_abs','dif.in.dif(man)')] <<- NA      #remove made up values 
      
      if(lang.translation == "France"){
        catch.results$catchment <<- ifelse(catch.results$catchment %in% 'Inside Catchment', "Zone d’intervention ", "Hors zone d’intervention")
      }
      
    }else{
      
      ifd.results[, c(3,7,11,15,19,18)] <<- composite.df[composite.df$Type_of_result=="District of Ifanadiana", c(4:8)]
      catch.results[, c(2,4,10,16,22,27:28)] <<- composite.df[composite.df$Type_of_result=="By intervention area", c(3,4:8)]
      
      if(lang.translation == "France"){
        catch.results$catchment <<- ifelse(catch.results$catchment %in% 'Inside Catchment', "Zone d’intervention ", "Hors zone d’intervention")
      }
      
    }
    
  } else {
    
    if (composite == FALSE) {
      
      r.db.list(temp.var, year)
      
      # Remove unnecessary objects
      #rm(ind.2014,house.2014,women.2014,children.2014,ind.2016,house.2016,women.2016,children.2016,malnut.2014,malnut.2016,ind.2018,house.2018,women.2018,children.2018,malnut.2018,
      #children.did,house.did,ind.did,women.did,hh.info,children.info,ind.info,women.info,ii,jj)
      
      #-------------------------
      # A. Ifanadiana 2014-2016 
      #-------------------------
      ifd.results[1,1] <<- temp.var
      # Estimate values for 2014 
      ifd.results[1,2] <<- svytotal(~effectif, design=db.list$temp.2014, keep.var=F, na.rm=T)     # 'n_2014'
      ifd.results[1,3] <<- svymean(temp.lab, design=db.list$temp.2014, keep.var=T, na.rm=T)       # 'm_2014'
      ifd.results[1,4:5] <<- confint(svymean(temp.lab, design=db.list$temp.2014, keep.var=T, na.rm=T))   # 'ci.low_2014' 'ci.up_2014'
      
      # Estimate values for 2016
      ifd.results[1,6] <<- svytotal(~effectif, design=db.list$temp.2016, keep.var=F, na.rm=T)     # 'n_2016'
      ifd.results[1,7] <<- svymean(temp.lab, design=db.list$temp.2016, keep.var=T, na.rm=T)       # 'm_2016'
      ifd.results[1,8:9] <<- confint(svymean(temp.lab, design=db.list$temp.2016, keep.var=T, na.rm=T))   # 'ci.low_2016' 'ci.up_2016'
      
      # Estimate values for 2018
      ifd.results[1,10] <<- svytotal(~effectif, design=db.list$temp.2018, keep.var=F, na.rm=T)     # 'n_2018'
      ifd.results[1,11] <<- svymean(temp.lab, design=db.list$temp.2018, keep.var=T, na.rm=T)       # 'm_2018'
      ifd.results[1,12:13] <<- confint(svymean(temp.lab, design=db.list$temp.2018, keep.var=T, na.rm=T))   # 'ci.low_2018' 'ci.up_2018'
      
      # Estimate values for trends 2014-2018
      ifd.results[1,14] <<- ifd.results[1,11]-ifd.results[1,3]                              # 'trends_abs'
      ifd.results[1,15] <<- (ifd.results[1,11]-ifd.results[1,3])/ifd.results[1,3]           # 'trends_rel'
      
      # Improve database
      ifd.results[,2:ncol(ifd.results)] <<- as.data.frame(lapply(ifd.results[,2:ncol(ifd.results)], as.numeric))
      ifd.results[,c('n_2014','n_2016','n_2018')] <<- round(ifd.results[,c('n_2014','n_2016','n_2018')],0)
      ifd.results[,c('m_2014','ci.low_2014', 'ci.up_2014', 'm_2016','ci.low_2016', 'ci.up_2016', 'm_2018','ci.low_2018', 'ci.up_2018','trends_abs','trends_rel')] <<- 100*round(ifd.results[,c('m_2014','ci.low_2014', 'ci.up_2014', 'm_2016','ci.low_2016', 'ci.up_2016', 'm_2018','ci.low_2018', 'ci.up_2018','trends_abs','trends_rel')],4)
      ifd.results[ifd.results$indicator=='sought.treatment'|ifd.results$indicator=='consultation.csb'|ifd.results$indicator=='consultation.public',c('n_2014', 'm_2014', 'ci.low_2014', 'ci.up_2014','trends_rel','trends_abs')] <<- NA      #remove made up values 
      
      #-------------------------------
      # B. Catchment Trends 2014-2016
      #-------------------------------
      catch.results[c(1,2),1] <<- temp.var
      catch.results[c(1,2),2] <<- svyby(~effectif, by=~intervention, design=db.list$temp.2014, FUN=svytotal, keep.var=T, na.rm=T)$ intervention
      
      # Estimate values for 2014 
      catch.results[c(1,2),3] <<- coef(svyby(~effectif, by=~intervention, design=db.list$temp.2014, FUN=svytotal, keep.var=T, na.rm=T))   # 'n_2014'
      catch.results[c(1,2),4] <<- coef(svyby(temp.lab, by=~intervention, design=db.list$temp.2014, FUN=svymean, keep.var=T, na.rm=T))     # 'm_2014'
      catch.results[c(1,2),5:6] <<- confint(svyby(temp.lab, by=~intervention, design=db.list$temp.2014, FUN=svymean, keep.var=T, na.rm=T))       # 'ci.low_2014' 'ci.up_2014'
      catch.results[2,7] <<- catch.results[1,4]-catch.results[2,4]                                                     # 'dif_2014'
      
      # Estimate p-value of the 2014 difference with a Chi2 test
      temp.formula <<- as.formula(paste('~',temp.var,'+','intervention',sep=''))
      catch.results[2,8] <<- svychisq(temp.formula,design=db.list$temp.2014)$p.value
      
      # Estimate values for 2016
      catch.results[c(1,2),9] <<- coef(svyby(~effectif, by=~intervention, design=db.list$temp.2016, FUN=svytotal, keep.var=T, na.rm=T))    # 'n_2016'
      catch.results[c(1,2),10] <<- coef(svyby(temp.lab, by=~intervention, design=db.list$temp.2016, FUN=svymean, keep.var=T, na.rm=T))      # 'm_2016'
      catch.results[c(1,2),11:12] <<- confint(svyby(temp.lab, by=~intervention, design=db.list$temp.2016, FUN=svymean, keep.var=T, na.rm=T))       # 'ci.low_2016' 'ci.up_2016'
      catch.results[2,13] <<- catch.results[1,10]-catch.results[2,10]                                                     # 'dif_2016'
      
      # Estimate p-value of the 2016 difference with a Chi2 test
      temp.formula <<- as.formula(paste('~',temp.var,'+','intervention',sep=''))
      catch.results[2,14] <<- svychisq(temp.formula,design=db.list$temp.2016)$p.value
      
      # Estimate values for 2018
      catch.results[c(1,2),15] <<- coef(svyby(~effectif, by=~intervention, design=db.list$temp.2018, FUN=svytotal, keep.var=T, na.rm=T))    # 'n_2018'
      catch.results[c(1,2),16] <<- coef(svyby(temp.lab, by=~intervention, design=db.list$temp.2018, FUN=svymean, keep.var=T, na.rm=T))      # 'm_2018'
      catch.results[c(1,2),17:18] <<- confint(svyby(temp.lab, by=~intervention, design=db.list$temp.2018, FUN=svymean, keep.var=T, na.rm=T))       # 'ci.low_2018' 'ci.up_2018'
      catch.results[2,19] <<- catch.results[1,16]-catch.results[2,16]                                                     # 'dif_2018'
      
      # Estimate p-value of the 2018 difference with a Chi2 test
      temp.formula <<- as.formula(paste('~',temp.var,'+','intervention',sep=''))
      catch.results[2,20] <<- svychisq(temp.formula,design=db.list$temp.2018)$p.value
      
      # Estimate values for trends 2014-2018
      catch.results[c(1,2),21] <<- (catch.results[c(1,2),16]-catch.results[c(1,2),4])/catch.results[c(1,2),4]   # 'trends_rel'
      catch.results[c(1,2),22] <<- catch.results[c(1,2),16]-catch.results[c(1,2),4]                                   # 'trends_abs'
      catch.results[2,23] <<- catch.results[1,22]-catch.results[2,22]                                                         # 'dif.in.dif(man)'
      
      # Perform difference in differences
      if (temp.var %in% child.vacc | temp.var %in% child.vitA  | temp.var %in% child.disease | temp.var %in% maternal.care | temp.var %in% co.coverage |temp.var %in% infant.breastf){
        temp.formula <<- as.formula(paste(temp.var,'~qwannee+intervention+qwannee*intervention'))}else{
          temp.formula <<- as.formula(paste(temp.var,'~qhannee+intervention+qhannee*intervention'))
        }
      m1 <<- svyglm(temp.formula, design=db.list$temp.did, family=gaussian)
      catch.results[2,24] <<- summary(m1)$coefficients[4,1] # 'dif.in.dif(coef)': Coefficient of Difference-in-Differences comparison (CHANGE IF WE ADD CONTROL VARIABLES)
      catch.results[2,25] <<- summary(m1)$coefficients[4,4] # 'p-val_did': p-value of Difference-in-Differences comparison
      
      # Improve database
      catch.results[,3:ncol(catch.results)] <<- as.data.frame(lapply(catch.results[,3:ncol(catch.results)], as.numeric))
      catch.results[,c('n_2014','n_2016','n_2018')] <<- round(catch.results[,c('n_2014','n_2016','n_2018')],0)
      catch.results[,c('p-val_2014','p-val_2016','p-val_2018','p-val_did')] <<- round(catch.results[,c('p-val_2014','p-val_2016','p-val_2018','p-val_did')],3)
      catch.results[,c('m_2014','ci.low_2014', 'ci.up_2014', 'dif_2014','m_2016','ci.low_2016', 'ci.up_2016','dif_2016','m_2018','ci.low_2018', 'ci.up_2018','dif_2018','trends_abs','dif.in.dif(man)','dif.in.dif(coef)','trends_rel')] <<- 100*round(catch.results[,c('m_2014','ci.low_2014', 'ci.up_2014', 'dif_2014','m_2016','ci.low_2016', 'ci.up_2016','dif_2016','m_2018','ci.low_2018', 'ci.up_2018','dif_2018','trends_abs','dif.in.dif(man)','dif.in.dif(coef)','trends_rel')],4)
      catch.results[catch.results$indicator=='sought.treatment'|catch.results$indicator=='consultation.csb'|catch.results$indicator=='consultation.public',c('n_2014', 'm_2014', 'ci.low_2014', 'ci.up_2014', 'dif_2014', 'p-val_2014','trends_rel','trends_abs','dif.in.dif(man)')] <<- NA      #remove made up values 
      
      if(lang.translation == "France"){
        catch.results$catchment <<- ifelse(catch.results$catchment %in% 'Inside Catchment', "Zone d’intervention ", "Hors zone d’intervention")
      }
      
    }else{
      
      ifd.results[] <<- NA; catch.results[] <<- NA
      ifd.results[, c(3,7,11,15,14)] <<- composite.df[composite.df$Type_of_result=="District of Ifanadiana", c(4:8)]
      catch.results[, c(2,4,10,16,21:22)] <<- composite.df[composite.df$Type_of_result=="By intervention area", c(3,4:8)]
      
      if(lang.translation == "France"){
        catch.results$catchment <<- ifelse(catch.results$catchment %in% 'Inside Catchment', "Zone d’intervention ", "Hors zone d’intervention")
      }
      
    }
    
    
  }
  
}

# Initialisation function plot2
r.equity.plotWealth <- function(temp.var, lang.translation, composite, year) { 
  
  # Nettoyer le dataframe
  ses.results[] <<- NA; ses5.results[] <<- NA;
  
  # Ajouter d'autres colonnes -> ses5.results
  if (ncol(ses5.results)==15) {
    ses5.2021 <<- c("n_2021","m_2021","ci.low_2021","ci.up_2021", "trends_abs", "trends_rel")
    ses5.results <<- cbind(ses5.results[, 1:15], setNames( lapply(ses5.2021, function(x) x=as.numeric(NA)), ses5.2021) )
  }
  
  # Ajouter d'autres colonnes -> ses.results
  if (ncol(ses.results)==35) {
    ses.2021 <<- c("n_2021","m_2021","ci.low_2021","ci.up_2021", "Q5-Q1_2021", "p-val_2021", "RCI_2021", "SII_2021", "RII_2021", names(ses.results)[31:35])
    ses.results <<- cbind(ses.results[, 1:30], setNames( lapply(ses.2021, function(x) x=as.numeric(NA)), ses.2021) )
  }
  
  if (year == 2020) {
    
    if (composite==FALSE) {
      
      r.db.list(temp.var, year)
      
      #-------------------------------
      # C. Wealth Trends 2014-2018                 
      #-------------------------------
      
      ses5.results[1:10,1] <<- temp.var
      ses5.results[1:10,2] <<- svyby(~effectif, by=~windex5+intervention, design=db.list$temp.2014, FUN=svytotal, keep.var=T, na.rm=T)$ windex5
      ses5.results[1:10,3] <<- svyby(~effectif, by=~windex5+intervention, design=db.list$temp.2014, FUN=svytotal, keep.var=T, na.rm=T)$ intervention
      
      verif.ses5 <<- sum(as.numeric(coef(svyby(temp.lab, by=~windex5+intervention, design=db.list$temp.2014, FUN=svymean, keep.var=T, na.rm=T))))
      if (verif.ses5==0) {
        
        # Estimate values for 2014
        if(length(coef(svyby(~effectif, by=~windex5+intervention, design=db.list$temp.2014, FUN=svytotal, keep.var=T, na.rm=T)))==10){
          ses5.results[1:10,4] <<- coef(svyby(~effectif, by=~windex5+intervention, design=db.list$temp.2014, FUN=svytotal, keep.var=T, na.rm=T))         # 'n_2014'
          ses5.results[1:10,5:7] <<- NA
        }
        
      } else {
        
        # Estimate values for 2014
        if(length(coef(svyby(~effectif, by=~windex5+intervention, design=db.list$temp.2014, FUN=svytotal, keep.var=T, na.rm=T)))==10){
          ses5.results[1:10,4] <<- coef(svyby(~effectif, by=~windex5+intervention, design=db.list$temp.2014, FUN=svytotal, keep.var=T, na.rm=T))         # 'n_2014'
          ses5.results[1:10,5] <<- coef(svyby(temp.lab, by=~windex5+intervention, design=db.list$temp.2014, FUN=svymean, keep.var=T, na.rm=T))           # 'm_2014'
          ses5.results[1:10,6:7] <<- confint(svyby(temp.lab, by=~windex5+intervention, design=db.list$temp.2014, FUN=svymean, keep.var=T, na.rm=T))             # 'ci.low_2014' 'ci.up_2014'
        }
        
      }
      
      # Estimate values for 2016
      if(length(coef(svyby(~effectif, by=~windex5+intervention, design=db.list$temp.2016, FUN=svytotal, keep.var=T, na.rm=T)))==10){
        ses5.results[1:10,8] <<- coef(svyby(~effectif, by=~windex5+intervention, design=db.list$temp.2016, FUN=svytotal, keep.var=T, na.rm=T))                # 'n_2016'
        ses5.results[1:10,9] <<- coef(svyby(temp.lab, by=~windex5+intervention, design=db.list$temp.2016, FUN=svymean, keep.var=T, na.rm=T))                  # 'm_2016'
        ses5.results[1:10,10:11] <<- confint(svyby(temp.lab, by=~windex5+intervention, design=db.list$temp.2016, FUN=svymean, keep.var=T, na.rm=T))                    # 'ci.low_2016' 'ci.up_2016'
      }
      # Estimate values for 2018
      if(length(coef(svyby(~effectif, by=~windex5+intervention, design=db.list$temp.2018, FUN=svytotal, keep.var=T, na.rm=T)))==10){
        ses5.results[1:10,12] <<- coef(svyby(~effectif, by=~windex5+intervention, design=db.list$temp.2018, FUN=svytotal, keep.var=T, na.rm=T))                # 'n_2018'
        ses5.results[1:10,13] <<- coef(svyby(temp.lab, by=~windex5+intervention, design=db.list$temp.2018, FUN=svymean, keep.var=T, na.rm=T))                  # 'm_2018'
        ses5.results[1:10,14:15] <<- confint(svyby(temp.lab, by=~windex5+intervention, design=db.list$temp.2018, FUN=svymean, keep.var=T, na.rm=T))                    # 'ci.low_2018' 'ci.up_2018'
      }
      
      if (sum(as.numeric(coef(svyby(temp.lab, by=~windex5+intervention, design=db.list$temp.2021, FUN=svymean, keep.var=T, na.rm=T))[1:10]))==0) {
        
        # Estimate values for 2021
        if(length(coef(svyby(~effectif, by=~windex5+intervention, design=db.list$temp.2021, FUN=svytotal, keep.var=T, na.rm=T)))==10){
          ses5.results[1:10,16] <<- coef(svyby(~effectif, by=~windex5+intervention, design=db.list$temp.2021, FUN=svytotal, keep.var=T, na.rm=T))                # 'n_2021'
          ses5.results[1:10,17:19] <<- NA
        }
        
        # Estimate values for trends 2014-2018
        ses5.results[1:10,20] <<- ses5.results[1:10,13]-ses5.results[1:10,5]                              # 'trends_abs'
        ses5.results[1:10,21] <<- (ses5.results[1:10,13]-ses5.results[1:10,5])/ses5.results[1:10,5]           # 'trends_rel'
        
      }else {
        
        # Estimate values for 2021
        if(length(coef(svyby(~effectif, by=~windex5+intervention, design=db.list$temp.2021, FUN=svytotal, keep.var=T, na.rm=T)))==10){
          ses5.results[1:10,16] <<- coef(svyby(~effectif, by=~windex5+intervention, design=db.list$temp.2021, FUN=svytotal, keep.var=T, na.rm=T))                # 'n_2021'
          ses5.results[1:10,17] <<- coef(svyby(temp.lab, by=~windex5+intervention, design=db.list$temp.2021, FUN=svymean, keep.var=T, na.rm=T))                  # 'm_2021'
          ses5.results[1:10,18:19] <<- confint(svyby(temp.lab, by=~windex5+intervention, design=db.list$temp.2021, FUN=svymean, keep.var=T, na.rm=T))                    # 'ci.low_2021' 'ci.up_2021'
        }
        
        if (verif.ses5==0) {
          # Estimate values for trends 2016-2021
          ses5.results[1:10,20] <<- ses5.results[1:10,17]-ses5.results[1:10,9]                              # 'trends_abs'
          ses5.results[1:10,21] <<- (ses5.results[1:10,17]-ses5.results[1:10,9])/ses5.results[1:10,9]           # 'trends_rel'
        } else {
          # Estimate values for trends 2014-2021
          ses5.results[1:10,20] <<- ses5.results[1:10,17]-ses5.results[1:10,5]                              # 'trends_abs'
          ses5.results[1:10,21] <<- (ses5.results[1:10,17]-ses5.results[1:10,5])/ses5.results[1:10,5]           # 'trends_rel'
        }
        
      }
      
      # # Rename column
      # names(ses5.results)[names(ses5.results)=="V20"] <<- "trends_abs"
      # names(ses5.results)[names(ses5.results)=="V21"] <<- "trends_rel"
      
      # Improve database
      ses5.results[,4:ncol(ses5.results)] <<- as.data.frame(lapply(ses5.results[,4:ncol(ses5.results)], as.numeric))
      ses5.results[,c('n_2014','n_2016','n_2018', 'n_2021')] <<- round(ses5.results[,c('n_2014','n_2016','n_2018', 'n_2021')],0)
      ses5.results[,c('m_2014','ci.low_2014', 'ci.up_2014','m_2016','ci.low_2016', 'ci.up_2016','m_2018','ci.low_2018', 'ci.up_2018', 'm_2021','ci.low_2021', 'ci.up_2021','trends_abs','trends_rel')] <<- 100*round(ses5.results[,c('m_2014','ci.low_2014', 'ci.up_2014','m_2016','ci.low_2016', 'ci.up_2016','m_2018','ci.low_2018', 'ci.up_2018', 'm_2021','ci.low_2021', 'ci.up_2021','trends_abs','trends_rel')],4)
      ses5.results[ses5.results$indicator=='sought.treatment'|ses5.results$indicator=='consultation.csb'|ses5.results$indicator=='consultation.public',c('n_2014', 'm_2014', 'ci.low_2014', 'ci.up_2014')] <<- NA      #remove made up values 
      
      if(lang.translation == "France"){
        ses5.results$catchment <<- ifelse(ses5.results$catchment %in% 'Inside Catchment', "Zone d’intervention ", "Hors zone d’intervention")
      }
      
      #----------------------------------
      # D. Wealth Inequalities 2014-2018                 
      #----------------------------------
      
      ses.results[] <<- NA; ses.results[1:4,1] <<- temp.var;
      ses.results[1:4,2] <<- svyby(~effectif, by=~windex2+intervention, design=db.list$temp.2014, FUN=svytotal, keep.var=T, na.rm=T)$ windex2
      ses.results[1:4,3] <<- svyby(~effectif, by=~windex2+intervention, design=db.list$temp.2014, FUN=svytotal, keep.var=T, na.rm=T)$ intervention
      
      # Variable estimate difference Q5-Q1 and p-values for each stratum
      Q1cas <<- 1; Q5cas <<- 2; Q1temoin <<- 3; Q5temoin <<- 4;
      verif.ses <<- sum(as.numeric(coef(svyby(temp.lab, by=~windex2+intervention, design=db.list$temp.2014, FUN=svymean, keep.var=T, na.rm=T))))
      if (verif.ses==0) {
        
        # ESTIMATE VALUES FOR 2014
        ses.results[1:4,4] <<- coef(svyby(~effectif, by=~windex2+intervention, design=db.list$temp.2014, FUN=svytotal, keep.var=T, na.rm=T))         # 'n_2014'
        ses.results[1:4,5:12] <<- NA
        
      } else {
        
        # ESTIMATE VALUES FOR 2014
        ses.results[1:4,4] <<- coef(svyby(~effectif, by=~windex2+intervention, design=db.list$temp.2014, FUN=svytotal, keep.var=T, na.rm=T))         # 'n_2014'
        ses.results[1:4,5] <<- coef(svyby(temp.lab, by=~windex2+intervention, design=db.list$temp.2014, FUN=svymean, keep.var=T, na.rm=T))           # 'm_2014'
        ses.results[1:4,6:7] <<- confint(svyby(temp.lab, by=~windex2+intervention, design=db.list$temp.2014, FUN=svymean, keep.var=T, na.rm=T))             # 'ci.low_2014' 'ci.up_2014'
        
        # Estimate difference Q5-Q1 and p-values for each stratum
        ses.results[c(Q5cas,Q5temoin),8] <<- c(ses.results[Q5cas,5]-ses.results[Q1cas,5],ses.results[Q5temoin,5]-ses.results[Q1temoin,5])  # 'Q5-Q1_2014'
        
        # Estimate p-value of the 2014 difference with a Chi2 test
        temp.formula <<- as.formula(paste('~',temp.var,'+windex2',sep=''))
        temp.chisq <<- subset(db.list$temp.2014, intervention=='Inside Catchment')
        ses.results[Q5cas,9] <<- svychisq(temp.formula,design=temp.chisq)$p.value
        temp.chisq=subset(db.list$temp.2014, intervention=='Outside Catchment')
        ses.results[Q5temoin,9] <<- svychisq(temp.formula,design=temp.chisq)$p.value
        
        # Estimate concentration index 
        ses.results[c(Q5cas,Q5temoin),10] <<- RCI.function(temp.var, ineq.var='wscore',database=db.list$temp.2014)      #'RCI_2014'
        
        # Estimate Slope index of inequality (absolute inequality) and Relative index of inequality (relative inequality)
        ses.results[c(Q5cas,Q5temoin),11] <<- SII.function(temp.var, ineq.var='wscore',database=db.list$temp.2014)        # 'SII_2014'
        ses.results[c(Q5cas,Q5temoin),12] <<- RII.function(temp.var, ineq.var='wscore',database=db.list$temp.2014)         # 'RII_2014'
        
      }
      
      
      # ESTIMATE VALUES FOR 2016
      ses.results[1:4,13] <<- coef(svyby(~effectif, by=~windex2+intervention, design=db.list$temp.2016, FUN=svytotal, keep.var=T, na.rm=T))                # 'n_2016'
      ses.results[1:4,14] <<- coef(svyby(temp.lab, by=~windex2+intervention, design=db.list$temp.2016, FUN=svymean, keep.var=T, na.rm=T))                  # 'm_2016'
      ses.results[1:4,15:16] <<- confint(svyby(temp.lab, by=~windex2+intervention, design=db.list$temp.2016, FUN=svymean, keep.var=T, na.rm=T))                    # 'ci.low_2016' 'ci.up_2016'
      
      # Estimate difference Q5-Q1 and p-values for each stratum
      ses.results[c(Q5cas,Q5temoin),17] <<- c(ses.results[Q5cas,14]-ses.results[Q1cas,14],ses.results[Q5temoin,14]-ses.results[Q1temoin,14])     # 'Q5-Q1_2016'
      
      # Estimate p-value of the 2016 difference with a Chi2 test
      temp.formula <<- as.formula(paste('~',temp.var,'+windex2',sep=''))
      temp.chisq <<- subset(db.list$temp.2016 , intervention=='Inside Catchment')
      ses.results[Q5cas,18] <<- svychisq(temp.formula,design=temp.chisq)$p.value
      temp.chisq <<- subset(db.list$temp.2016 , intervention=='Outside Catchment')
      ses.results[Q5temoin,18] <<- svychisq(temp.formula,design=temp.chisq)$p.value                                   # 'p-val_2016'
      
      # Estimate concentration index 
      ses.results[c(Q5cas,Q5temoin),19] <<- RCI.function(temp.var, ineq.var='wscore',database=db.list$temp.2016)       #'RCI_2016'
      
      # Estimate Slope index of inequality (absolute inequality) and Relative index of inequality (relative inequality)
      ses.results[c(Q5cas,Q5temoin),20] <<- SII.function(temp.var, ineq.var='wscore',database=db.list$temp.2016)         # 'SII_2016'
      ses.results[c(Q5cas,Q5temoin),21] <<- RII.function(temp.var, ineq.var='wscore',database=db.list$temp.2016)          # 'RII_2016'
      
      # ESTIMATE VALUES FOR 2018
      ses.results[1:4,22] <<- coef(svyby(~effectif, by=~windex2+intervention, design=db.list$temp.2018, FUN=svytotal, keep.var=T, na.rm=T))                # 'n_2018'
      ses.results[1:4,23] <<- coef(svyby(temp.lab, by=~windex2+intervention, design=db.list$temp.2018, FUN=svymean, keep.var=T, na.rm=T))                  # 'm_2018'
      ses.results[1:4,24:25] <<- confint(svyby(temp.lab, by=~windex2+intervention, design=db.list$temp.2018, FUN=svymean, keep.var=T, na.rm=T))                    # 'ci.low_2018' 'ci.up_2018'
      
      # Estimate difference Q5-Q1 and p-values for each stratum
      ses.results[c(Q5cas,Q5temoin),26] <<- c(ses.results[Q5cas,23]-ses.results[Q1cas,23],ses.results[Q5temoin,23]-ses.results[Q1temoin,23])     # 'Q5-Q1_2018'
      
      # Estimate p-value of the 2018 difference with a Chi2 test
      temp.formula <<- as.formula(paste('~',temp.var,'+windex2',sep=''))
      temp.chisq <<- subset(db.list$temp.2018 , intervention=='Inside Catchment')
      ses.results[Q5cas,27] <<- svychisq(temp.formula,design=temp.chisq)$p.value
      temp.chisq <<- subset(db.list$temp.2018 , intervention=='Outside Catchment')
      ses.results[Q5temoin,27] <<- svychisq(temp.formula,design=temp.chisq)$p.value                                   # 'p-val_2018'
      
      # Estimate concentration index 
      ses.results[c(Q5cas,Q5temoin),28] <<- RCI.function(temp.var, ineq.var='wscore',database=db.list$temp.2018)       #'RCI_2018'
      
      # Estimate Slope index of inequality (absolute inequality) and Relative index of inequality (relative inequality)
      ses.results[c(Q5cas,Q5temoin),29] <<- SII.function(temp.var, ineq.var='wscore',database=db.list$temp.2018)          # 'SII_2018'
      ses.results[c(Q5cas,Q5temoin),30] <<- RII.function(temp.var, ineq.var='wscore',database=db.list$temp.2018)         # 'RII_2018'
      
      if (sum(as.numeric(coef(svyby(temp.lab, by=~windex2+intervention, design=db.list$temp.2021, FUN=svymean, keep.var=T, na.rm=T))))==0) {
        
        # ESTIMATE VALUES FOR 2021
        ses.results[1:4,31] <<- coef(svyby(~effectif, by=~windex2+intervention, design=db.list$temp.2021, FUN=svytotal, keep.var=T, na.rm=T))                # 'n_2021'
        ses.results[1:4,32:39] <<- NA
        
        # RCI_2014 to RCI_2021  for Row 2 to 1 (NA)
        ses.results[1,10] <<- ses.results[2,10]
        ses.results[1,19] <<- ses.results[2,19]
        ses.results[1,28] <<- ses.results[2,28]
        ses.results[1,37] <<- ses.results[2,37]
        
        # RCI_2014 to RCI_2021  for Row 4 to 3 (NA)
        ses.results[3,10] <<- ses.results[4,10]
        ses.results[3,19] <<- ses.results[4,19]
        ses.results[3,28] <<- ses.results[4,28]
        ses.results[3,37] <<- ses.results[4,37]
        
        # DIFF 
        ses.results[c(Q5cas,Q5temoin),42] <<- c(ses.results[Q5cas,41]-ses.results[Q1cas,41],ses.results[Q5temoin,41]-ses.results[Q1temoin,41])  # 'dif.in.dif(man)'
        
        # Perform difference in differences
        # First I apply the right formula 
        if (temp.var %in% child.vacc | temp.var %in% child.vitA  | temp.var %in% child.disease | temp.var %in% maternal.care | temp.var %in% co.coverage | temp.var %in% infant.breastf){
          temp.formula <<- as.formula(paste(temp.var,'~qwannee+windex2+qwannee*windex2'))}else{
            temp.formula <<- as.formula(paste(temp.var,'~qhannee+windex2+qhannee*windex2'))
          }
        # Then I do one model for each stratum
        m1.cas <<- svyglm(temp.formula, design=db.list$temp.did, subset=intervention==1, family=gaussian)
        m1.temoin <<- svyglm(temp.formula, design=db.list$temp.did, subset=intervention==0, family=gaussian)
        # Finally I store each of the results in the corresponding cell
        ses.results[c(Q5cas,Q5temoin),43] <<- c(summary(m1.cas)$coefficients[4,1],summary(m1.temoin)$coefficients[4,1]) # # 'dif.in.dif(coef)': Coefficient of Difference-in-Differences comparison (CHANGE IF WE ADD CONTROL VARIABLES)
        ses.results[c(Q5cas,Q5temoin),44] <<- c(summary(m1.cas)$coefficients[4,4], summary(m1.temoin)$coefficients[4,4]) # 'p-val_did': p-value of Difference-in-Differences comparison
        
        # ESTIMATE 2014-2018 trends
        # RCI 2014-2018
        ses.results$trends_rel[is.na(ses.results$RII_2018)] <<- (ses.results[c(1,3),28]-ses.results[c(1,3),10])/ses.results[c(1,3),10] # 'trends_rel'
        ses.results$trends_abs[is.na(ses.results$RII_2018)] <<- ses.results[c(1,3),28]-ses.results[c(1,3),10] # 'trends_abs'
        
        # SII 2014-2018
        ses.results$trends_rel[!is.na(ses.results$SII_2018)] <<- (ses.results[c(2,4),29]-ses.results[c(2,4),11])/ses.results[c(2,4),11] # 'trends_rel'
        ses.results$trends_abs[!is.na(ses.results$SII_2018)] <<- ses.results[c(2,4),29]-ses.results[c(2,4),11] # 'trends_abs'
        
      }else {
        
        # ESTIMATE VALUES FOR 2021
        ses.results[1:4,31] <<- coef(svyby(~effectif, by=~windex2+intervention, design=db.list$temp.2021, FUN=svytotal, keep.var=T, na.rm=T))                # 'n_2021'
        ses.results[1:4,32] <<- coef(svyby(temp.lab, by=~windex2+intervention, design=db.list$temp.2021, FUN=svymean, keep.var=T, na.rm=T))                  # 'm_2021'
        ses.results[1:4,33:34] <<- confint(svyby(temp.lab, by=~windex2+intervention, design=db.list$temp.2021, FUN=svymean, keep.var=T, na.rm=T))                    # 'ci.low_2021' 'ci.up_2021'
        
        # Estimate difference Q5-Q1 and p-values for each stratum
        ses.results[c(Q5cas,Q5temoin),35] <<- c(ses.results[Q5cas,32]-ses.results[Q1cas,32],ses.results[Q5temoin,32]-ses.results[Q1temoin,32])     # 'Q5-Q1_2021'
        
        # Estimate p-value of the 2021 difference with a Chi2 test
        temp.formula <<- as.formula(paste('~',temp.var,'+windex2',sep=''))
        temp.chisq <<- subset(db.list$temp.2021 , intervention=='Inside Catchment')
        ses.results[Q5cas,36] <<- svychisq(temp.formula,design=temp.chisq)$p.value
        temp.chisq <<- subset(db.list$temp.2021 , intervention=='Outside Catchment')
        ses.results[Q5temoin,36] <<- svychisq(temp.formula,design=temp.chisq)$p.value                                   # 'p-val_2021'
        
        # Estimate concentration index 
        ses.results[c(Q5cas,Q5temoin),37] <<- RCI.function(temp.var, ineq.var='wscore',database=db.list$temp.2021)       #'RCI_2021'
        
        # Estimate Slope index of inequality (absolute inequality) and Relative index of inequality (relative inequality)
        ses.results[c(Q5cas,Q5temoin),38] <<- SII.function(temp.var, ineq.var='wscore',database=db.list$temp.2021)          # 'SII_2021'
        ses.results[c(Q5cas,Q5temoin),39] <<- RII.function(temp.var, ineq.var='wscore',database=db.list$temp.2021)         # 'RII_2021'
        
        # RCI_2014 to RCI_2021  for Row 2 to 1 (NA)
        ses.results[1,10] <<- ses.results[2,10]
        ses.results[1,19] <<- ses.results[2,19]
        ses.results[1,28] <<- ses.results[2,28]
        ses.results[1,37] <<- ses.results[2,37]
        
        # RCI_2014 to RCI_2021  for Row 4 to 3 (NA)
        ses.results[3,10] <<- ses.results[4,10]
        ses.results[3,19] <<- ses.results[4,19]
        ses.results[3,28] <<- ses.results[4,28]
        ses.results[3,37] <<- ses.results[4,37]
        
        # DIFF 
        ses.results[c(Q5cas,Q5temoin),42] <<- c(ses.results[Q5cas,41]-ses.results[Q1cas,41],ses.results[Q5temoin,41]-ses.results[Q1temoin,41])  # 'dif.in.dif(man)'
        
        # Perform difference in differences
        # First I apply the right formula 
        if (temp.var %in% child.vacc | temp.var %in% child.vitA  | temp.var %in% child.disease | temp.var %in% maternal.care | temp.var %in% co.coverage | temp.var %in% infant.breastf){
          temp.formula <<- as.formula(paste(temp.var,'~qwannee+windex2+qwannee*windex2'))}else{
            temp.formula <<- as.formula(paste(temp.var,'~qhannee+windex2+qhannee*windex2'))
          }
        # Then I do one model for each stratum
        m1.cas <<- svyglm(temp.formula, design=db.list$temp.did, subset=intervention==1, family=gaussian)
        m1.temoin <<- svyglm(temp.formula, design=db.list$temp.did, subset=intervention==0, family=gaussian)
        # Finally I store each of the results in the corresponding cell
        ses.results[c(Q5cas,Q5temoin),43] <<- c(summary(m1.cas)$coefficients[4,1],summary(m1.temoin)$coefficients[4,1]) # # 'dif.in.dif(coef)': Coefficient of Difference-in-Differences comparison (CHANGE IF WE ADD CONTROL VARIABLES)
        ses.results[c(Q5cas,Q5temoin),44] <<- c(summary(m1.cas)$coefficients[4,4], summary(m1.temoin)$coefficients[4,4]) # 'p-val_did': p-value of Difference-in-Differences comparison
        
        if (verif.ses == 0) {
          
          # ESTIMATE 2016-2021 trends
          # RCI 2016-2021
          ses.results$trends_rel[is.na(ses.results$RII_2021)] <<- (ses.results[c(1,3),37]-ses.results[c(1,3),19])/ses.results[c(1,3),19] # 'trends_rel'
          ses.results$trends_abs[is.na(ses.results$RII_2021)] <<- ses.results[c(1,3),37]-ses.results[c(1,3),19] # 'trends_abs'
          
          # SII 2016-2021
          ses.results$trends_rel[!is.na(ses.results$SII_2021)] <<- (ses.results[c(2,4),38]-ses.results[c(2,4),20])/ses.results[c(2,4),20] # 'trends_rel'
          ses.results$trends_abs[!is.na(ses.results$SII_2021)] <<- ses.results[c(2,4),38]-ses.results[c(2,4),20] # 'trends_abs'
          
        } else {
          
          # ESTIMATE 2014-2021 trends
          # RCI 2014-2021
          ses.results$trends_rel[is.na(ses.results$RII_2021)] <<- (ses.results[c(1,3),37]-ses.results[c(1,3),10])/ses.results[c(1,3),10] # 'trends_rel'
          ses.results$trends_abs[is.na(ses.results$RII_2021)] <<- ses.results[c(1,3),37]-ses.results[c(1,3),10] # 'trends_abs'
          
          # SII 2014-2021
          ses.results$trends_rel[!is.na(ses.results$SII_2021)] <<- (ses.results[c(2,4),38]-ses.results[c(2,4),11])/ses.results[c(2,4),11] # 'trends_rel'
          ses.results$trends_abs[!is.na(ses.results$SII_2021)] <<- ses.results[c(2,4),38]-ses.results[c(2,4),11] # 'trends_abs'
        }
        
        
      }
      
      # Improve database
      ses.results[,4:ncol(ses.results)] <<- as.data.frame(lapply(ses.results[,4:ncol(ses.results)], as.numeric))
      ses.results[,c('n_2014','n_2016','n_2018','n_2021')] <<- round(ses.results[,c('n_2014','n_2016','n_2018','n_2021')],0)
      ses.results[,c('p-val_2014','RCI_2014','RII_2014','p-val_2016','RCI_2016','RII_2016','p-val_2018','RCI_2018','RII_2018','p-val_2021','RCI_2021','RII_2021','p-val_did')] <<- round(ses.results[,c('p-val_2014','RCI_2014','RII_2014','p-val_2016','RCI_2016','RII_2016','p-val_2018','RCI_2018','RII_2018','p-val_2021','RCI_2021','RII_2021','p-val_did')],3)
      ses.results[,c('m_2014','ci.low_2014', 'ci.up_2014', 'SII_2014','Q5-Q1_2014','m_2016','ci.low_2016', 'ci.up_2016','Q5-Q1_2016','SII_2016','m_2018','ci.low_2018', 'ci.up_2018','Q5-Q1_2018','SII_2018','m_2021','ci.low_2021', 'ci.up_2021','Q5-Q1_2021','SII_2021','trends_rel','trends_abs','dif.in.dif(man)','dif.in.dif(coef)')] <<- 100*round(ses.results[,c('m_2014','ci.low_2014', 'ci.up_2014', 'SII_2014','Q5-Q1_2014','m_2016','ci.low_2016', 'ci.up_2016','Q5-Q1_2016','SII_2016','m_2018','ci.low_2018', 'ci.up_2018','Q5-Q1_2018','SII_2018','m_2021','ci.low_2021', 'ci.up_2021','Q5-Q1_2021','SII_2021','trends_rel','trends_abs','dif.in.dif(man)','dif.in.dif(coef)')],4)
      ses.results[ses.results$indicator=='sought.treatment'|ses.results$indicator=='consultation.csb'|ses.results$indicator=='consultation.public',c('n_2014', 'm_2014', 'ci.low_2014', 'ci.up_2014', 'Q5-Q1_2014', 'p-val_2014', 'RCI_2014', 'SII_2014', 'RII_2014', 'trends_rel','trends_abs','dif.in.dif(man)', 'dif.in.dif(coef)', 'p-val_did')] <<- NA      #remove made up values 
      
      if(lang.translation == "France"){
        ses.results$catchment <<- ifelse(ses.results$catchment %in% 'Inside Catchment', "Zone d’intervention ", "Hors zone d’intervention")
      }
      
    } else {
      
      ses.results[] <<- NA;
      ses.results[, c(2:3,5,14,23,32,40:41)] <<- composite.df[composite.df$Type_of_result=="Economic inequalities", c(2:8)]
      
      if(lang.translation == "France"){
        ses.results$catchment <<- ifelse(ses.results$catchment %in% 'Inside Catchment', "Zone d’intervention ", "Hors zone d’intervention")
      }
      
    }
    
  } else {
    
    
    if (composite==FALSE) {
      
      r.db.list(temp.var, year)
      
      #-------------------------------
      # C. Wealth Trends 2014-2018                 
      #-------------------------------
      ses5.results[1:10,1] <<- temp.var
      ses5.results[1:10,2] <<- svyby(~effectif, by=~windex5+intervention, design=db.list$temp.2014, FUN=svytotal, keep.var=T, na.rm=T)$ windex5
      ses5.results[1:10,3] <<- svyby(~effectif, by=~windex5+intervention, design=db.list$temp.2014, FUN=svytotal, keep.var=T, na.rm=T)$ intervention
      
      # Estimate values for 2014
      if(length(coef(svyby(~effectif, by=~windex5+intervention, design=db.list$temp.2014, FUN=svytotal, keep.var=T, na.rm=T)))==10){
        ses5.results[1:10,4] <<- coef(svyby(~effectif, by=~windex5+intervention, design=db.list$temp.2014, FUN=svytotal, keep.var=T, na.rm=T))         # 'n_2014'
        ses5.results[1:10,5] <<- coef(svyby(temp.lab, by=~windex5+intervention, design=db.list$temp.2014, FUN=svymean, keep.var=T, na.rm=T))           # 'm_2014'
        ses5.results[1:10,6:7] <<- confint(svyby(temp.lab, by=~windex5+intervention, design=db.list$temp.2014, FUN=svymean, keep.var=T, na.rm=T))             # 'ci.low_2014' 'ci.up_2014'
      }
      # Estimate values for 2016
      if(length(coef(svyby(~effectif, by=~windex5+intervention, design=db.list$temp.2016, FUN=svytotal, keep.var=T, na.rm=T)))==10){
        ses5.results[1:10,8] <<- coef(svyby(~effectif, by=~windex5+intervention, design=db.list$temp.2016, FUN=svytotal, keep.var=T, na.rm=T))                # 'n_2016'
        ses5.results[1:10,9] <<- coef(svyby(temp.lab, by=~windex5+intervention, design=db.list$temp.2016, FUN=svymean, keep.var=T, na.rm=T))                  # 'm_2016'
        ses5.results[1:10,10:11] <<- confint(svyby(temp.lab, by=~windex5+intervention, design=db.list$temp.2016, FUN=svymean, keep.var=T, na.rm=T))                    # 'ci.low_2016' 'ci.up_2016'
      }
      # Estimate values for 2018
      if(length(coef(svyby(~effectif, by=~windex5+intervention, design=db.list$temp.2018, FUN=svytotal, keep.var=T, na.rm=T)))==10){
        ses5.results[1:10,12] <<- coef(svyby(~effectif, by=~windex5+intervention, design=db.list$temp.2018, FUN=svytotal, keep.var=T, na.rm=T))                # 'n_2018'
        ses5.results[1:10,13] <<- coef(svyby(temp.lab, by=~windex5+intervention, design=db.list$temp.2018, FUN=svymean, keep.var=T, na.rm=T))                  # 'm_2018'
        ses5.results[1:10,14:15] <<- confint(svyby(temp.lab, by=~windex5+intervention, design=db.list$temp.2018, FUN=svymean, keep.var=T, na.rm=T))                    # 'ci.low_2018' 'ci.up_2018'
      }
      
      # Estimate values for trends 2014-2018
      ses5.results[1:10,20] <<- ses5.results[1:10,13]-ses5.results[1:10,5]                              # 'trends_abs'
      ses5.results[1:10,21] <<- (ses5.results[1:10,13]-ses5.results[1:10,5])/ses5.results[1:10,5]           # 'trends_rel'
      
      # # Rename column
      # names(ses5.results)[names(ses5.results)=="V16"] <<- "trends_abs"
      # names(ses5.results)[names(ses5.results)=="V17"] <<- "trends_rel"
      
      # Improve database
      ses5.results[,4:ncol(ses5.results)] <<- as.data.frame(lapply(ses5.results[,4:ncol(ses5.results)], as.numeric))
      ses5.results[,c('n_2014','n_2016','n_2018')] <<- round(ses5.results[,c('n_2014','n_2016','n_2018')],0)
      ses5.results[,c('m_2014','ci.low_2014', 'ci.up_2014','m_2016','ci.low_2016', 'ci.up_2016','m_2018','ci.low_2018', 'ci.up_2018','trends_abs','trends_rel')] <<- 100*round(ses5.results[,c('m_2014','ci.low_2014', 'ci.up_2014','m_2016','ci.low_2016', 'ci.up_2016','m_2018','ci.low_2018', 'ci.up_2018','trends_abs','trends_rel')],4)
      ses5.results[ses5.results$indicator=='sought.treatment'|ses5.results$indicator=='consultation.csb'|ses5.results$indicator=='consultation.public',c('n_2014', 'm_2014', 'ci.low_2014', 'ci.up_2014')] <<- NA      #remove made up values 
      
      if(lang.translation == "France"){
        ses5.results$catchment <<- ifelse(ses5.results$catchment %in% 'Inside Catchment', "Zone d’intervention ", "Hors zone d’intervention")
      }
      
      #----------------------------------
      # D. Wealth Inequalities 2014-2018                 
      #----------------------------------
      ses.results[] <<- NA; ses.results[1:4,1] <<- temp.var;
      ses.results[1:4,2] <<- svyby(~effectif, by=~windex2+intervention, design=db.list$temp.2014, FUN=svytotal, keep.var=T, na.rm=T)$ windex2
      ses.results[1:4,3] <<- svyby(~effectif, by=~windex2+intervention, design=db.list$temp.2014, FUN=svytotal, keep.var=T, na.rm=T)$ intervention
      
      # ESTIMATE VALUES FOR 2014
      ses.results[1:4,4] <<- coef(svyby(~effectif, by=~windex2+intervention, design=db.list$temp.2014, FUN=svytotal, keep.var=T, na.rm=T))         # 'n_2014'
      ses.results[1:4,5] <<- coef(svyby(temp.lab, by=~windex2+intervention, design=db.list$temp.2014, FUN=svymean, keep.var=T, na.rm=T))           # 'm_2014'
      ses.results[1:4,6:7] <<- confint(svyby(temp.lab, by=~windex2+intervention, design=db.list$temp.2014, FUN=svymean, keep.var=T, na.rm=T))             # 'ci.low_2014' 'ci.up_2014'
      
      # Estimate difference Q5-Q1 and p-values for each stratum
      Q1cas <<- 1; Q5cas <<- 2; Q1temoin <<- 3; Q5temoin <<- 4;
      ses.results[c(Q5cas,Q5temoin),8] <<- c(ses.results[Q5cas,5]-ses.results[Q1cas,5],ses.results[Q5temoin,5]-ses.results[Q1temoin,5])  # 'Q5-Q1_2014'
      
      # Estimate p-value of the 2014 difference with a Chi2 test
      temp.formula <<- as.formula(paste('~',temp.var,'+windex2',sep=''))
      temp.chisq <<- subset(db.list$temp.2014, intervention=='Inside Catchment')
      ses.results[Q5cas,9] <<- svychisq(temp.formula,design=temp.chisq)$p.value
      temp.chisq=subset(db.list$temp.2014, intervention=='Outside Catchment')
      ses.results[Q5temoin,9] <<- svychisq(temp.formula,design=temp.chisq)$p.value
      
      # Estimate concentration index 
      ses.results[c(Q5cas,Q5temoin),10] <<- RCI.function(temp.var, ineq.var='wscore',database=db.list$temp.2014)      #'RCI_2014'
      
      # Estimate Slope index of inequality (absolute inequality) and Relative index of inequality (relative inequality)
      ses.results[c(Q5cas,Q5temoin),11] <<- SII.function(temp.var, ineq.var='wscore',database=db.list$temp.2014)        # 'SII_2014'
      ses.results[c(Q5cas,Q5temoin),12] <<- RII.function(temp.var, ineq.var='wscore',database=db.list$temp.2014)         # 'RII_2014'
      
      # ESTIMATE VALUES FOR 2016
      ses.results[1:4,13] <<- coef(svyby(~effectif, by=~windex2+intervention, design=db.list$temp.2016, FUN=svytotal, keep.var=T, na.rm=T))                # 'n_2016'
      ses.results[1:4,14] <<- coef(svyby(temp.lab, by=~windex2+intervention, design=db.list$temp.2016, FUN=svymean, keep.var=T, na.rm=T))                  # 'm_2016'
      ses.results[1:4,15:16] <<- confint(svyby(temp.lab, by=~windex2+intervention, design=db.list$temp.2016, FUN=svymean, keep.var=T, na.rm=T))                    # 'ci.low_2016' 'ci.up_2016'
      
      # Estimate difference Q5-Q1 and p-values for each stratum
      ses.results[c(Q5cas,Q5temoin),17] <<- c(ses.results[Q5cas,14]-ses.results[Q1cas,14],ses.results[Q5temoin,14]-ses.results[Q1temoin,14])     # 'Q5-Q1_2016'
      
      # Estimate p-value of the 2016 difference with a Chi2 test
      temp.formula <<- as.formula(paste('~',temp.var,'+windex2',sep=''))
      temp.chisq <<- subset(db.list$temp.2016 , intervention=='Inside Catchment')
      ses.results[Q5cas,18] <<- svychisq(temp.formula,design=temp.chisq)$p.value
      temp.chisq <<- subset(db.list$temp.2016 , intervention=='Outside Catchment')
      ses.results[Q5temoin,18] <<- svychisq(temp.formula,design=temp.chisq)$p.value                                   # 'p-val_2016'
      
      # Estimate concentration index 
      ses.results[c(Q5cas,Q5temoin),19] <<- RCI.function(temp.var, ineq.var='wscore',database=db.list$temp.2016)       #'RCI_2016'
      
      # Estimate Slope index of inequality (absolute inequality) and Relative index of inequality (relative inequality)
      ses.results[c(Q5cas,Q5temoin),20] <<- SII.function(temp.var, ineq.var='wscore',database=db.list$temp.2016)         # 'SII_2016'
      ses.results[c(Q5cas,Q5temoin),21] <<- RII.function(temp.var, ineq.var='wscore',database=db.list$temp.2016)          # 'RII_2016'
      
      # ESTIMATE VALUES FOR 2018
      ses.results[1:4,22] <<- coef(svyby(~effectif, by=~windex2+intervention, design=db.list$temp.2018, FUN=svytotal, keep.var=T, na.rm=T))                # 'n_2018'
      ses.results[1:4,23] <<- coef(svyby(temp.lab, by=~windex2+intervention, design=db.list$temp.2018, FUN=svymean, keep.var=T, na.rm=T))                  # 'm_2018'
      ses.results[1:4,24:25] <<- confint(svyby(temp.lab, by=~windex2+intervention, design=db.list$temp.2018, FUN=svymean, keep.var=T, na.rm=T))                    # 'ci.low_2018' 'ci.up_2018'
      
      # Estimate difference Q5-Q1 and p-values for each stratum
      ses.results[c(Q5cas,Q5temoin),26] <<- c(ses.results[Q5cas,23]-ses.results[Q1cas,23],ses.results[Q5temoin,23]-ses.results[Q1temoin,23])     # 'Q5-Q1_2018'
      
      # Estimate p-value of the 2018 difference with a Chi2 test
      temp.formula <<- as.formula(paste('~',temp.var,'+windex2',sep=''))
      temp.chisq <<- subset(db.list$temp.2018 , intervention=='Inside Catchment')
      ses.results[Q5cas,27] <<- svychisq(temp.formula,design=temp.chisq)$p.value
      temp.chisq <<- subset(db.list$temp.2018 , intervention=='Outside Catchment')
      ses.results[Q5temoin,27] <<- svychisq(temp.formula,design=temp.chisq)$p.value                                   # 'p-val_2018'
      
      # Estimate concentration index 
      ses.results[c(Q5cas,Q5temoin),28] <<- RCI.function(temp.var, ineq.var='wscore',database=db.list$temp.2018)       #'RCI_2018'
      
      # Estimate Slope index of inequality (absolute inequality) and Relative index of inequality (relative inequality)
      ses.results[c(Q5cas,Q5temoin),29] <<- SII.function(temp.var, ineq.var='wscore',database=db.list$temp.2018)          # 'SII_2018'
      ses.results[c(Q5cas,Q5temoin),30] <<- RII.function(temp.var, ineq.var='wscore',database=db.list$temp.2018)         # 'RII_2018'
      
      # RCI_2014 to RCI_2018  for Row 2 to 1 (NA)
      ses.results[1,10] <<- ses.results[2,10]
      ses.results[1,19] <<- ses.results[2,19]
      ses.results[1,28] <<- ses.results[2,28]
      
      # RCI_2014 to RCI_2018  for Row 4 to 3 (NA)
      ses.results[3,10] <<- ses.results[4,10]
      ses.results[3,19] <<- ses.results[4,19]
      ses.results[3,28] <<- ses.results[4,28]
      
      # DIFF 
      ses.results[c(Q5cas,Q5temoin),33] <<- c(ses.results[Q5cas,32]-ses.results[Q1cas,32],ses.results[Q5temoin,32]-ses.results[Q1temoin,32])  # 'dif.in.dif(man)'
      
      # Perform difference in differences
      # First I apply the right formula 
      if (temp.var %in% child.vacc | temp.var %in% child.vitA  | temp.var %in% child.disease | temp.var %in% maternal.care | temp.var %in% co.coverage | temp.var %in% infant.breastf){
        temp.formula <<- as.formula(paste(temp.var,'~qwannee+windex2+qwannee*windex2'))}else{
          temp.formula <<- as.formula(paste(temp.var,'~qhannee+windex2+qhannee*windex2'))
        }
      # Then I do one model for each stratum
      m1.cas <<- svyglm(temp.formula, design=db.list$temp.did, subset=intervention==1, family=gaussian)
      m1.temoin <<- svyglm(temp.formula, design=db.list$temp.did, subset=intervention==0, family=gaussian)
      # Finally I store each of the results in the corresponding cell
      ses.results[c(Q5cas,Q5temoin),34] <<- c(summary(m1.cas)$coefficients[4,1],summary(m1.temoin)$coefficients[4,1]) # # 'dif.in.dif(coef)': Coefficient of Difference-in-Differences comparison (CHANGE IF WE ADD CONTROL VARIABLES)
      ses.results[c(Q5cas,Q5temoin),35] <<- c(summary(m1.cas)$coefficients[4,4], summary(m1.temoin)$coefficients[4,4]) # 'p-val_did': p-value of Difference-in-Differences comparison
      
      # ESTIMATE 2014-2018 trends
      # RCI 2014-2018
      ses.results$trends_rel[is.na(ses.results$RII_2018)] <<- (ses.results[c(1,3),28]-ses.results[c(1,3),10])/ses.results[c(1,3),10] # 'trends_rel'
      ses.results$trends_abs[is.na(ses.results$RII_2018)] <<- ses.results[c(1,3),28]-ses.results[c(1,3),10] # 'trends_abs'
      
      # SII 2014-2018
      ses.results$trends_rel[!is.na(ses.results$SII_2018)] <<- (ses.results[c(2,4),29]-ses.results[c(2,4),11])/ses.results[c(2,4),11] # 'trends_rel'
      ses.results$trends_abs[!is.na(ses.results$SII_2018)] <<- ses.results[c(2,4),29]-ses.results[c(2,4),11] # 'trends_abs'
      
      # Improve database
      ses.results[,4:ncol(ses.results)] <<- as.data.frame(lapply(ses.results[,4:ncol(ses.results)], as.numeric))
      ses.results[,c('n_2014','n_2016','n_2018')] <<- round(ses.results[,c('n_2014','n_2016','n_2018')],0)
      ses.results[,c('p-val_2014','RCI_2014','RII_2014','p-val_2016','RCI_2016','RII_2016','p-val_2018','RCI_2018','RII_2018','p-val_did')] <<- round(ses.results[,c('p-val_2014','RCI_2014','RII_2014','p-val_2016','RCI_2016','RII_2016','p-val_2018','RCI_2018','RII_2018','p-val_did')],3)
      ses.results[,c('m_2014','ci.low_2014', 'ci.up_2014', 'SII_2014','Q5-Q1_2014','m_2016','ci.low_2016', 'ci.up_2016','Q5-Q1_2016','SII_2016','m_2018','ci.low_2018', 'ci.up_2018','Q5-Q1_2018','SII_2018','trends_rel','trends_abs','dif.in.dif(man)','dif.in.dif(coef)')] <<- 100*round(ses.results[,c('m_2014','ci.low_2014', 'ci.up_2014', 'SII_2014','Q5-Q1_2014','m_2016','ci.low_2016', 'ci.up_2016','Q5-Q1_2016','SII_2016','m_2018','ci.low_2018', 'ci.up_2018','Q5-Q1_2018','SII_2018','trends_rel','trends_abs','dif.in.dif(man)','dif.in.dif(coef)')],4)
      ses.results[ses.results$indicator=='sought.treatment'|ses.results$indicator=='consultation.csb'|ses.results$indicator=='consultation.public',c('n_2014', 'm_2014', 'ci.low_2014', 'ci.up_2014', 'Q5-Q1_2014', 'p-val_2014', 'RCI_2014', 'SII_2014', 'RII_2014', 'trends_rel','trends_abs','dif.in.dif(man)', 'dif.in.dif(coef)', 'p-val_did')] <<- NA      #remove made up values 
      
      if(lang.translation == "France"){
        ses.results$catchment <<- ifelse(ses.results$catchment %in% 'Inside Catchment', "Zone d’intervention ", "Hors zone d’intervention")
      }
    } else {
      
      ses.results[] <<- NA;
      ses.results[, c(2:3,5,14,23,31:32)] <<- composite.df[composite.df$Type_of_result=="Economic inequalities", c(2:8)]
      
      if(lang.translation == "France"){
        ses.results$catchment <<- ifelse(ses.results$catchment %in% 'Inside Catchment', "Zone d’intervention ", "Hors zone d’intervention")
      }
      
    }
    
    
  }
  
  
}

# Initialisation function plot3 et 4
r.equity.plotDistance <- function(temp.var, lang.translation, composite, year) {
  
  # Nettoyer le dataframe
  dist3.results[] <<- NA; dist.results[] <<- NA; 
  
  # Ajouter d'autres colonnes -> dist3.results
  if (ncol(dist3.results)==15) {
    dist3.2021 <<- c("n_2021","m_2021","ci.low_2021","ci.up_2021", "trends_abs", "trends_rel")
    dist3.results <<- cbind(dist3.results[, 1:15], setNames( lapply(dist3.2021, function(x) x=as.numeric(NA)), dist3.2021) )
  }
  
  # Ajouter d'autres colonnes -> dist.results
  if (ncol(dist.results)==35) {
    dist.2021 <<- c("n_2021","m_2021","ci.low_2021","ci.up_2021", "Q5-Q1_2021", "p-val_2021", "RCI_2021", "SII_2021", "RII_2021", names(dist.results)[31:35])
    dist.results <<- cbind(dist.results[, 1:30], setNames( lapply(dist.2021, function(x) x=as.numeric(NA)), dist.2021) )
  }
  
  if (year == 2020) {
    
    if (composite==FALSE) {
      
      r.db.list(temp.var, year)
      
      #------------------------------
      # E. Distance Trends 2014-2018
      #------------------------------
      
      dist3.results[1:6,1] <<- temp.var
      dist3.results[1:6,2] <<- svyby(~effectif, by=~csb.dist.cat+intervention, design=db.list$temp.2014, FUN=svytotal, keep.var=T, na.rm=T)$ csb.dist.cat
      dist3.results[1:6,3] <<- svyby(~effectif, by=~csb.dist.cat+intervention, design=db.list$temp.2014, FUN=svytotal, keep.var=T, na.rm=T)$ intervention
      
      verif.dist3 <<- sum(as.numeric(coef(svyby(temp.lab, by=~csb.dist.cat+intervention, design=db.list$temp.2014, FUN=svymean, keep.var=T, na.rm=T))))
      if (verif.dist3==0) {
        
        # Estimate values for 2014 
        if(length(coef(svyby(~effectif, by=~csb.dist.cat+intervention, design=db.list$temp.2014, FUN=svytotal, keep.var=T, na.rm=T)))==6){
          dist3.results[1:6,4] <<- coef(svyby(~effectif, by=~csb.dist.cat+intervention, design=db.list$temp.2014, FUN=svytotal, keep.var=T, na.rm=T))   # 'n_2014'
          dist3.results[1:6,5:7] <<- NA
        }
        
      } else {
        
        # Estimate values for 2014 
        if(length(coef(svyby(~effectif, by=~csb.dist.cat+intervention, design=db.list$temp.2014, FUN=svytotal, keep.var=T, na.rm=T)))==6){
          dist3.results[1:6,4] <<- coef(svyby(~effectif, by=~csb.dist.cat+intervention, design=db.list$temp.2014, FUN=svytotal, keep.var=T, na.rm=T))   # 'n_2014'
          dist3.results[1:6,5] <<- coef(svyby(temp.lab, by=~csb.dist.cat+intervention, design=db.list$temp.2014, FUN=svymean, keep.var=T, na.rm=T))     # 'm_2014'
          dist3.results[1:6,6:7] <<- confint(svyby(temp.lab, by=~csb.dist.cat+intervention, design=db.list$temp.2014, FUN=svymean, keep.var=T, na.rm=T))       # 'ci.low_2014' 'ci.up_2014'
        }
        
      }
      
      # Estimate values for 2016
      if(length(coef(svyby(~effectif, by=~csb.dist.cat+intervention, design=db.list$temp.2016, FUN=svytotal, keep.var=T, na.rm=T)))==6){
        dist3.results[1:6,8] <<- coef(svyby(~effectif, by=~csb.dist.cat+intervention, design=db.list$temp.2016, FUN=svytotal, keep.var=T, na.rm=T))    # 'n_2016'
        dist3.results[1:6,9] <<- coef(svyby(temp.lab, by=~csb.dist.cat+intervention, design=db.list$temp.2016, FUN=svymean, keep.var=T, na.rm=T))      # 'm_2016'
        dist3.results[1:6,10:11] <<- confint(svyby(temp.lab, by=~csb.dist.cat+intervention, design=db.list$temp.2016, FUN=svymean, keep.var=T, na.rm=T))       # 'ci.low_2016' 'ci.up_2016'
      }
      # Estimate values for 2018
      if(length(coef(svyby(~effectif, by=~csb.dist.cat+intervention, design=db.list$temp.2018, FUN=svytotal, keep.var=T, na.rm=T)))==6){
        dist3.results[1:6,12] <<- coef(svyby(~effectif, by=~csb.dist.cat+intervention, design=db.list$temp.2018, FUN=svytotal, keep.var=T, na.rm=T))    # 'n_2018'
        dist3.results[1:6,13] <<- coef(svyby(temp.lab, by=~csb.dist.cat+intervention, design=db.list$temp.2018, FUN=svymean, keep.var=T, na.rm=T))      # 'm_2018'
        dist3.results[1:6,14:15] <<- confint(svyby(temp.lab, by=~csb.dist.cat+intervention, design=db.list$temp.2018, FUN=svymean, keep.var=T, na.rm=T))       # 'ci.low_2018' 'ci.up_2018'
      }
      
      if (sum(as.numeric(coef(svyby(temp.lab, by=~csb.dist.cat+intervention, design=db.list$temp.2021, FUN=svymean, keep.var=T, na.rm=T)))) == 0) {
        
        # Estimate values for 2021
        if(length(coef(svyby(~effectif, by=~csb.dist.cat+intervention, design=db.list$temp.2021, FUN=svytotal, keep.var=T, na.rm=T)))==6){
          dist3.results[1:6,16] <<- coef(svyby(~effectif, by=~csb.dist.cat+intervention, design=db.list$temp.2021, FUN=svytotal, keep.var=T, na.rm=T))    # 'n_2021'
          dist3.results[1:6,17:19] <<- NA
        }
        
        # Estimate values for trends 2014-2021
        dist3.results[1:6,20] <<- dist3.results[1:6,13]-dist3.results[1:6,5]                              # 'trends_abs'
        dist3.results[1:6,21] <<- (dist3.results[1:6,13]-dist3.results[1:6,5])/dist3.results[1:6,5]           # 'trends_rel'
        
      }else {
        
        # Estimate values for 2021
        if(length(coef(svyby(~effectif, by=~csb.dist.cat+intervention, design=db.list$temp.2021, FUN=svytotal, keep.var=T, na.rm=T)))==6){
          dist3.results[1:6,16] <<- coef(svyby(~effectif, by=~csb.dist.cat+intervention, design=db.list$temp.2021, FUN=svytotal, keep.var=T, na.rm=T))    # 'n_2021'
          dist3.results[1:6,17] <<- coef(svyby(temp.lab, by=~csb.dist.cat+intervention, design=db.list$temp.2021, FUN=svymean, keep.var=T, na.rm=T))      # 'm_2021'
          dist3.results[1:6,18:19] <<- confint(svyby(temp.lab, by=~csb.dist.cat+intervention, design=db.list$temp.2021, FUN=svymean, keep.var=T, na.rm=T))       # 'ci.low_2021' 'ci.up_2021'
        }
        
        if (verif.dist3 == 0) {
          # Estimate values for trends 2014-2021
          dist3.results[1:6,20] <<- dist3.results[1:6,17]-dist3.results[1:6,9]                              # 'trends_abs'
          dist3.results[1:6,21] <<- (dist3.results[1:6,17]-dist3.results[1:6,9])/dist3.results[1:6,9]           # 'trends_rel'
        } else {
          # Estimate values for trends 2014-2021
          dist3.results[1:6,20] <<- dist3.results[1:6,17]-dist3.results[1:6,5]                              # 'trends_abs'
          dist3.results[1:6,21] <<- (dist3.results[1:6,17]-dist3.results[1:6,5])/dist3.results[1:6,5]           # 'trends_rel'
        }
        
      }
      
      # # Rename column
      # names(dist3.results)[names(dist3.results)=="V20"] <<- "trends_abs"
      # names(dist3.results)[names(dist3.results)=="V21"] <<- "trends_rel"
      
      # Improve database
      dist3.results[,4:ncol(dist3.results)] <<- as.data.frame(lapply(dist3.results[,4:ncol(dist3.results)], as.numeric))
      dist3.results[,c('n_2014','n_2016','n_2018','n_2021')] <<- round(dist3.results[,c('n_2014','n_2016','n_2018','n_2021')],0)
      dist3.results[,c('m_2014','ci.low_2014', 'ci.up_2014','m_2016','ci.low_2016', 'ci.up_2016','m_2018','ci.low_2018', 'ci.up_2018','m_2021','ci.low_2021', 'ci.up_2021','trends_abs','trends_rel')] <<- 100*round(dist3.results[,c('m_2014','ci.low_2014', 'ci.up_2014','m_2016','ci.low_2016', 'ci.up_2016','m_2018','ci.low_2018', 'ci.up_2018','m_2021','ci.low_2021', 'ci.up_2021','trends_abs','trends_rel')],4)
      dist3.results[dist3.results$indicator=='sought.treatment'|dist3.results$indicator=='consultation.csb'|dist3.results$indicator=='consultation.public',c('n_2014', 'm_2014', 'ci.low_2014', 'ci.up_2014')] <<- NA      #remove made up values 
      
      if(lang.translation == "France"){
        dist3.results$catchment <<- ifelse(dist3.results$catchment %in% 'Inside Catchment', "Zone d’intervention ", "Hors zone d’intervention")
      }
      
      #--------------------------------------
      # F. Geographic Inequalities 2014-2021                 
      #--------------------------------------
      
      dist.results[1:4,1] <<- temp.var;
      dist.results[1:4,2] <<- svyby(~effectif, by=~csb.dist.q+intervention, design=db.list$temp.2014, FUN=svytotal, keep.var=T, na.rm=T)$ csb.dist.q
      dist.results[1:4,3] <<- svyby(~effectif, by=~csb.dist.q+intervention, design=db.list$temp.2014, FUN=svytotal, keep.var=T, na.rm=T)$ intervention
      
      # Variable estimate difference Q5-Q1 and p-values for each stratum
      Q1cas <<- 1; Q5cas <<- 2; Q1temoin <<- 3; Q5temoin <<- 4;
      verif.dist <<- sum(as.numeric(coef(svyby(temp.lab, by=~csb.dist.q+intervention, design=db.list$temp.2014, FUN=svymean, keep.var=T, na.rm=T))))
      if (verif.dist==0) {
        
        # ESTIMATE VALUES FOR 2014
        dist.results[1:4,4] <<- coef(svyby(~effectif, by=~csb.dist.q+intervention, design=db.list$temp.2014, FUN=svytotal, keep.var=T, na.rm=T))         # 'n_2014'
        dist.results[1:4,5:12] <<- NA             # 'ci.low_2014' 'ci.up_2014'
        
      } else {
        
        # ESTIMATE VALUES FOR 2014
        dist.results[1:4,4] <<- coef(svyby(~effectif, by=~csb.dist.q+intervention, design=db.list$temp.2014, FUN=svytotal, keep.var=T, na.rm=T))         # 'n_2014'
        dist.results[1:4,5] <<- coef(svyby(temp.lab, by=~csb.dist.q+intervention, design=db.list$temp.2014, FUN=svymean, keep.var=T, na.rm=T))           # 'm_2014'
        dist.results[1:4,6:7] <<- confint(svyby(temp.lab, by=~csb.dist.q+intervention, design=db.list$temp.2014, FUN=svymean, keep.var=T, na.rm=T))             # 'ci.low_2014' 'ci.up_2014'
        
        # Estimate difference Q5-Q1 and p-values for each stratum
        dist.results[c(Q5cas,Q5temoin),8] <<- c(dist.results[Q5cas,5]-dist.results[Q1cas,5],dist.results[Q5temoin,5]-dist.results[Q1temoin,5])  # 'Q5-Q1_2014'
        
        # Estimate p-value of the 2014 difference with a Chi2 test
        temp.formula <<- as.formula(paste('~',temp.var,'+csb.dist.q',sep=''))
        temp.chisq <<- subset(db.list$temp.2014, intervention=='Inside Catchment')
        dist.results[Q5cas,9] <<- svychisq(temp.formula,design=temp.chisq)$p.value
        temp.chisq <<- subset(db.list$temp.2014, intervention=='Outside Catchment')
        dist.results[Q5temoin,9] <<- svychisq(temp.formula,design=temp.chisq)$p.value
        
        # Estimate concentration index 
        dist.results[c(Q5cas,Q5temoin),10] <<- RCI.function(temp.var, ineq.var='csb.dist',database=db.list$temp.2014)     #'RCI_2014'
        
        # Estimate Slope index of inequality (absolute inequality) and Relative index of inequality (relative inequality)
        dist.results[c(Q5cas,Q5temoin),11] <<- SII.function(temp.var, ineq.var='csb.dist',database=db.list$temp.2014)         # 'SII_2014'
        dist.results[c(Q5cas,Q5temoin),12] <<- RII.function(temp.var, ineq.var='csb.dist',database=db.list$temp.2014)          # 'RII_2014'
        
      }
      
      # ESTIMATE VALUES FOR 2016
      dist.results[1:4,13] <<- coef(svyby(~effectif, by=~csb.dist.q+intervention, design=db.list$temp.2016, FUN=svytotal, keep.var=T, na.rm=T))                # 'n_2016'
      dist.results[1:4,14] <<- coef(svyby(temp.lab, by=~csb.dist.q+intervention, design=db.list$temp.2016, FUN=svymean, keep.var=T, na.rm=T))                  # 'm_2016'
      dist.results[1:4,15:16] <<- confint(svyby(temp.lab, by=~csb.dist.q+intervention, design=db.list$temp.2016, FUN=svymean, keep.var=T, na.rm=T))                    # 'ci.low_2016' 'ci.up_2016'
      
      # Estimate difference Q5-Q1 and p-values for each stratum
      dist.results[c(Q5cas,Q5temoin),17] <<- c(dist.results[Q5cas,14]-dist.results[Q1cas,14],dist.results[Q5temoin,14]-dist.results[Q1temoin,14])     # 'Q5-Q1_2016'
      
      # Estimate p-value of the 2016 difference with a Chi2 test
      temp.formula <<- as.formula(paste('~',temp.var,'+csb.dist.q',sep=''))
      temp.chisq <<- subset(db.list$temp.2016 , intervention=='Inside Catchment')
      dist.results[Q5cas,18] <<- svychisq(temp.formula,design=temp.chisq)$p.value
      temp.chisq <<- subset(db.list$temp.2016 , intervention=='Outside Catchment')
      dist.results[Q5temoin,18] <<- svychisq(temp.formula,design=temp.chisq)$p.value                                   # 'p-val_2016'
      
      # Estimate concentration index 
      dist.results[c(Q5cas,Q5temoin),19] <<- RCI.function(temp.var, ineq.var='csb.dist',database=db.list$temp.2016)      #'RCI_2016'
      
      # Estimate Slope index of inequality (absolute inequality) and Relative index of inequality (relative inequality)
      dist.results[c(Q5cas,Q5temoin),20] <<- SII.function(temp.var, ineq.var='csb.dist',database=db.list$temp.2016)          # 'SII_2016'
      dist.results[c(Q5cas,Q5temoin),21] <<- RII.function(temp.var, ineq.var='csb.dist',database=db.list$temp.2016)          # 'RII_2016'
      
      # ESTIMATE VALUES FOR 2018
      dist.results[1:4,22] <<- coef(svyby(~effectif, by=~csb.dist.q+intervention, design=db.list$temp.2018, FUN=svytotal, keep.var=T, na.rm=T))                # 'n_2018'
      dist.results[1:4,23] <<- coef(svyby(temp.lab, by=~csb.dist.q+intervention, design=db.list$temp.2018, FUN=svymean, keep.var=T, na.rm=T))                  # 'm_2018'
      dist.results[1:4,24:25] <<- confint(svyby(temp.lab, by=~csb.dist.q+intervention, design=db.list$temp.2018, FUN=svymean, keep.var=T, na.rm=T))                    # 'ci.low_2018' 'ci.up_2018'
      
      # Estimate difference Q5-Q1 and p-values for each stratum
      dist.results[c(Q5cas,Q5temoin),26] <<- c(dist.results[Q5cas,23]-dist.results[Q1cas,23],dist.results[Q5temoin,23]-dist.results[Q1temoin,23])     # 'Q5-Q1_2018'
      
      # Estimate p-value of the 2018 difference with a Chi2 test
      temp.formula <<- as.formula(paste('~',temp.var,'+csb.dist.q',sep=''))
      temp.chisq <<- subset(db.list$temp.2018 , intervention=='Inside Catchment')
      dist.results[Q5cas,27] <<- svychisq(temp.formula,design=temp.chisq)$p.value
      temp.chisq <<- subset(db.list$temp.2018 , intervention=='Outside Catchment')
      dist.results[Q5temoin,27] <<- svychisq(temp.formula,design=temp.chisq)$p.value                                   # 'p-val_2018'
      
      # Estimate concentration index 
      dist.results[c(Q5cas,Q5temoin),28] <<- RCI.function(temp.var, ineq.var='csb.dist',database=db.list$temp.2018)      #'RCI_2018'
      
      # Estimate Slope index of inequality (absolute inequality) and Relative index of inequality (relative inequality)
      dist.results[c(Q5cas,Q5temoin),29] <<- SII.function(temp.var, ineq.var='csb.dist',database=db.list$temp.2018)          # 'SII_2018'
      dist.results[c(Q5cas,Q5temoin),30] <<- RII.function(temp.var, ineq.var='csb.dist',database=db.list$temp.2018)          # 'RII_2018'
      
      if (sum(as.numeric(coef(svyby(temp.lab, by=~csb.dist.q+intervention, design=db.list$temp.2021, FUN=svymean, keep.var=T, na.rm=T))))==0) {
        
        # ESTIMATE VALUES FOR 2021
        dist.results[1:4,31] <<- coef(svyby(~effectif, by=~csb.dist.q+intervention, design=db.list$temp.2021, FUN=svytotal, keep.var=T, na.rm=T))                # 'n_2021'
        dist.results[1:4,32:39] <<- NA
        
        # RCI_2014 to RCI_2018  for Row 2 to 1 (NA)
        dist.results[1,10] <<- dist.results[2,10]
        dist.results[1,19] <<- dist.results[2,19]
        dist.results[1,28] <<- dist.results[2,28]
        dist.results[1,37] <<- dist.results[2,37]
        
        # RCI_2014 to RCI_2018  for Row 4 to 3 (NA)
        dist.results[3,10] <<- dist.results[4,10]
        dist.results[3,19] <<- dist.results[4,19]
        dist.results[3,28] <<- dist.results[4,28]
        dist.results[3,37] <<- dist.results[4,37]
        
        # DIFF
        dist.results[c(Q5cas,Q5temoin),42] <<- c(dist.results[Q5cas,41]-dist.results[Q1cas,41],dist.results[Q5temoin,41]-dist.results[Q1temoin,41])  # 'dif.in.dif(man)'
        
        # Perform difference in differences
        # First I apply the right formula 
        if (temp.var %in% child.vacc | temp.var %in% child.vitA  | temp.var %in% child.disease | temp.var %in% maternal.care | temp.var %in% co.coverage | temp.var %in% infant.breastf){
          temp.formula <<- as.formula(paste(temp.var,'~qwannee+csb.dist.q+qwannee*csb.dist.q'))}else{
            temp.formula <<- as.formula(paste(temp.var,'~qhannee+csb.dist.q+qhannee*csb.dist.q'))
          }
        # Then I do one model for each stratum
        m1.cas <<- svyglm(temp.formula, design=db.list$temp.did, subset=intervention==1, family=gaussian)
        m1.temoin <<- svyglm(temp.formula, design=db.list$temp.did, subset=intervention==0, family=gaussian)
        # Finally I store each of the results in the corresponding cell
        dist.results[c(Q5cas,Q5temoin),43] <<- c(summary(m1.cas)$coefficients[4,1],summary(m1.temoin)$coefficients[4,1]) # # 'dif.in.dif(coef)': Coefficient of Difference-in-Differences comparison (CHANGE IF WE ADD CONTROL VARIABLES)
        dist.results[c(Q5cas,Q5temoin),44] <<- c(summary(m1.cas)$coefficients[4,4], summary(m1.temoin)$coefficients[4,4]) # 'p-val_did': p-value of Difference-in-Differences comparison
        
        # ESTIMATE 2014-2018 trends
        # RCI 2014-2018
        dist.results$trends_rel[is.na(dist.results$RII_2018)] <<- (dist.results[c(1,3),28]-dist.results[c(1,3),10])/dist.results[c(1,3),10] # 'trends_rel'
        dist.results$trends_abs[is.na(dist.results$RII_2018)] <<- dist.results[c(1,3),28]-dist.results[c(1,3),10] # 'trends_abs'
        
        # SII 2014-2018
        dist.results$trends_rel[!is.na(dist.results$SII_2018)] <<- (dist.results[c(2,4),29]-dist.results[c(2,4),11])/dist.results[c(2,4),11] # 'trends_rel'
        dist.results$trends_abs[!is.na(dist.results$SII_2018)] <<- dist.results[c(2,4),29]-dist.results[c(2,4),11] # 'trends_abs'
        
      }else {
        
        # ESTIMATE VALUES FOR 2021
        dist.results[1:4,31] <<- coef(svyby(~effectif, by=~csb.dist.q+intervention, design=db.list$temp.2021, FUN=svytotal, keep.var=T, na.rm=T))                # 'n_2021'
        dist.results[1:4,32] <<- coef(svyby(temp.lab, by=~csb.dist.q+intervention, design=db.list$temp.2021, FUN=svymean, keep.var=T, na.rm=T))                  # 'm_2021'
        dist.results[1:4,33:34] <<- confint(svyby(temp.lab, by=~csb.dist.q+intervention, design=db.list$temp.2021, FUN=svymean, keep.var=T, na.rm=T))                    # 'ci.low_2021' 'ci.up_2021'
        
        # Estimate difference Q5-Q1 and p-values for each stratum
        dist.results[c(Q5cas,Q5temoin),35] <<- c(dist.results[Q5cas,32]-dist.results[Q1cas,32],dist.results[Q5temoin,32]-dist.results[Q1temoin,32])     # 'Q5-Q1_2021'
        
        # Estimate p-value of the 2021 difference with a Chi2 test
        temp.formula <<- as.formula(paste('~',temp.var,'+csb.dist.q',sep=''))
        temp.chisq <<- subset(db.list$temp.2021 , intervention=='Inside Catchment')
        dist.results[Q5cas,36] <<- svychisq(temp.formula,design=temp.chisq)$p.value
        temp.chisq <<- subset(db.list$temp.2021 , intervention=='Outside Catchment')
        dist.results[Q5temoin,36] <<- svychisq(temp.formula,design=temp.chisq)$p.value                                   # 'p-val_2021'
        
        # Estimate concentration index 
        dist.results[c(Q5cas,Q5temoin),37] <<- RCI.function(temp.var, ineq.var='csb.dist',database=db.list$temp.2021)      #'RCI_2021'
        
        # Estimate Slope index of inequality (absolute inequality) and Relative index of inequality (relative inequality)
        dist.results[c(Q5cas,Q5temoin),38] <<- SII.function(temp.var, ineq.var='csb.dist',database=db.list$temp.2021)          # 'SII_2021'
        dist.results[c(Q5cas,Q5temoin),39] <<- RII.function(temp.var, ineq.var='csb.dist',database=db.list$temp.2021)          # 'RII_2021'
        
        # RCI_2014 to RCI_2018  for Row 2 to 1 (NA)
        dist.results[1,10] <<- dist.results[2,10]
        dist.results[1,19] <<- dist.results[2,19]
        dist.results[1,28] <<- dist.results[2,28]
        dist.results[1,37] <<- dist.results[2,37]
        
        # RCI_2014 to RCI_2018  for Row 4 to 3 (NA)
        dist.results[3,10] <<- dist.results[4,10]
        dist.results[3,19] <<- dist.results[4,19]
        dist.results[3,28] <<- dist.results[4,28]
        dist.results[3,37] <<- dist.results[4,37]
        
        # DIFF
        dist.results[c(Q5cas,Q5temoin),42] <<- c(dist.results[Q5cas,41]-dist.results[Q1cas,41],dist.results[Q5temoin,41]-dist.results[Q1temoin,41])  # 'dif.in.dif(man)'
        
        # Perform difference in differences
        # First I apply the right formula 
        if (temp.var %in% child.vacc | temp.var %in% child.vitA  | temp.var %in% child.disease | temp.var %in% maternal.care | temp.var %in% co.coverage | temp.var %in% infant.breastf){
          temp.formula <<- as.formula(paste(temp.var,'~qwannee+csb.dist.q+qwannee*csb.dist.q'))}else{
            temp.formula <<- as.formula(paste(temp.var,'~qhannee+csb.dist.q+qhannee*csb.dist.q'))
          }
        # Then I do one model for each stratum
        m1.cas <<- svyglm(temp.formula, design=db.list$temp.did, subset=intervention==1, family=gaussian)
        m1.temoin <<- svyglm(temp.formula, design=db.list$temp.did, subset=intervention==0, family=gaussian)
        # Finally I store each of the results in the corresponding cell
        dist.results[c(Q5cas,Q5temoin),43] <<- c(summary(m1.cas)$coefficients[4,1],summary(m1.temoin)$coefficients[4,1]) # # 'dif.in.dif(coef)': Coefficient of Difference-in-Differences comparison (CHANGE IF WE ADD CONTROL VARIABLES)
        dist.results[c(Q5cas,Q5temoin),44] <<- c(summary(m1.cas)$coefficients[4,4], summary(m1.temoin)$coefficients[4,4]) # 'p-val_did': p-value of Difference-in-Differences comparison
        
        if (verif.dist==0) {
          
          # ESTIMATE 2016-2021 trends
          # RCI 2016-2021
          dist.results$trends_rel[is.na(dist.results$RII_2021)] <- (dist.results[c(1,3),37]-dist.results[c(1,3),19])/dist.results[c(1,3),19] # 'trends_rel'
          dist.results$trends_abs[is.na(dist.results$RII_2021)] <- dist.results[c(1,3),37]-dist.results[c(1,3),19] # 'trends_abs'
          
          # SII 2016-2021
          dist.results$trends_rel[!is.na(dist.results$SII_2021)] <- (dist.results[c(2,4),38]-dist.results[c(2,4),20])/dist.results[c(2,4),20] # 'trends_rel'
          dist.results$trends_abs[!is.na(dist.results$SII_2021)] <- dist.results[c(2,4),38]-dist.results[c(2,4),20] # 'trends_abs'
          
        } else {
          
          # ESTIMATE 2014-2021 trends
          # RCI 2014-2021
          dist.results$trends_rel[is.na(dist.results$RII_2021)] <<- (dist.results[c(1,3),37]-dist.results[c(1,3),10])/dist.results[c(1,3),10] # 'trends_rel'
          dist.results$trends_abs[is.na(dist.results$RII_2021)] <<- dist.results[c(1,3),37]-dist.results[c(1,3),10] # 'trends_abs'
          
          # SII 2014-2021
          dist.results$trends_rel[!is.na(dist.results$SII_2021)] <<- (dist.results[c(2,4),38]-dist.results[c(2,4),11])/dist.results[c(2,4),11] # 'trends_rel'
          dist.results$trends_abs[!is.na(dist.results$SII_2021)] <<- dist.results[c(2,4),38]-dist.results[c(2,4),11] # 'trends_abs'
          
        }
        
      }
      
      # Improve database
      dist.results[,4:ncol(dist.results)] <<- as.data.frame(lapply(dist.results[,4:ncol(dist.results)], as.numeric))
      dist.results[,c('n_2014','n_2016','n_2018','n_2021')] <<- round(dist.results[,c('n_2014','n_2016','n_2018','n_2021')],0)
      dist.results[,c('p-val_2014','RCI_2014','RII_2014','p-val_2016','RCI_2016','RII_2016','p-val_2018','RCI_2018','RII_2018','p-val_2021','RCI_2021','RII_2021','p-val_did')] <<- round(dist.results[,c('p-val_2014','RCI_2014','RII_2014','p-val_2016','RCI_2016','RII_2016','p-val_2018','RCI_2018','RII_2018','p-val_2021','RCI_2021','RII_2021','p-val_did')],3)
      dist.results[,c('m_2014','ci.low_2014', 'ci.up_2014', 'SII_2014','Q5-Q1_2014','m_2016','ci.low_2016', 'ci.up_2016','Q5-Q1_2016','SII_2016','m_2018','ci.low_2018', 'ci.up_2018','Q5-Q1_2018','SII_2018','m_2021','ci.low_2021', 'ci.up_2021','Q5-Q1_2021','SII_2021','trends_rel','trends_abs','dif.in.dif(man)','dif.in.dif(coef)')] <<- 100*round(dist.results[,c('m_2014','ci.low_2014', 'ci.up_2014', 'SII_2014','Q5-Q1_2014','m_2016','ci.low_2016', 'ci.up_2016','Q5-Q1_2016','SII_2016','m_2018','ci.low_2018', 'ci.up_2018','Q5-Q1_2018','SII_2018','m_2021','ci.low_2021', 'ci.up_2021','Q5-Q1_2021','SII_2021','trends_rel','trends_abs','dif.in.dif(man)','dif.in.dif(coef)')],4)
      dist.results[dist.results$indicator=='sought.treatment'|dist.results$indicator=='consultation.csb'|dist.results$indicator=='consultation.public',c('n_2014', 'm_2014', 'ci.low_2014', 'ci.up_2014', 'Q5-Q1_2014', 'p-val_2014', 'RCI_2014', 'SII_2014', 'RII_2014', 'trends_rel','trends_abs','dif.in.dif(man)', 'dif.in.dif(coef)', 'p-val_did')] <<- NA      #remove made up values 
      
      if(lang.translation == "France"){
        dist.results$catchment <<- ifelse(dist.results$catchment %in% 'Inside Catchment', "Zone d’intervention ", "Hors zone d’intervention")
      }
      
    }else{
      
      dist.results[] <<- NA;
      dist.results[, c(2:3,5,14,23,32,40:41)] <<- composite.df[composite.df$Type_of_result=="Geographic inequalities", c(2:8)]
      
      if(lang.translation == "France"){
        dist.results$catchment <<- ifelse(dist.results$catchment %in% 'Inside Catchment', "Zone d’intervention ", "Hors zone d’intervention")
      }
      
    }
    
  } else {
    
    if (composite==FALSE) {
      
      r.db.list(temp.var, year)
      
      #------------------------------
      # E. Distance Trends 2014-2018
      #------------------------------
      dist3.results[1:6,1] <<- temp.var
      dist3.results[1:6,2] <<- svyby(~effectif, by=~csb.dist.cat+intervention, design=db.list$temp.2014, FUN=svytotal, keep.var=T, na.rm=T)$ csb.dist.cat
      dist3.results[1:6,3] <<- svyby(~effectif, by=~csb.dist.cat+intervention, design=db.list$temp.2014, FUN=svytotal, keep.var=T, na.rm=T)$ intervention
      
      # Estimate values for 2014 
      if(length(coef(svyby(~effectif, by=~csb.dist.cat+intervention, design=db.list$temp.2014, FUN=svytotal, keep.var=T, na.rm=T)))==6){
        dist3.results[1:6,4] <<- coef(svyby(~effectif, by=~csb.dist.cat+intervention, design=db.list$temp.2014, FUN=svytotal, keep.var=T, na.rm=T))   # 'n_2014'
        dist3.results[1:6,5] <<- coef(svyby(temp.lab, by=~csb.dist.cat+intervention, design=db.list$temp.2014, FUN=svymean, keep.var=T, na.rm=T))     # 'm_2014'
        dist3.results[1:6,6:7] <<- confint(svyby(temp.lab, by=~csb.dist.cat+intervention, design=db.list$temp.2014, FUN=svymean, keep.var=T, na.rm=T))       # 'ci.low_2014' 'ci.up_2014'
      }
      # Estimate values for 2016
      if(length(coef(svyby(~effectif, by=~csb.dist.cat+intervention, design=db.list$temp.2016, FUN=svytotal, keep.var=T, na.rm=T)))==6){
        dist3.results[1:6,8] <<- coef(svyby(~effectif, by=~csb.dist.cat+intervention, design=db.list$temp.2016, FUN=svytotal, keep.var=T, na.rm=T))    # 'n_2016'
        dist3.results[1:6,9] <<- coef(svyby(temp.lab, by=~csb.dist.cat+intervention, design=db.list$temp.2016, FUN=svymean, keep.var=T, na.rm=T))      # 'm_2016'
        dist3.results[1:6,10:11] <<- confint(svyby(temp.lab, by=~csb.dist.cat+intervention, design=db.list$temp.2016, FUN=svymean, keep.var=T, na.rm=T))       # 'ci.low_2016' 'ci.up_2016'
      }
      # Estimate values for 2018
      if(length(coef(svyby(~effectif, by=~csb.dist.cat+intervention, design=db.list$temp.2018, FUN=svytotal, keep.var=T, na.rm=T)))==6){
        dist3.results[1:6,12] <<- coef(svyby(~effectif, by=~csb.dist.cat+intervention, design=db.list$temp.2018, FUN=svytotal, keep.var=T, na.rm=T))    # 'n_2018'
        dist3.results[1:6,13] <<- coef(svyby(temp.lab, by=~csb.dist.cat+intervention, design=db.list$temp.2018, FUN=svymean, keep.var=T, na.rm=T))      # 'm_2018'
        dist3.results[1:6,14:15] <<- confint(svyby(temp.lab, by=~csb.dist.cat+intervention, design=db.list$temp.2018, FUN=svymean, keep.var=T, na.rm=T))       # 'ci.low_2018' 'ci.up_2018'
      }
      
      # Estimate values for trends 2014-2018
      dist3.results[1:6,20] <<- dist3.results[1:6,13]-dist3.results[1:6,5]                              # 'trends_abs'
      dist3.results[1:6,21] <<- (dist3.results[1:6,13]-dist3.results[1:6,5])/dist3.results[1:6,5]           # 'trends_rel'
      
      # # Rename column
      # names(dist3.results)[names(dist3.results)=="V16"] <<- "trends_abs"
      # names(dist3.results)[names(dist3.results)=="V17"] <<- "trends_rel"
      
      # Improve database
      dist3.results[,4:ncol(dist3.results)] <<- as.data.frame(lapply(dist3.results[,4:ncol(dist3.results)], as.numeric))
      dist3.results[,c('n_2014','n_2016','n_2018')] <<- round(dist3.results[,c('n_2014','n_2016','n_2018')],0)
      dist3.results[,c('m_2014','ci.low_2014', 'ci.up_2014','m_2016','ci.low_2016', 'ci.up_2016','m_2018','ci.low_2018', 'ci.up_2018','trends_abs','trends_rel')] <<- 100*round(dist3.results[,c('m_2014','ci.low_2014', 'ci.up_2014','m_2016','ci.low_2016', 'ci.up_2016','m_2018','ci.low_2018', 'ci.up_2018','trends_abs','trends_rel')],4)
      dist3.results[dist3.results$indicator=='sought.treatment'|dist3.results$indicator=='consultation.csb'|dist3.results$indicator=='consultation.public',c('n_2014', 'm_2014', 'ci.low_2014', 'ci.up_2014')] <<- NA      #remove made up values 
      
      if(lang.translation == "France"){
        dist3.results$catchment <<- ifelse(dist3.results$catchment %in% 'Inside Catchment', "Zone d’intervention ", "Hors zone d’intervention")
      }
      
      #--------------------------------------
      # F. Geographic Inequalities 2014-2018                 
      #--------------------------------------
      dist.results[] <<- NA; dist.results[1:4,1] <<- temp.var;
      dist.results[1:4,2] <<- svyby(~effectif, by=~csb.dist.q+intervention, design=db.list$temp.2014, FUN=svytotal, keep.var=T, na.rm=T)$ csb.dist.q
      dist.results[1:4,3] <<- svyby(~effectif, by=~csb.dist.q+intervention, design=db.list$temp.2014, FUN=svytotal, keep.var=T, na.rm=T)$ intervention
      
      # ESTIMATE VALUES FOR 2014
      dist.results[1:4,4] <<- coef(svyby(~effectif, by=~csb.dist.q+intervention, design=db.list$temp.2014, FUN=svytotal, keep.var=T, na.rm=T))         # 'n_2014'
      dist.results[1:4,5] <<- coef(svyby(temp.lab, by=~csb.dist.q+intervention, design=db.list$temp.2014, FUN=svymean, keep.var=T, na.rm=T))           # 'm_2014'
      dist.results[1:4,6:7] <<- confint(svyby(temp.lab, by=~csb.dist.q+intervention, design=db.list$temp.2014, FUN=svymean, keep.var=T, na.rm=T))             # 'ci.low_2014' 'ci.up_2014'
      
      # Estimate difference Q5-Q1 and p-values for each stratum
      Q1cas <<- 1; Q5cas <<- 2; Q1temoin <<- 3; Q5temoin <<- 4;
      dist.results[c(Q5cas,Q5temoin),8] <<- c(dist.results[Q5cas,5]-dist.results[Q1cas,5],dist.results[Q5temoin,5]-dist.results[Q1temoin,5])  # 'Q5-Q1_2014'
      
      # Estimate p-value of the 2014 difference with a Chi2 test
      temp.formula <<- as.formula(paste('~',temp.var,'+csb.dist.q',sep=''))
      temp.chisq <<- subset(db.list$temp.2014, intervention=='Inside Catchment')
      dist.results[Q5cas,9] <<- svychisq(temp.formula,design=temp.chisq)$p.value
      temp.chisq <<- subset(db.list$temp.2014, intervention=='Outside Catchment')
      dist.results[Q5temoin,9] <<- svychisq(temp.formula,design=temp.chisq)$p.value
      
      # Estimate concentration index 
      dist.results[c(Q5cas,Q5temoin),10] <<- RCI.function(temp.var, ineq.var='csb.dist',database=db.list$temp.2014)     #'RCI_2014'
      
      # Estimate Slope index of inequality (absolute inequality) and Relative index of inequality (relative inequality)
      dist.results[c(Q5cas,Q5temoin),11] <<- SII.function(temp.var, ineq.var='csb.dist',database=db.list$temp.2014)         # 'SII_2014'
      dist.results[c(Q5cas,Q5temoin),12] <<- RII.function(temp.var, ineq.var='csb.dist',database=db.list$temp.2014)          # 'RII_2014'
      
      # ESTIMATE VALUES FOR 2016
      dist.results[1:4,13] <<- coef(svyby(~effectif, by=~csb.dist.q+intervention, design=db.list$temp.2016, FUN=svytotal, keep.var=T, na.rm=T))                # 'n_2016'
      dist.results[1:4,14] <<- coef(svyby(temp.lab, by=~csb.dist.q+intervention, design=db.list$temp.2016, FUN=svymean, keep.var=T, na.rm=T))                  # 'm_2016'
      dist.results[1:4,15:16] <<- confint(svyby(temp.lab, by=~csb.dist.q+intervention, design=db.list$temp.2016, FUN=svymean, keep.var=T, na.rm=T))                    # 'ci.low_2016' 'ci.up_2016'
      
      # Estimate difference Q5-Q1 and p-values for each stratum
      dist.results[c(Q5cas,Q5temoin),17] <<- c(dist.results[Q5cas,14]-dist.results[Q1cas,14],dist.results[Q5temoin,14]-dist.results[Q1temoin,14])     # 'Q5-Q1_2016'
      
      # Estimate p-value of the 2016 difference with a Chi2 test
      temp.formula <<- as.formula(paste('~',temp.var,'+csb.dist.q',sep=''))
      temp.chisq <<- subset(db.list$temp.2016 , intervention=='Inside Catchment')
      dist.results[Q5cas,18] <<- svychisq(temp.formula,design=temp.chisq)$p.value
      temp.chisq <<- subset(db.list$temp.2016 , intervention=='Outside Catchment')
      dist.results[Q5temoin,18] <<- svychisq(temp.formula,design=temp.chisq)$p.value                                   # 'p-val_2016'
      
      # Estimate concentration index 
      dist.results[c(Q5cas,Q5temoin),19] <<- RCI.function(temp.var, ineq.var='csb.dist',database=db.list$temp.2016)      #'RCI_2016'
      
      # Estimate Slope index of inequality (absolute inequality) and Relative index of inequality (relative inequality)
      dist.results[c(Q5cas,Q5temoin),20] <<- SII.function(temp.var, ineq.var='csb.dist',database=db.list$temp.2016)          # 'SII_2016'
      dist.results[c(Q5cas,Q5temoin),21] <<- RII.function(temp.var, ineq.var='csb.dist',database=db.list$temp.2016)          # 'RII_2016'
      
      # ESTIMATE VALUES FOR 2018
      dist.results[1:4,22] <<- coef(svyby(~effectif, by=~csb.dist.q+intervention, design=db.list$temp.2018, FUN=svytotal, keep.var=T, na.rm=T))                # 'n_2018'
      dist.results[1:4,23] <<- coef(svyby(temp.lab, by=~csb.dist.q+intervention, design=db.list$temp.2018, FUN=svymean, keep.var=T, na.rm=T))                  # 'm_2018'
      dist.results[1:4,24:25] <<- confint(svyby(temp.lab, by=~csb.dist.q+intervention, design=db.list$temp.2018, FUN=svymean, keep.var=T, na.rm=T))                    # 'ci.low_2018' 'ci.up_2018'
      
      # Estimate difference Q5-Q1 and p-values for each stratum
      dist.results[c(Q5cas,Q5temoin),26] <<- c(dist.results[Q5cas,23]-dist.results[Q1cas,23],dist.results[Q5temoin,23]-dist.results[Q1temoin,23])     # 'Q5-Q1_2018'
      
      # Estimate p-value of the 2018 difference with a Chi2 test
      temp.formula <<- as.formula(paste('~',temp.var,'+csb.dist.q',sep=''))
      temp.chisq <<- subset(db.list$temp.2018 , intervention=='Inside Catchment')
      dist.results[Q5cas,27] <<- svychisq(temp.formula,design=temp.chisq)$p.value
      temp.chisq <<- subset(db.list$temp.2018 , intervention=='Outside Catchment')
      dist.results[Q5temoin,27] <<- svychisq(temp.formula,design=temp.chisq)$p.value                                   # 'p-val_2018'
      
      # Estimate concentration index 
      dist.results[c(Q5cas,Q5temoin),28] <<- RCI.function(temp.var, ineq.var='csb.dist',database=db.list$temp.2018)      #'RCI_2018'
      
      # Estimate Slope index of inequality (absolute inequality) and Relative index of inequality (relative inequality)
      dist.results[c(Q5cas,Q5temoin),29] <<- SII.function(temp.var, ineq.var='csb.dist',database=db.list$temp.2018)          # 'SII_2018'
      dist.results[c(Q5cas,Q5temoin),30] <<- RII.function(temp.var, ineq.var='csb.dist',database=db.list$temp.2018)          # 'RII_2018'
      
      
      # RCI_2014 to RCI_2018  for Row 2 to 1 (NA)
      dist.results[1,10] <<- dist.results[2,10]
      dist.results[1,19] <<- dist.results[2,19]
      dist.results[1,28] <<- dist.results[2,28]
      
      # RCI_2014 to RCI_2018  for Row 4 to 3 (NA)
      dist.results[3,10] <<- dist.results[4,10]
      dist.results[3,19] <<- dist.results[4,19]
      dist.results[3,28] <<- dist.results[4,28]
      
      # DIFF
      dist.results[c(Q5cas,Q5temoin),33] <<- c(dist.results[Q5cas,32]-dist.results[Q1cas,32],dist.results[Q5temoin,32]-dist.results[Q1temoin,32])  # 'dif.in.dif(man)'
      
      # Perform difference in differences
      # First I apply the right formula 
      if (temp.var %in% child.vacc | temp.var %in% child.vitA  | temp.var %in% child.disease | temp.var %in% maternal.care | temp.var %in% co.coverage | temp.var %in% infant.breastf){
        temp.formula <<- as.formula(paste(temp.var,'~qwannee+csb.dist.q+qwannee*csb.dist.q'))}else{
          temp.formula <<- as.formula(paste(temp.var,'~qhannee+csb.dist.q+qhannee*csb.dist.q'))
        }
      # Then I do one model for each stratum
      m1.cas <<- svyglm(temp.formula, design=db.list$temp.did, subset=intervention==1, family=gaussian)
      m1.temoin <<- svyglm(temp.formula, design=db.list$temp.did, subset=intervention==0, family=gaussian)
      # Finally I store each of the results in the corresponding cell
      dist.results[c(Q5cas,Q5temoin),34] <<- c(summary(m1.cas)$coefficients[4,1],summary(m1.temoin)$coefficients[4,1]) # # 'dif.in.dif(coef)': Coefficient of Difference-in-Differences comparison (CHANGE IF WE ADD CONTROL VARIABLES)
      dist.results[c(Q5cas,Q5temoin),35] <<- c(summary(m1.cas)$coefficients[4,4], summary(m1.temoin)$coefficients[4,4]) # 'p-val_did': p-value of Difference-in-Differences comparison
      
      # ESTIMATE 2014-2018 trends
      # RCI 2014-2018
      dist.results$trends_rel[is.na(dist.results$RII_2018)] <<- (dist.results[c(1,3),28]-dist.results[c(1,3),10])/dist.results[c(1,3),10] # 'trends_rel'
      dist.results$trends_abs[is.na(dist.results$RII_2018)] <<- dist.results[c(1,3),28]-dist.results[c(1,3),10] # 'trends_abs'
      
      # SII 2014-2018
      dist.results$trends_rel[!is.na(dist.results$SII_2018)] <<- (dist.results[c(2,4),29]-dist.results[c(2,4),11])/dist.results[c(2,4),11] # 'trends_rel'
      dist.results$trends_abs[!is.na(dist.results$SII_2018)] <<- dist.results[c(2,4),29]-dist.results[c(2,4),11] # 'trends_abs'
      
      # Improve database
      dist.results[,4:ncol(dist.results)] <<- as.data.frame(lapply(dist.results[,4:ncol(dist.results)], as.numeric))
      dist.results[,c('n_2014','n_2016','n_2018')] <<- round(dist.results[,c('n_2014','n_2016','n_2018')],0)
      dist.results[,c('p-val_2014','RCI_2014','RII_2014','p-val_2016','RCI_2016','RII_2016','p-val_2018','RCI_2018','RII_2018','p-val_did')] <<- round(dist.results[,c('p-val_2014','RCI_2014','RII_2014','p-val_2016','RCI_2016','RII_2016','p-val_2018','RCI_2018','RII_2018','p-val_did')],3)
      dist.results[,c('m_2014','ci.low_2014', 'ci.up_2014', 'SII_2014','Q5-Q1_2014','m_2016','ci.low_2016', 'ci.up_2016','Q5-Q1_2016','SII_2016','m_2018','ci.low_2018', 'ci.up_2018','Q5-Q1_2018','SII_2018','trends_rel','trends_abs','dif.in.dif(man)','dif.in.dif(coef)')] <<- 100*round(dist.results[,c('m_2014','ci.low_2014', 'ci.up_2014', 'SII_2014','Q5-Q1_2014','m_2016','ci.low_2016', 'ci.up_2016','Q5-Q1_2016','SII_2016','m_2018','ci.low_2018', 'ci.up_2018','Q5-Q1_2018','SII_2018','trends_rel','trends_abs','dif.in.dif(man)','dif.in.dif(coef)')],4)
      dist.results[dist.results$indicator=='sought.treatment'|dist.results$indicator=='consultation.csb'|dist.results$indicator=='consultation.public',c('n_2014', 'm_2014', 'ci.low_2014', 'ci.up_2014', 'Q5-Q1_2014', 'p-val_2014', 'RCI_2014', 'SII_2014', 'RII_2014', 'trends_rel','trends_abs','dif.in.dif(man)', 'dif.in.dif(coef)', 'p-val_did')] <<- NA      #remove made up values 
      
      if(lang.translation == "France"){
        dist.results$catchment <<- ifelse(dist.results$catchment %in% 'Inside Catchment', "Zone d’intervention ", "Hors zone d’intervention")
      }
      
    }else{
      
      dist.results[] <<- NA;
      dist.results[, c(2:3,5,14,23,31:32)] <<- composite.df[composite.df$Type_of_result=="Geographic inequalities", c(2:8)]
      
      if(lang.translation == "France"){
        dist.results$catchment <<- ifelse(dist.results$catchment %in% 'Inside Catchment', "Zone d’intervention ", "Hors zone d’intervention")
      }
      
    }
    
  }
  
}

# Initialisation function plot5
r.maps.plot <- function(temp.var, year) {
  
  r.db.list(temp.var, year)
  
  if (year==2020) {
    
    #----------------------------------------------------------
    # G. Spatial 2014-2018 (only those with >300 observations)
    #----------------------------------------------------------
    
    if (ncol(gis.results)==16) {
      gis.2021 <<- c("n_2021","m_2021","ci.low_2021","ci.up_2021", names(gis.results)[15:16])
      gis.results <<- cbind(gis.results[, 1:14], setNames( lapply(gis.2021, function(x) x=as.numeric(NA)), gis.2021) )
    }
    
    gis.results[,1] <<- temp.var
    gis.results[,2] <<- 1:80
    
    #gis.results[is.na(gis.results)] <<- 0
    
    if(svytotal(~effectif, design=db.list$temp.2014, keep.var=F, na.rm=T) >300 & 
       svytotal(~effectif, design=db.list$temp.2016, keep.var=F, na.rm=T) >300 &
       svytotal(~effectif, design=db.list$temp.2018, keep.var=F, na.rm=T) >300 &
       svytotal(~effectif, design=db.list$temp.2021, keep.var=F, na.rm=T) >300){
      
      verif.gis <<- sum(as.numeric(coef(svyby(temp.lab, by=~qhgrappe, design=db.list$temp.2014, FUN=svymean, keep.var=T, na.rm=T))))
      if (verif.gis==0) {
        
        # Estimate values for 2014 
        #if(svytotal(~effectif, design=db.list$temp.2014, keep.var=F, na.rm=T) >300){
        all.pos <<- svyby(~effectif, by=~qhgrappe, design=db.list$temp.2014, FUN=svytotal, keep.var=T, na.rm=T)$ qhgrappe
        print( paste0("ligne 2014 : ", length(all.pos)) )
        gis.results[all.pos,3] <<- coef(svyby(~effectif, by=~qhgrappe, design=db.list$temp.2014, FUN=svytotal, keep.var=T, na.rm=T))
        gis.results[all.pos,4] <<- NA
        
        if (length(all.pos) < 80) {
          gis.results$m_2014[gis.results$m_2014 > 1] <<- NA #(gis.results$m_2014[gis.results$m_2014 > 1]) / 100
          gis.results$n_2014[ is.na(gis.results$m_2014) ]  <<- NA
        }
        
        #gis.results$n_2014[ is.na(gis.results$m_2014) ]  <- NA
        gis.results[all.pos,5:6] <<- NA
        
        if (length(all.pos) < 80) {
          gis.results$ci.low_2014[ is.na(gis.results$m_2014) ] <<- NA #(gis.results$ci.low_2014[gis.results$ci.low_2014 > 1]) / 100
          gis.results$ci.up_2014[ is.na(gis.results$m_2014) ] <<- NA #(gis.results$ci.up_2014[gis.results$ci.up_2014 > 1]) / 100
        }
        
        #}
        
      } else {
        
        # Estimate values for 2014 
        #if(svytotal(~effectif, design=db.list$temp.2014, keep.var=F, na.rm=T) >300){
        all.pos <<- svyby(~effectif, by=~qhgrappe, design=db.list$temp.2014, FUN=svytotal, keep.var=T, na.rm=T)$ qhgrappe
        print( paste0("ligne 2014 : ", length(all.pos)) )
        gis.results[all.pos,3] <<- coef(svyby(~effectif, by=~qhgrappe, design=db.list$temp.2014, FUN=svytotal, keep.var=T, na.rm=T))
        gis.results[all.pos,4] <<- coef(svyby(temp.lab, by=~qhgrappe, design=db.list$temp.2014, FUN=svymean, keep.var=T, na.rm=T))
        
        if (length(all.pos) < 80) {
          gis.results$m_2014[gis.results$m_2014 > 1] <<- NA #(gis.results$m_2014[gis.results$m_2014 > 1]) / 100
          gis.results$n_2014[ is.na(gis.results$m_2014) ]  <<- NA
        }
        
        #gis.results$n_2014[ is.na(gis.results$m_2014) ]  <- NA
        gis.results[all.pos,5:6] <<- confint(svyby(temp.lab, by=~qhgrappe, design=db.list$temp.2014, FUN=svymean, keep.var=T, na.rm=T))
        
        if (length(all.pos) < 80) {
          gis.results$ci.low_2014[ is.na(gis.results$m_2014) ] <<- NA #(gis.results$ci.low_2014[gis.results$ci.low_2014 > 1]) / 100
          gis.results$ci.up_2014[ is.na(gis.results$m_2014) ] <<- NA #(gis.results$ci.up_2014[gis.results$ci.up_2014 > 1]) / 100
        }
        
        #}
        
      }
      
      
      # Estimate values for 2016
      #if(svytotal(~effectif, design=db.list$temp.2016, keep.var=F, na.rm=T) >300){
      all.pos <<- svyby(~effectif, by=~qhgrappe, design=db.list$temp.2016, FUN=svytotal, keep.var=T, na.rm=T)$ qhgrappe
      print( paste0("ligne 2016 : ", length(all.pos)) )
      gis.results[all.pos,7] <<- coef(svyby(~effectif, by=~qhgrappe, design=db.list$temp.2016, FUN=svytotal, keep.var=T, na.rm=T))
      gis.results[all.pos,8] <<- coef(svyby(temp.lab, by=~qhgrappe, design=db.list$temp.2016, FUN=svymean, keep.var=T, na.rm=T))
      
      if (length(all.pos) < 80) { 
        gis.results$m_2016[gis.results$m_2016 > 1] <<- NA #(gis.results$m_2016[gis.results$m_2016 > 1]) / 100
        gis.results$n_2016[ is.na(gis.results$m_2016) ]  <<- NA
      }
      
      #gis.results$n_2016[ is.na(gis.results$m_2016) ]  <- NA
      gis.results[all.pos,9:10] <<- confint(svyby(temp.lab, by=~qhgrappe, design=db.list$temp.2016, FUN=svymean, keep.var=T, na.rm=T))  
      
      if (length(all.pos) < 80) {
        gis.results$ci.low_2016[is.na(gis.results$m_2016)] <<- NA #(gis.results$ci.low_2016[gis.results$ci.low_2016 > 1]) / 100
        gis.results$ci.up_2016[is.na(gis.results$m_2016)] <<- NA #(gis.results$ci.up_2016[gis.results$ci.up_2016 > 1]) / 100
      }
      
      #}
      
      # Estimate values for 2018
      #if(svytotal(~effectif, design=db.list$temp.2018, keep.var=F, na.rm=T) > 300){
      all.pos <<- svyby(~effectif, by=~qhgrappe, design=db.list$temp.2018, FUN=svytotal, keep.var=T, na.rm=T)$ qhgrappe
      print( paste0("ligne 2018 : ", length(all.pos)) )
      gis.results[all.pos,11] <<- coef(svyby(~effectif, by=~qhgrappe, design=db.list$temp.2018, FUN=svytotal, keep.var=T, na.rm=T))
      gis.results[all.pos,12] <<- coef(svyby(temp.lab, by=~qhgrappe, design=db.list$temp.2018, FUN=svymean, keep.var=T, na.rm=T))
      
      if (length(all.pos) < 80) {
        
        gis.results$m_2018[gis.results$m_2018 > 1] <<- NA #(gis.results$m_2018[gis.results$m_2018 > 1]) / 100
        gis.results$n_2018[ is.na(gis.results$m_2018) ]  <<- NA
        
      }
      
      #gis.results$n_2018[ is.na(gis.results$m_2018) ]  <- NA
      gis.results[all.pos,13:14] <<- confint(svyby(temp.lab, by=~qhgrappe, design=db.list$temp.2018, FUN=svymean, keep.var=T, na.rm=T))
      
      if (length(all.pos) < 80) {
        
        gis.results$ci.low_2018[ is.na(gis.results$m_2018) ] <<- NA #(gis.results$ci.low_2018[gis.results$ci.low_2018 > 1]) / 100
        gis.results$ci.up_2018[ is.na(gis.results$m_2018) ] <<- NA  #(gis.results$ci.up_2018[gis.results$ci.up_2018 > 1]) / 100
        
        # gis.results$trends_abs[ is.na(gis.results$m_2018) ]  <<- NA
        # gis.results$trends_rel[ is.na(gis.results$m_2018) ]  <<- NA
        
      }
      
      # Estimate values for 2021
      #if(svytotal(~effectif, design=db.list$temp.2018, keep.var=F, na.rm=T) > 300){
      all.pos <<- svyby(~effectif, by=~qhgrappe, design=db.list$temp.2021, FUN=svytotal, keep.var=T, na.rm=T)$ qhgrappe
      print( paste0("ligne 2021 : ", length(all.pos)) )
      gis.results[all.pos,15] <<- coef(svyby(~effectif, by=~qhgrappe, design=db.list$temp.2021, FUN=svytotal, keep.var=T, na.rm=T))
      gis.results[all.pos,16] <<- coef(svyby(temp.lab, by=~qhgrappe, design=db.list$temp.2021, FUN=svymean, keep.var=T, na.rm=T))
      
      if (length(all.pos) < 80) {
        
        gis.results$m_2021[gis.results$m_2021 > 1] <<- NA #(gis.results$m_2018[gis.results$m_2018 > 1]) / 100
        gis.results$n_2021[ is.na(gis.results$m_2021) ]  <<- NA
        
      }
      
      #gis.results$n_2018[ is.na(gis.results$m_2018) ]  <- NA
      gis.results[all.pos,17:18] <<- confint(svyby(temp.lab, by=~qhgrappe, design=db.list$temp.2021, FUN=svymean, keep.var=T, na.rm=T))
      
      if (length(all.pos) < 80) {
        
        gis.results$ci.low_2021[ is.na(gis.results$m_2021) ] <<- NA #(gis.results$ci.low_2018[gis.results$ci.low_2018 > 1]) / 100
        gis.results$ci.up_2021[ is.na(gis.results$m_2021) ] <<- NA  #(gis.results$ci.up_2018[gis.results$ci.up_2018 > 1]) / 100
        
        gis.results$trends_abs[ is.na(gis.results$m_2021) ]  <<- NA
        gis.results$trends_rel[ is.na(gis.results$m_2021) ]  <<- NA
        
      }
      
      if (verif.gis == 0) {
        # Estimate values for trends 2016-2021
        gis.results[all.pos,19] <<- as.numeric(gis.results[all.pos,16])-as.numeric(gis.results[all.pos,8])
        gis.results[all.pos,20] <<- (as.numeric(gis.results[all.pos,16])-as.numeric(gis.results[all.pos,8]) ) / as.numeric(gis.results[all.pos,8])
      } else {
        # Estimate values for trends 2014-2021
        gis.results[all.pos,19] <<- as.numeric(gis.results[all.pos,16])-as.numeric(gis.results[all.pos,4])
        gis.results[all.pos,20] <<- (as.numeric(gis.results[all.pos,16])-as.numeric(gis.results[all.pos,4]) ) / as.numeric(gis.results[all.pos,4])
      }
      
      # gis.results[1:80,15] <<- as.numeric(gis.results[1:80,12])-as.numeric(gis.results[1:80,4])
      # gis.results[1:80,16] <<- (as.numeric(gis.results[1:80,12])-as.numeric(gis.results[1:80,4]) ) / as.numeric(gis.results[1:80,4])
      #}
      
      #verif.gis.results <<- gis.results
      
      # Convertion value NA, Inf to 0
      #gis.results[is.na(gis.results)] <<- 0
      gis.results[gis.results == Inf] <<- NA
      gis.results[is.na(gis.results)] <<- NA
      
      gis.results[,3:ncol(gis.results)] <<- as.data.frame(lapply(gis.results[,3:ncol(gis.results)], as.numeric))
      gis.results[,c('n_2014','n_2016','n_2018','n_2021')] <<- round(gis.results[,c('n_2014','n_2016','n_2018','n_2021')],0)
      gis.results[,c('m_2014','ci.low_2014', 'ci.up_2014', 'm_2016','ci.low_2016', 'ci.up_2016','m_2018','ci.low_2018', 'ci.up_2018','m_2021','ci.low_2021', 'ci.up_2021','trends_abs','trends_rel')] <<- 100*round(gis.results[,c('m_2014','ci.low_2014', 'ci.up_2014', 'm_2016','ci.low_2016', 'ci.up_2016','m_2018','ci.low_2018', 'ci.up_2018','m_2021','ci.low_2021', 'ci.up_2021','trends_abs','trends_rel')],4)
      
      # if (length(all.pos) < 80) {
      #   gis.results$n_2018[ is.na(gis.results$m_2018) ]  <<- NA
      #   gis.results$trends_abs[ is.na(gis.results$m_2018) ]  <<- NA
      #   gis.results$trends_rel[ is.na(gis.results$m_2018) ]  <<- NA
      # }
      
      data.gis.results <<- TRUE
      
    }else{
      
      data.gis.results <<- FALSE
    }
    
    
  } else {
    
    
    #----------------------------------------------------------
    # G. Spatial 2014-2018 (only those with >300 observations)
    #----------------------------------------------------------
    gis.results[,1] <<- temp.var
    gis.results[,2] <<- 1:80
    
    #gis.results[is.na(gis.results)] <<- 0
    
    if(svytotal(~effectif, design=db.list$temp.2014, keep.var=F, na.rm=T) >300 & 
       svytotal(~effectif, design=db.list$temp.2016, keep.var=F, na.rm=T) >300 &
       svytotal(~effectif, design=db.list$temp.2018, keep.var=F, na.rm=T) >300){
      
      # Estimate values for 2014 
      #if(svytotal(~effectif, design=db.list$temp.2014, keep.var=F, na.rm=T) >300){
      all.pos <<- svyby(~effectif, by=~qhgrappe, design=db.list$temp.2014, FUN=svytotal, keep.var=T, na.rm=T)$ qhgrappe
      print( paste0("ligne 2014 : ", length(all.pos)) )
      gis.results[all.pos,3] <<- coef(svyby(~effectif, by=~qhgrappe, design=db.list$temp.2014, FUN=svytotal, keep.var=T, na.rm=T))
      gis.results[all.pos,4] <<- coef(svyby(temp.lab, by=~qhgrappe, design=db.list$temp.2014, FUN=svymean, keep.var=T, na.rm=T))
      
      if (length(all.pos) < 80) {
        gis.results$m_2014[gis.results$m_2014 > 1] <<- NA #(gis.results$m_2014[gis.results$m_2014 > 1]) / 100
        gis.results$n_2014[ is.na(gis.results$m_2014) ]  <<- NA
      }
      
      #gis.results$n_2014[ is.na(gis.results$m_2014) ]  <- NA
      gis.results[all.pos,5:6] <<- confint(svyby(temp.lab, by=~qhgrappe, design=db.list$temp.2014, FUN=svymean, keep.var=T, na.rm=T))
      
      if (length(all.pos) < 80) {
        gis.results$ci.low_2014[ is.na(gis.results$m_2014) ] <<- NA #(gis.results$ci.low_2014[gis.results$ci.low_2014 > 1]) / 100
        gis.results$ci.up_2014[ is.na(gis.results$m_2014) ] <<- NA #(gis.results$ci.up_2014[gis.results$ci.up_2014 > 1]) / 100
      }
      
      #}
      
      # Estimate values for 2016
      #if(svytotal(~effectif, design=db.list$temp.2016, keep.var=F, na.rm=T) >300){
      all.pos <<- svyby(~effectif, by=~qhgrappe, design=db.list$temp.2016, FUN=svytotal, keep.var=T, na.rm=T)$ qhgrappe
      print( paste0("ligne 2016 : ", length(all.pos)) )
      gis.results[all.pos,7] <<- coef(svyby(~effectif, by=~qhgrappe, design=db.list$temp.2016, FUN=svytotal, keep.var=T, na.rm=T))
      gis.results[all.pos,8] <<- coef(svyby(temp.lab, by=~qhgrappe, design=db.list$temp.2016, FUN=svymean, keep.var=T, na.rm=T))
      
      if (length(all.pos) < 80) { 
        gis.results$m_2016[gis.results$m_2016 > 1] <<- NA #(gis.results$m_2016[gis.results$m_2016 > 1]) / 100
        gis.results$n_2016[ is.na(gis.results$m_2016) ]  <<- NA
      }
      
      #gis.results$n_2016[ is.na(gis.results$m_2016) ]  <- NA
      gis.results[all.pos,9:10] <<- confint(svyby(temp.lab, by=~qhgrappe, design=db.list$temp.2016, FUN=svymean, keep.var=T, na.rm=T))  
      
      if (length(all.pos) < 80) {
        gis.results$ci.low_2016[is.na(gis.results$m_2016)] <<- NA #(gis.results$ci.low_2016[gis.results$ci.low_2016 > 1]) / 100
        gis.results$ci.up_2016[is.na(gis.results$m_2016)] <<- NA #(gis.results$ci.up_2016[gis.results$ci.up_2016 > 1]) / 100
      }
      
      #}
      
      # Estimate values for 2018
      #if(svytotal(~effectif, design=db.list$temp.2018, keep.var=F, na.rm=T) > 300){
      all.pos <<- svyby(~effectif, by=~qhgrappe, design=db.list$temp.2018, FUN=svytotal, keep.var=T, na.rm=T)$ qhgrappe
      print( paste0("ligne 2018 : ", length(all.pos)) )
      gis.results[all.pos,11] <<- coef(svyby(~effectif, by=~qhgrappe, design=db.list$temp.2018, FUN=svytotal, keep.var=T, na.rm=T))
      gis.results[all.pos,12] <<- coef(svyby(temp.lab, by=~qhgrappe, design=db.list$temp.2018, FUN=svymean, keep.var=T, na.rm=T))
      
      if (length(all.pos) < 80) {
        
        gis.results$m_2018[gis.results$m_2018 > 1] <<- NA #(gis.results$m_2018[gis.results$m_2018 > 1]) / 100
        gis.results$n_2018[ is.na(gis.results$m_2018) ]  <<- NA
        
      }
      
      #gis.results$n_2018[ is.na(gis.results$m_2018) ]  <- NA
      gis.results[all.pos,13:14] <<- confint(svyby(temp.lab, by=~qhgrappe, design=db.list$temp.2018, FUN=svymean, keep.var=T, na.rm=T))
      
      if (length(all.pos) < 80) {
        
        gis.results$ci.low_2018[ is.na(gis.results$m_2018) ] <<- NA #(gis.results$ci.low_2018[gis.results$ci.low_2018 > 1]) / 100
        gis.results$ci.up_2018[ is.na(gis.results$m_2018) ] <<- NA  #(gis.results$ci.up_2018[gis.results$ci.up_2018 > 1]) / 100
        
        gis.results$trends_abs[ is.na(gis.results$m_2018) ]  <<- NA
        gis.results$trends_rel[ is.na(gis.results$m_2018) ]  <<- NA
        
      }
      
      # Estimate values for trends 2014-2018
      gis.results[all.pos,15] <<- as.numeric(gis.results[all.pos,12])-as.numeric(gis.results[all.pos,4])
      gis.results[all.pos,16] <<- (as.numeric(gis.results[all.pos,12])-as.numeric(gis.results[all.pos,4]) ) / as.numeric(gis.results[all.pos,4])
      # gis.results[1:80,15] <<- as.numeric(gis.results[1:80,12])-as.numeric(gis.results[1:80,4])
      # gis.results[1:80,16] <<- (as.numeric(gis.results[1:80,12])-as.numeric(gis.results[1:80,4]) ) / as.numeric(gis.results[1:80,4])
      #}
      
      #verif.gis.results <<- gis.results
      
      # Convertion value NA, Inf to 0
      #gis.results[is.na(gis.results)] <<- 0
      gis.results[gis.results == Inf] <<- NA
      gis.results[is.na(gis.results)] <<- NA
      
      gis.results[,c('n_2014','n_2016','n_2018')] <<- round(gis.results[,c('n_2014','n_2016','n_2018')],0)
      gis.results[,c('m_2014','ci.low_2014', 'ci.up_2014', 'm_2016','ci.low_2016', 'ci.up_2016','m_2018','ci.low_2018', 'ci.up_2018','trends_abs','trends_rel')] <<- 100*round(gis.results[,c('m_2014','ci.low_2014', 'ci.up_2014', 'm_2016','ci.low_2016', 'ci.up_2016','m_2018','ci.low_2018', 'ci.up_2018','trends_abs','trends_rel')],4)
      
      # if (length(all.pos) < 80) {
      #   gis.results$n_2018[ is.na(gis.results$m_2018) ]  <<- NA
      #   gis.results$trends_abs[ is.na(gis.results$m_2018) ]  <<- NA
      #   gis.results$trends_rel[ is.na(gis.results$m_2018) ]  <<- NA
      # }
      
      data.gis.results <<- TRUE
      
    }else{
      
      data.gis.results <<- FALSE
    }
    
  }
  
  
}

# Initialisation function plot6
r.commune.plot <- function(temp.var, year) {
  
  #print(temp.var)
  r.db.list(temp.var, year)
  
  if (year==2020) {
    
    #-----------------------
    # H. Results by commune
    #-----------------------
    if (ncol(commune.results)==16) {
      commune.2021 <<- c("n_2021","m_2021","ci.low_2021","ci.up_2021", names(commune.results)[15:16])
      commune.results <<- cbind(commune.results[, 1:14], setNames( lapply(commune.2021, function(x) x=as.numeric(NA)), commune.2021) )
    }
    
    commune.results[1:13,1] <<- temp.var
    commune.results[1:13,2] <<- svyby(~effectif, by=~qwcommune, design=db.list$temp.2014, FUN=svytotal, keep.var=T, na.rm=T)$ qwcommune #qhcommune
    
    verif.commune <<- sum(as.numeric(coef(svyby(temp.lab, by=~qwcommune, design=db.list$temp.2014, FUN=svymean, keep.var=T, na.rm=T))))
    if (verif.commune==0) {
      
      # Estimate values for 2014 
      commune.results[1:13,3] <<- coef(svyby(~effectif, by=~qwcommune, design=db.list$temp.2014, FUN=svytotal, keep.var=T, na.rm=T))   # 'n_2014'
      commune.results[1:13,4:6] <<- NA
      
    } else {
      
      # Estimate values for 2014 
      commune.results[1:13,3] <<- coef(svyby(~effectif, by=~qwcommune, design=db.list$temp.2014, FUN=svytotal, keep.var=T, na.rm=T))   # 'n_2014'
      commune.results[1:13,4] <<- coef(svyby(temp.lab, by=~qwcommune, design=db.list$temp.2014, FUN=svymean, keep.var=T, na.rm=T))     # 'm_2014'
      commune.results[1:13,5:6] <<- confint(svyby(temp.lab, by=~qwcommune, design=db.list$temp.2014, FUN=svymean, keep.var=T, na.rm=T))       # 'ci.low_2014' 'ci.up_2014'
      
    }
    
    # Estimate values for 2016
    commune.results[1:13,7] <<- coef(svyby(~effectif, by=~qwcommune, design=db.list$temp.2016, FUN=svytotal, keep.var=T, na.rm=T))    # 'n_2016'
    commune.results[1:13,8] <<- coef(svyby(temp.lab, by=~qwcommune, design=db.list$temp.2016, FUN=svymean, keep.var=T, na.rm=T))      # 'm_2016'
    commune.results[1:13,9:10] <<- confint(svyby(temp.lab, by=~qwcommune, design=db.list$temp.2016, FUN=svymean, keep.var=T, na.rm=T))       # 'ci.low_2016' 'ci.up_2016'
    
    # Estimate values for 2018
    commune.results[1:13,11] <<- coef(svyby(~effectif, by=~qwcommune, design=db.list$temp.2018, FUN=svytotal, keep.var=T, na.rm=T))    # 'n_2018'
    commune.results[1:13,12] <<- coef(svyby(temp.lab, by=~qwcommune, design=db.list$temp.2018, FUN=svymean, keep.var=T, na.rm=T))      # 'm_2018'
    commune.results[1:13,13:14] <<- confint(svyby(temp.lab, by=~qwcommune, design=db.list$temp.2018, FUN=svymean, keep.var=T, na.rm=T))       # 'ci.low_2018' 'ci.up_2018'
    
    if (sum(as.numeric(coef(svyby(temp.lab, by=~qwcommune, design=db.list$temp.2021, FUN=svymean, keep.var=T, na.rm=T))[1:13]))==0) {
      
      # Estimate values for 2021
      commune.results[1:13,15] <<- coef(svyby(~effectif, by=~qwcommune, design=db.list$temp.2021, FUN=svytotal, keep.var=T, na.rm=T))    # 'n_2021'
      commune.results[1:13,16:18] <<- NA
      
      # Estimate values for trends 2014-2018
      commune.results[1:13,19] <<- commune.results[1:13,12]-commune.results[1:13,4]                              # 'trends_abs'
      commune.results[1:13,20] <<- (commune.results[1:13,12]-commune.results[1:13,4])/commune.results[1:13,4]           # 'trends_rel'
      
    }else {
      
      # Estimate values for 2021
      commune.results[1:13,15] <<- coef(svyby(~effectif, by=~qwcommune, design=db.list$temp.2021, FUN=svytotal, keep.var=T, na.rm=T))    # 'n_2021'
      commune.results[1:13,16] <<- coef(svyby(temp.lab, by=~qwcommune, design=db.list$temp.2021, FUN=svymean, keep.var=T, na.rm=T))      # 'm_2021'
      commune.results[1:13,17:18] <<- confint(svyby(temp.lab, by=~qwcommune, design=db.list$temp.2021, FUN=svymean, keep.var=T, na.rm=T))       # 'ci.low_2021' 'ci.up_2021'
      
      if (verif.commune == 0) {
        
        # Estimate values for trends 2016-2021
        commune.results[1:13,19] <<- commune.results[1:13,16]-commune.results[1:13,8]                              # 'trends_abs'
        commune.results[1:13,20] <<- (commune.results[1:13,16]-commune.results[1:13,8])/commune.results[1:13,8]           # 'trends_rel'
      } else {
        
        # Estimate values for trends 2014-2021
        commune.results[1:13,19] <<- commune.results[1:13,16]-commune.results[1:13,4]                              # 'trends_abs'
        commune.results[1:13,20] <<- (commune.results[1:13,16]-commune.results[1:13,4])/commune.results[1:13,4]           # 'trends_rel'
      }
      
      
    }
    
    # Improve database
    commune.results[,3:ncol(commune.results)] <<- as.data.frame(lapply(commune.results[,3:ncol(commune.results)], as.numeric))
    commune.results[,c('n_2014','n_2016','n_2018','n_2021')] <<- round(commune.results[,c('n_2014','n_2016','n_2018','n_2021')],0)
    commune.results[,c('m_2014','ci.low_2014', 'ci.up_2014','m_2016','ci.low_2016', 'ci.up_2016','m_2018','ci.low_2018', 'ci.up_2018','m_2021','ci.low_2021', 'ci.up_2021','trends_abs','trends_rel')] <<- 100*round(commune.results[,c('m_2014','ci.low_2014', 'ci.up_2014','m_2016','ci.low_2016', 'ci.up_2016','m_2018','ci.low_2018', 'ci.up_2018','m_2021','ci.low_2021', 'ci.up_2021','trends_abs','trends_rel')],4)
    commune.results[commune.results$indicator=='sought.treatment'|commune.results$indicator=='consultation.csb'|commune.results$indicator=='consultation.public',c('n_2014', 'm_2014', 'ci.low_2014', 'ci.up_2014')] <<- NA      #remove made up values 
    
    
  } else {
    
    #-----------------------
    # H. Results by commune
    #-----------------------
    commune.results[1:13,1] <<- temp.var
    commune.results[1:13,2] <<- svyby(~effectif, by=~qwcommune, design=db.list$temp.2014, FUN=svytotal, keep.var=T, na.rm=T)$ qwcommune
    
    # Estimate values for 2014 
    commune.results[1:13,3] <<- coef(svyby(~effectif, by=~qwcommune, design=db.list$temp.2014, FUN=svytotal, keep.var=T, na.rm=T))   # 'n_2014'
    commune.results[1:13,4] <<- coef(svyby(temp.lab, by=~qwcommune, design=db.list$temp.2014, FUN=svymean, keep.var=T, na.rm=T))     # 'm_2014'
    commune.results[1:13,5:6] <<- confint(svyby(temp.lab, by=~qwcommune, design=db.list$temp.2014, FUN=svymean, keep.var=T, na.rm=T))       # 'ci.low_2014' 'ci.up_2014'
    
    # Estimate values for 2016
    commune.results[1:13,7] <<- coef(svyby(~effectif, by=~qwcommune, design=db.list$temp.2016, FUN=svytotal, keep.var=T, na.rm=T))    # 'n_2016'
    commune.results[1:13,8] <<- coef(svyby(temp.lab, by=~qwcommune, design=db.list$temp.2016, FUN=svymean, keep.var=T, na.rm=T))      # 'm_2016'
    commune.results[1:13,9:10] <<- confint(svyby(temp.lab, by=~qwcommune, design=db.list$temp.2016, FUN=svymean, keep.var=T, na.rm=T))       # 'ci.low_2016' 'ci.up_2016'
    # Estimate values for 2018
    commune.results[1:13,11] <<- coef(svyby(~effectif, by=~qwcommune, design=db.list$temp.2018, FUN=svytotal, keep.var=T, na.rm=T))    # 'n_2018'
    commune.results[1:13,12] <<- coef(svyby(temp.lab, by=~qwcommune, design=db.list$temp.2018, FUN=svymean, keep.var=T, na.rm=T))      # 'm_2018'
    commune.results[1:13,13:14] <<- confint(svyby(temp.lab, by=~qwcommune, design=db.list$temp.2018, FUN=svymean, keep.var=T, na.rm=T))       # 'ci.low_2018' 'ci.up_2018'
    
    # Estimate values for trends 2014-2018
    commune.results[1:13,15] <<- commune.results[1:13,12]-commune.results[1:13,4]                              # 'trends_abs'
    commune.results[1:13,16] <<- (commune.results[1:13,12]-commune.results[1:13,4])/commune.results[1:13,4]           # 'trends_rel'
    
    # Improve database
    commune.results[,3:ncol(commune.results)] <<- as.data.frame(lapply(commune.results[,3:ncol(commune.results)], as.numeric))
    commune.results[,c('n_2014','n_2016','n_2018')] <<- round(commune.results[,c('n_2014','n_2016','n_2018')],0)
    commune.results[,c('m_2014','ci.low_2014', 'ci.up_2014','m_2016','ci.low_2016', 'ci.up_2016','m_2018','ci.low_2018', 'ci.up_2018','trends_abs','trends_rel')] <<- 100*round(commune.results[,c('m_2014','ci.low_2014', 'ci.up_2014','m_2016','ci.low_2016', 'ci.up_2016','m_2018','ci.low_2018', 'ci.up_2018','trends_abs','trends_rel')],4)
    commune.results[commune.results$indicator=='sought.treatment'|commune.results$indicator=='consultation.csb'|commune.results$indicator=='consultation.public',c('n_2014', 'm_2014', 'ci.low_2014', 'ci.up_2014')] <<- NA      #remove made up values 
    
    
  }
  
  
}

# Initialisation function logger shiny app
r.console <- function(text) { paste0("[", Sys.time(), "]: ", text, " \n") }