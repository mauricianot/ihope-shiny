
output$uiSelectVisualisationIhope <- renderUI({
  
  print(input$selected_language)
  
  # check langue used form navigator
  if ( (input$selected_language == "english" | input$selected_language == "Anglais") ) {
    group_choices <- unique(as.character(variableIndicators$group_english))
  } else {
    group_choices <- unique(as.character(variableIndicators$group_french))
  }
  
  select_input_widget <- selectInput(
    inputId = "sGrouping",
    label = i18n()$t("Type d’indicateur"),
    choices = group_choices,
    selected = NULL
  )
  
  # list of select
  tagList(
    select_input_widget,
    uiOutput("UiSelectIndicator"),
    uiOutput("UiSelectFilterIndicateurs")
  )
})

# tabItem  page Visualisation Cohorte
output$uiVisualiationIHope <- renderUI({
  
  fluidRow(

    # Style CSS pour inverser les éléments de l'en-tête du tabBox
    tags$head(
      tags$style(HTML("
      .nav-tabs-custom > .nav-tabs {
        display: flex !important;
        align-items: center !important;
      }
      .nav-tabs-custom > .nav-tabs > .header {
        margin-left: auto !important; /* Pousse le titre vers la droite */
        padding-right: 10px !important;
        padding-left: 10px !important;
      }
    "))
    ),
    
    # Graphe pick
    tabBox(
      width = 12,
      title = textOutput("titleTab"), 
      id = "tabBoxPlot1",
      #height = "250px",
      # Tab 1: Vue Graphique
      tabPanel(i18n()$t("Représentation graphique"),
               withSpinner(uiOutput("plotGraphe"), type = 8)
      ),
      # Tab 2: Vue Tableau
      tabPanel(i18n()$t("Table d'information"),
               withSpinner(uiOutput("tableInfo"), type = 8)
      )
    )

  )
  
})


###################################
# Application Indicateurs
###################################

# Stockage de données générale
db_table_plot <- reactiveValues( dbPlot = NULL )

# Fonction pour arranger le table
structure.table <- function(lab.indicator ,type, dataframe, quantile, lang.translation, year){
  
  # Table source et temporaire pour ajouter les valeurs
  data.source <- dataframe
  dfTable.temp <- data.frame(NULL)
  
  # Récuprer par ligne les valeurs un ou plusieurs
  temp.df <- data.frame(NULL)
  
  for (s in 1:nrow(data.source)) {
    
    temp.df <- data.source[s, ]
    
    temp.df$Indicator <- if(input$sGrouping=="Mortalité des enfants (moins 5 ans)" || 
                            input$sGrouping=="Mortality – Children under 5 years") { 
      
      if (temp.df$indicator == "U5") {
        i18n()$t("Mortalité (moins 5 ans)")
      }else if(temp.df$indicator == "infant"){
        i18n()$t("Mortalité infantile")
      }else{
        i18n()$t("Mortalité néonatale")
      }
      
    } else {lab.indicator}
    temp.df$"Type of result" <- type
    temp.df$"Group 1" <- if("catchment" %in% colnames(temp.df)) {temp.df$catchment} 
    else if("cluster" %in% colnames(temp.df)){ paste(i18n()$t("Grappe"),temp.df$cluster) } 
    else if("intervention" %in% colnames(temp.df)){ if(temp.df$intervention=="PIVOT"){ i18n()$t("Zone d'intervention du HSS") } else { i18n()$t("Reste du district (RoD)") } }
    else{ " "} #paste("Quantile",temp.df$w.quantile)
    temp.df$"Group 2" <- if(("w.quantile" %in% colnames(temp.df)) & quantile == "ses.results") { if(temp.df$w.quantile == 0){i18n()$t("Inégalité relative")}  else{ i18n()$t("Inégalité absolue") } } #else if(temp.df$w.quantile %in% c("Q1-Q2", "Q3-Q5")){temp.df$w.quantile}
    else if(("w.quantile" %in% colnames(temp.df)) & quantile == "composite") { temp.df$w.quantile }
    else if(("dist.quantile" %in% colnames(temp.df)) & quantile == "dist.results") { if(temp.df$dist.quantile == 1){i18n()$t("Inégalité relative")}  else{ i18n()$t("Inégalité absolue") }  } #else if(temp.df$dist.quantile %in% c("Q1-Q2", "Q3-Q5")){temp.df$dist.quantile} 
    else if(("dist.quantile" %in% colnames(temp.df)) & quantile == "composite") { temp.df$dist.quantile }
    else if(("w.quantile" %in% colnames(temp.df)) & quantile == "normal" ){ paste("Quantile",temp.df$w.quantile) } 
    else if(("dist.cat" %in% colnames(temp.df)) & quantile == "normal" ){ paste("Distance (km)", ifelse(temp.df$dist.cat %in% 1, "(0,5]", ifelse(temp.df$dist.cat %in% 2, "(5,10]", "(10,15]")) ) } 
    else if(("dist.quantile" %in% colnames(temp.df)) & quantile == "normal" ){ paste("Quantile",temp.df$dist.quantile) }                      
    #else if("dist.quantile" %in% colnames(temp.df)){ paste("Quantile",temp.df$dist.quantile) } 
    else{ " "}
    #if(("dist.cat" %in% colnames(temp.df)) & quantile == "normal"){ temp.df$"Group 2" <- ifelse(temp.df$dist.cat %in% 1, "(0,5]", ifelse(temp.df$dist.cat %in% 2, "(5,10]", "(10,15]")) }
    temp.df$"Estimate 2014 (95% CI)" <- if( ("dist.quantile" %in% colnames(temp.df)) & quantile == "dist.results" ) {
      
      if(temp.df$dist.quantile == 1){ 
        paste0(temp.df$RCI_2014, "\n", "(", temp.df$ci.low_2014, "-",  temp.df$ci.up_2014, ")") 
      } else{ 
        paste0(temp.df$SII_2014, "\n", "(", temp.df$ci.low_2014, "-",  temp.df$ci.up_2014, ")")
      }     
      
    } else if( ("w.quantile" %in% colnames(temp.df)) &  quantile == "ses.results" ){
      
      if(temp.df$w.quantile == 0){
        paste0(temp.df$RCI_2014, "\n", "(", temp.df$ci.low_2014, "-",  temp.df$ci.up_2014, ")")
      } else{
        paste0(temp.df$SII_2014, "\n", "(", temp.df$ci.low_2014, "-",  temp.df$ci.up_2014, ")")
      }
      
    } else {
      paste0(temp.df$m_2014, "\n", "(", temp.df$ci.low_2014, "-",  temp.df$ci.up_2014, ")")
    }
    
    temp.df$"Estimate 2016 (95% CI)" <- if( ("dist.quantile" %in% colnames(temp.df)) & quantile == "dist.results" ) {
      
      if(temp.df$dist.quantile == 1){ 
        paste0(temp.df$RCI_2016, "\n", "(", temp.df$ci.low_2016, "-",  temp.df$ci.up_2016, ")") 
      } else{ 
        paste0(temp.df$SII_2016, "\n", "(", temp.df$ci.low_2016, "-",  temp.df$ci.up_2016, ")")
      }     
      
    } else if( ("w.quantile" %in% colnames(temp.df)) &  quantile == "ses.results" ){
      
      if(temp.df$w.quantile == 0){
        paste0(temp.df$RCI_2016, "\n", "(", temp.df$ci.low_2016, "-",  temp.df$ci.up_2016, ")")
      } else{
        paste0(temp.df$SII_2016, "\n", "(", temp.df$ci.low_2016, "-",  temp.df$ci.up_2016, ")")
      }
      
    } else {
      paste0(temp.df$m_2016, "\n", "(", temp.df$ci.low_2016, "-",  temp.df$ci.up_2016, ")")
    }
    temp.df$"Estimate 2018 (95% CI)" <- if( ("dist.quantile" %in% colnames(temp.df)) & quantile == "dist.results" ) {
      
      if(temp.df$dist.quantile == 1){ 
        paste0(temp.df$RCI_2018, "\n", "(", temp.df$ci.low_2018, "-",  temp.df$ci.up_2018, ")") 
      } else{ 
        paste0(temp.df$SII_2018, "\n", "(", temp.df$ci.low_2018, "-",  temp.df$ci.up_2018, ")")
      }     
      
    } else if( ("w.quantile" %in% colnames(temp.df)) &  quantile == "ses.results" ){
      
      if(temp.df$w.quantile == 0){
        paste0(temp.df$RCI_2018, "\n", "(", temp.df$ci.low_2018, "-",  temp.df$ci.up_2018, ")")
      } else{
        paste0(temp.df$SII_2018, "\n", "(", temp.df$ci.low_2018, "-",  temp.df$ci.up_2018, ")")
      }
      
    } else {
      paste0(temp.df$m_2018, "\n", "(", temp.df$ci.low_2018, "-",  temp.df$ci.up_2018, ")")
    }
    # Données jusqu'à 2020
    if (year == 2020) {
      
      temp.df$"Estimate 2021 (95% CI)" <- if( ("dist.quantile" %in% colnames(temp.df)) & quantile == "dist.results" ) {
        
        if(temp.df$dist.quantile == 1){ 
          paste0(temp.df$RCI_2021, "\n", "(", temp.df$ci.low_2021, "-",  temp.df$ci.up_2021, ")") 
        } else{ 
          paste0(temp.df$SII_2021, "\n", "(", temp.df$ci.low_2021, "-",  temp.df$ci.up_2021, ")")
        }     
        
      } else if( ("w.quantile" %in% colnames(temp.df)) &  quantile == "ses.results" ){
        
        if(temp.df$w.quantile == 0){
          paste0(temp.df$RCI_2021, "\n", "(", temp.df$ci.low_2021, "-",  temp.df$ci.up_2021, ")")
        } else{
          paste0(temp.df$SII_2021, "\n", "(", temp.df$ci.low_2021, "-",  temp.df$ci.up_2021, ")")
        }
        
      } else {
        paste0(temp.df$m_2021, "\n", "(", temp.df$ci.low_2021, "-",  temp.df$ci.up_2021, ")")
      }
      
    }
    temp.df$"Absolute Trends" <- if("trends_abs" %in% colnames(temp.df)){ temp.df$trends_abs } else { " "}
    temp.df$"Relative Trends" <- if("trends_rel" %in% colnames(temp.df)){ temp.df$trends_rel } else { " "}
    
    # Données jusqu'à 2020
    if (year == 2020) {
      
      temp.df <-  temp.df %>% select("Indicator", "Type of result", "Group 1", "Group 2",
                                     "Estimate 2014 (95% CI)", "Estimate 2016 (95% CI)", "Estimate 2018 (95% CI)", "Estimate 2021 (95% CI)",
                                     "Absolute Trends","Relative Trends" )
      
    } else {
      
      temp.df <-  temp.df %>% select("Indicator", "Type of result", "Group 1", "Group 2",
                                     "Estimate 2014 (95% CI)", "Estimate 2016 (95% CI)", "Estimate 2018 (95% CI)",
                                     "Absolute Trends","Relative Trends" )
      
    }
    if (is.null(dfTable.temp) && nrow(dfTable.temp) == 0) {
      dfTable.temp <- temp.df
    }else {
      dfTable.temp <- rbind(dfTable.temp, temp.df)
    }
    
  }
  
  # Tanslation du nom de la columne dataframe
  if (lang.translation == "France" && !is.null(input$selected_language) ) {
    
    names(dfTable.temp)[names(dfTable.temp) == 'Indicator'] <- 'Indicateur'
    names(dfTable.temp)[names(dfTable.temp) == 'Type of result'] <- 'Type de résultat'
    names(dfTable.temp)[names(dfTable.temp) == 'Group 1'] <- 'Groupe 1'
    names(dfTable.temp)[names(dfTable.temp) == 'Group 2'] <- 'Groupe 2'
    names(dfTable.temp)[names(dfTable.temp) == 'Estimate 2014 (95% CI)'] <- 'Estimation 2014 (95% CI)'
    names(dfTable.temp)[names(dfTable.temp) == 'Estimate 2016 (95% CI)'] <- 'Estimation 2016 (95% CI)'
    names(dfTable.temp)[names(dfTable.temp) == 'Estimate 2018 (95% CI)'] <- 'Estimation 2018 (95% CI)'
    names(dfTable.temp)[names(dfTable.temp) == 'Estimate 2021 (95% CI)'] <- 'Estimation 2021 (95% CI)'
    names(dfTable.temp)[names(dfTable.temp) == 'Absolute Trends'] <- 'Tendances Absolues'
    names(dfTable.temp)[names(dfTable.temp) == 'Relative Trends'] <- 'Tendances Relatives'
    
  }
  
  return(dfTable.temp)
}

# Function pour la visualisation du plot maps
r.maps.raster <- function(temp.var, label.translation, year) { 
  
  # NOTE: Only those indicators and years with >300 observations have estimations; the rest are coded as NAs 
  library(gstat)
  library(rgdal)
  library(RColorBrewer)
  library(spdep)
  library(maptools)
  library(dplyr)
  library(SDMTools)
  
  #-------------------------------------
  # Create a ggplot compatible database
  #-------------------------------------
  
  # List of data Z plot to RasterLayers
  data.raster <<- list()
  
  if (year == 2020) {
    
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
    var.yearGis = NULL
    if (verif.gis == 0) {
      var.yearGis <- c(2016,2018,2021)
    } else {
      var.yearGis <- c(2014,2016,2018,2021)
    }

    # Need to do it by indicator and year
    for (temp.year in var.yearGis){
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

    if (temp.ylab == "Access") {
      temp.ylab = label.translation$plot.title.y1.labsGeo
    } else if(temp.ylab == "Preval.") {
      temp.ylab = label.translation$plot.title.y2.labsGeo
    }

    temp.zmax=max(sp$resI, na.rm=T) ; temp.zmax=round(temp.zmax,2)
    temp.zmin=min(sp$resI, na.rm=T) ; temp.zmin=round(temp.zmin,2)

    # Add file details for saving the image
    par(mfrow=c(1,3),mar=c(1,1,1,1))
    for (temp.year in var.yearGis){
      # Subset information for the year
      sp.temp=sp[sp$year==temp.year,]
      # Plot blank and a warning if not enough data (<300 observations)
      if(all(is.na(sp.temp$total))){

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

        # Add to list the value pixel to RasterLayer
        pixelToRaster <<- raster(z, "temp.var.pred")
        crs(pixelToRaster) <<- "+proj=longlat +datum=WGS84 +no_defs +ellps=WGS84 +towgs84=0,0,0"
        #pixelToRaster <<- projectExtent(pixelToRaster, crs)
        data.raster[[length(data.raster)+1]] <<- pixelToRaster

      }
    }
    
  } else {
    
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
    
    if (temp.ylab == "Access") {
      temp.ylab = label.translation$plot.title.y1.labsGeo
    } else if(temp.ylab == "Preval.") {
      temp.ylab = label.translation$plot.title.y2.labsGeo
    }
    
    temp.zmax=max(sp$resI, na.rm=T) ; temp.zmax=round(temp.zmax,2)
    temp.zmin=min(sp$resI, na.rm=T) ; temp.zmin=round(temp.zmin,2)
    
    # Add file details for saving the image
    par(mfrow=c(1,3),mar=c(1,1,1,1))
    for (temp.year in c(2014,2016,2018)){
      # Subset information for the year
      sp.temp=sp[sp$year==temp.year,]
      # Plot blank and a warning if not enough data (<300 observations)
      if(all(is.na(sp.temp$total))){
        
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
        
        # Add to list the value pixel to RasterLayer
        pixelToRaster <<- raster(z, "temp.var.pred")
        crs(pixelToRaster) <<- "+proj=longlat +datum=WGS84 +no_defs +ellps=WGS84 +towgs84=0,0,0"
        #pixelToRaster <<- projectExtent(pixelToRaster, crs)
        data.raster[[length(data.raster)+1]] <<- pixelToRaster
        
      }
    }
    
  }
  
  # Assined to variable global
  data.raster[[length(data.raster)+1]] <<- temp.ylab
  
  return(data.raster)
  
}

# Function pour la visualisation du plot mortalité
mortality.plot <- function(temp.var, label.translation){
  
  if (temp.var == "France") {
    levels(mortality$Indicator)[levels(mortality$Indicator)=="U5"] <- "Mortalité (moins 5 ans)"
    levels(mortality$Indicator)[levels(mortality$Indicator)=="infant"] <- "Mortalité infantile"
    levels(mortality$Indicator)[levels(mortality$Indicator)=="neonatal"] <- "Mortalité néonatale"
    levels(mortality$Intervention)[levels(mortality$Intervention)=="PIVOT"] <- "Zone d'intervention du HSS"
    levels(mortality$Intervention)[levels(mortality$Intervention)=="ROD"] <- "Reste du district (RoD)"
  }else {
    levels(mortality$Indicator)[levels(mortality$Indicator)=="U5"] <- "Under 5 mortality"
    levels(mortality$Indicator)[levels(mortality$Indicator)=="infant"] <- "Infant mortality"
    levels(mortality$Indicator)[levels(mortality$Indicator)=="neonatal"] <- "Neonatal mortality"
    levels(mortality$Intervention)[levels(mortality$Intervention)=="PIVOT"] <- "HSS intervention catchement"
    levels(mortality$Intervention)[levels(mortality$Intervention)=="ROD"] <- "Rest of the District (RoD)"
  }
  
  # Create figure
  pd=position_dodge(.1)
  
  # Valeur margin plot
  mrg <- list( l = 55, r = 10, b = 0, t = 60, pad = 4 )
  
  mortality.plot=ggplotly(ggplot(mortality,aes(x=year,y=Estimate,group=Intervention,colour=Indicator,linetype=Intervention, text = paste0(label.translation$plot.title.year.labs ," : ", year, "<br>",
                                                                                                                                          label.translation$plot.title.estmate.labs, " : ", Estimate, "<br>",
                                                                                                                                          label.translation$plot.title.intervention.labs, " : ", Intervention, "<br>",
                                                                                                                                          label.translation$plot.title.indicateur.labs, " : ", Indicator))) +
                            geom_errorbar(aes(ymin=lower,ymax=upper), 
                                          width=0.2,size=0.25,colour='darkgrey',position=pd) +
                            geom_line(position=pd) + 
                            geom_point(position=pd, size=2.5) +
                            facet_grid(cols=vars(Indicator), scales = "free_y")+
                            scale_colour_manual(values = c('darkgreen','darkred','darkblue'))+
                            labs(x='',y='Mortality (deaths/1000)', title=label.translation$plot.title.catchment)+ 
                            theme(strip.background = element_blank(),strip.text.x = element_blank())+
                            theme(legend.position = 'none', plot.title = element_text(hjust = 0.5),  axis.text.x=element_blank(),axis.ticks.x=element_blank(), plot.margin=unit(c(0,0,0,0), "cm")), tooltip= c("text") )# (top, right, bottom, left margins) 
  
  abs.change.plot=ggplotly(ggplot(mortality,aes(x=year,y=absolute,group=Intervention,colour=Indicator,linetype=Intervention, text = paste0(label.translation$plot.title.year.labs ," : ", year, "<br>",
                                                                                                                                           label.translation$plot.title.absolue.labs, " : ", absolute, "<br>",
                                                                                                                                           label.translation$plot.title.intervention.labs, " : ", Intervention, "<br>",
                                                                                                                                           label.translation$plot.title.indicateur.labs, " : ", Indicator))) +
                             geom_line(position=pd) + 
                             geom_point(position=pd, size=2.5) +
                             geom_hline(yintercept=0, colour='black', lty="dashed")+
                             facet_grid(cols=vars(Indicator), scales = "free_y")+
                             scale_colour_manual(values = c('darkgreen','darkred','darkblue'))+
                             labs(x='',y='Absolute change (deaths/1000)')+ 
                             theme(strip.background = element_blank(),strip.text.x = element_blank())+
                             theme(legend.position="none", axis.text.x=element_blank(),axis.ticks.x=element_blank(), plot.margin=unit(c(0,0,0,0), "cm")), tooltip= c("text") )# (top, right, bottom, left margins) 
  
  rel.change.plot=ggplotly(ggplot(mortality,aes(x=year,y=relative,group=Intervention,colour=Indicator,linetype=Intervention, text = paste0(label.translation$plot.title.year.labs ," : ", year, "<br>",
                                                                                                                                           label.translation$plot.title.relative.labs, " : ", relative, "<br>",
                                                                                                                                           label.translation$plot.title.intervention.labs, " : ", Intervention, "<br>",
                                                                                                                                           label.translation$plot.title.indicateur.labs, " : ", Indicator))) +
                             geom_line(position=pd) + 
                             geom_point(position=pd, size=2.5) +
                             geom_hline(yintercept=0, colour='black', lty="dashed")+
                             facet_grid(cols=vars(Indicator), scales = "free_y")+
                             scale_colour_manual(values = c('darkgreen','darkred','darkblue'))+
                             labs(x='',y='Relative change (%)')+ 
                             theme(strip.background = element_blank(),strip.text.x = element_blank())+
                             theme(legend.position="none", axis.ticks.x=element_blank(), plot.margin=unit(c(0,0,0,0), "cm")), tooltip= c("text") )# (top, right, bottom, left margins) 
  
  #grid.arrange(mortality.plot, abs.change.plot, rel.change.plot, nrow=3)
  subplot(mortality.plot, abs.change.plot,rel.change.plot, nrows = 3, margin = 0.02) %>% 
    layout(#legend = list( orientation = "h"), 
      yaxis = list(title = label.translation$plot.title.y1.mort),
      yaxis2 = list(title = label.translation$plot.title.y2.mort),
      yaxis3 = list(title = label.translation$plot.title.y3.mort),
      font = list(size = 11),
      showlegend = FALSE, 
      margin = mrg ) 
  
}

# Actualisation de raster
act.raster <- reactiveValues(raster.refresh = 0)

# Labels titre des plots
lab.plot.translation <- reactiveValues(plot.title.ifd = NULL,
                                       plot.title.y1.ifd = NULL,
                                       plot.title.y2.ifd= NULL,
                                       plot.title.catchment = NULL,
                                       plot.title.commune = NULL,
                                       plot.title.equity.eco = NULL,
                                       plot.title.equity.dst = NULL,
                                       plot.title.xeco.labs = NULL,
                                       plot.title.xdst.labs = NULL,
                                       plot.title.y1.labsSII = NULL,
                                       plot.title.y2.labsRCI = NULL,
                                       plot.title.y1.labsGeo = NULL,
                                       plot.title.y2.labsGeo = NULL,
                                       plot.title.year.labs =NULL,
                                       plot.title.mean.labs = NULL,
                                       plot.title.catchment.labs = NULL,
                                       plot.title.quantile.labs = NULL,
                                       plot.title.group.labs = NULL,
                                       plot.title.commune.labs = NULL,
                                       plot.title.ciLow.labs = NULL,
                                       plot.title.ciUp.labs = NULL,
                                       plot.title.sii.labs = NULL,
                                       plot.title.rci.labs = NULL,
                                       plot.title.y1.mort = NULL,
                                       plot.title.y2.mort = NULL,
                                       plot.title.y3.mort = NULL
)

# Table reactive raster
raster.table <- reactiveValues( raster.2014 = NULL,
                                raster.2016 = NULL,
                                raster.2018 = NULL,
                                raster.label = NULL)

# Identification d'utilisation filtre type de résultats
use.resultat <- reactiveValues(action = "other")

# Initialisation interface filtre type de résultats
output$UiSelectFilterIndicateurs <- renderUI({
  
  selectInput(
    "sFilterIndicateurs",
    label = i18n()$t("Type de résultats"),
    choices = list(
      "Select"='',
      "District d’Ifanadiana" = "ifanadiana",
      "Par zone d’intervention" = "categorie",
      "Par Commune" = "parCommune",
      "Inégalités économiques" = "economique",
      "Inégalités géographiques" = "geographique",
      "Distribution géographique" = "mapsIfanadiana"
    ) %>% stats::setNames(c(i18n()$t('Select'), i18n()$t('District d’Ifanadiana'),
                            i18n()$t('Par zone d’intervention'), i18n()$t('Par Commune'),
                            i18n()$t('Inégalités économiques'), i18n()$t('Inégalités géographiques'),
                            i18n()$t('Distribution géographique') )),
    selected = NULL, multiple = T
  )
  
})

# Evènement du select de régroupement des indicateurs
observeEvent(c(input$sGrouping), {
  
  # Récuération de valeur selectInput : grouping
  inputGrouping <- input$sGrouping
  
  # Modidier l'indormation du select d'indicateurs pour l'onglet : comparaison générale 
  output$UiSelectIndicator <- renderUI({ 
    
    if((input$selected_language == "english" | input$selected_language == "Anglais") ){
      
      selectGroupIndic.df <- subset(variableIndicators, 
                                    group_english == inputGrouping)
      selectInput("sIndicateur", 
                  label = i18n()$t("Indicateur"), 
                  choices = c(unique(as.character(selectGroupIndic.df$label_english))), 
                  selected = NULL)
      
    }else{
      
      selectGroupIndic.df <- subset(variableIndicators, 
                                    group_french == inputGrouping)
      selectInput("sIndicateur", 
                  label = i18n()$t("Indicateur"), 
                  choices = c(unique(as.character(selectGroupIndic.df$label_french))), 
                  selected = NULL)
      
    }
    
  })
  
  # Récuperer la variable associée
  if ( ( inputGrouping=="Mortalité des enfants (moins 5 ans)" || 
         inputGrouping=="Mortality – Children under 5 years") && 
       use.resultat$action != "mortality" ) {
    
    output$UiSelectFilterIndicateurs <- renderUI({
      
      selectInput(
        "sFilterIndicateurs",
        label = i18n()$t("Type de résultats"),
        choices = list(
          "Select"='',
          "Par zone d’intervention" = "categorie"
        ) %>% stats::setNames(c(i18n()$t('Select'),
                                i18n()$t('Par zone d’intervention') )),
        selected = NULL, multiple = T
      )
      
    })
    
    use.resultat$action <- "mortality"
    
  }else if(use.resultat$action == "mortality") {
    
    output$UiSelectFilterIndicateurs <- renderUI({
      
      selectInput(
        "sFilterIndicateurs",
        label = i18n()$t("Type de résultats"),
        choices = list(
          "Select"='',
          "District d’Ifanadiana" = "ifanadiana",
          "Par zone d’intervention" = "categorie",
          "Par Commune" = "parCommune",
          "Inégalités économiques" = "economique",
          "Inégalités géographiques" = "geographique",
          "Distribution géographique" = "mapsIfanadiana"
        ) %>% stats::setNames(c(i18n()$t('Select'), i18n()$t('District d’Ifanadiana'),
                                i18n()$t('Par zone d’intervention'), i18n()$t('Par Commune'),
                                i18n()$t('Inégalités économiques'), i18n()$t('Inégalités géographiques'),
                                i18n()$t('Distribution géographique') )),
        selected = NULL, multiple = T
      )
      
    })
    
    use.resultat$action <- "other"
    
  }
  
})

# SelectInput Onglet Visualisation Cohorte
observeEvent(c(input$sIndicateur, input$sFilterIndicateurs), {
  
  # Vérification si la valeur de l'indicateur n'est pas vide
  if (!is.null(input$sIndicateur) && input$sIndicateur != "") {
    
    # Récuperer la variable associée
    if((input$selected_language == "english" | input$selected_language == "Anglais") ){
      
      var.input <- subset(variableIndicators, label_english == input$sIndicateur)
      
      # Label choix de l'indicateur
      var.indicatorSelect <- as.character(var.input$label_english)
      
    }else{
      
      var.input <- subset(variableIndicators, label_french == input$sIndicateur)
      
      # Label choix de l'indicateur
      var.indicatorSelect <- as.character(var.input$label_french)
      
    }
    
    variable.temp <- as.character(var.input$variable)
    
    # Titre du TabBox
    output$titleTab<- renderText({
      var.indicatorSelect
    })
    
  }
  
  else {
    
    # Titre du TabBox
    output$titleTab<- renderText({
      NULL
    })
    
  } 
  
  # Valeur indicteur et de la filtre de l'indicateur
  selectIndic <- input$sFilterIndicateurs
  indicator.type <- input$sIndicateur
  
  # Information de la table des plots
  dbTable <- reactiveValues( data = data.frame(NULL) )
  
  if (length(selectIndic) >= 1) {
    
    # HTML pour les graphes et les tables
    viewGraphe <- list()
    
    # Identification des indicateurs choisis
    verif.indic <- reactiveValues(data =  data.frame(ifandadiana = FALSE, categorie = FALSE, 
                                                     parCommune = FALSE, economique = FALSE, 
                                                     geographique = FALSE, mapsIfanadiana = FALSE) )
    
    # Initialisation valeur par defaut
    verif.indic$data$ifanadiana <- FALSE 
    verif.indic$data$categorie <- FALSE 
    verif.indic$data$parCommune <- FALSE 
    verif.indic$data$economique <- FALSE 
    verif.indic$data$geographique <- FALSE 
    verif.indic$data$mapsIfanadiana <- FALSE 
    
    # Boucle de selection des indicateurs multiple
    for (i in 1:length(selectIndic)) {
      
      # Label du graphe et la table
      lab <- selectIndic[i]
      
      if(lab == "ifanadiana"){
        
        viewGraphe[[i]] <- column(width = 12, plotlyOutput('plot11'))
        
        # Identification activer
        verif.indic$data$ifanadiana <- TRUE 
        
      }else if(lab == "categorie"){
        
        viewGraphe[[i]] <- column(width = 12, plotlyOutput('plot12'), br(), uiOutput("uiImgLegendCategorie"))
        
        # Identification activer
        verif.indic$data$categorie <- TRUE
        
      }else if(lab == "parCommune"){
        
        if (!indicator.type %in% c("Composite coverage index","Indice de couverture composite")) {
          
          viewGraphe[[i]] <- column(width = 12, plotlyOutput('plot6'))
          
          # Identification activer
          verif.indic$data$parCommune <- TRUE 
          
        }else{
          
          viewGraphe[[i]] <- column(width = 12, hr(),
                                    tags$div(class="text-center", 
                                             h3(i18n()$t("L'indicateur choisi n'a pas suffisamment de données pour permettre la visualisation par commune. Veuillez choisir un autre indicateur"))
                                    ), hr())
          
        }
        
      }else if(lab == "economique"){
        
        if (!indicator.type %in% c("Composite coverage index","Indice de couverture composite")) {
          
          viewGraphe[[i]] <- column(width = 12, 
                                    plotlyOutput('plot21'),
                                    tags$div(id="labsLegend", style= "font-size: 16px !important; margin-top: -5px; ", class ="text-center", textOutput("labsx.economique")),
                                    uiOutput("uiImgLegendEconomique"),
                                    #tags$div(id="imgLegend", class ="text-center", tags$img(src = i18n()$t("./legend_fr.png")) ),
                                    plotlyOutput('plot22'), 
                                    plotlyOutput('plot23'))
        }else{
          
          viewGraphe[[i]] <- column(width = 12, 
                                    plotlyOutput('plot21'),
                                    tags$div(id="labsLegend", style= "font-size: 16px !important; margin-top: -5px; ", class ="text-center", textOutput("labsx.economique")),
                                    uiOutput("uiImgLegendEconomique"))
        }
        
        # Identification activer
        verif.indic$data$economique <- TRUE 
        
      }else if(lab == "geographique"){
        
        if (!indicator.type %in% c("Composite coverage index","Indice de couverture composite")) {
          
          viewGraphe[[i]] <- column(width = 12, 
                                    plotlyOutput('plot31'),
                                    tags$div(id="labsLegend", style= "font-size: 16px !important; margin-top: -5px;", class ="text-center", textOutput("labsx.geographique") ),
                                    uiOutput("uiImgLegendGeographique"),
                                    #tags$div(id="imgLegend", class ="text-center", tags$img(src = i18n()$t("./legend_fr.png")) ),
                                    plotlyOutput('plot32'),
                                    plotlyOutput('plot33'))
          
        }else{
          
          viewGraphe[[i]] <- column(width = 12, 
                                    plotlyOutput('plot31'),
                                    tags$div(id="labsLegend", style= "font-size: 16px !important; margin-top: -5px;", class ="text-center", textOutput("labsx.geographique") ),
                                    uiOutput("uiImgLegendGeographique"))
          
        }
        
        # Identification activer
        verif.indic$data$geographique <- TRUE 
        
      }else{
        
        if (!indicator.type %in% c("Composite coverage index","Indice de couverture composite")) {
          
          viewGraphe[[i]] <- column(width = 12,
                                    #plotOutput('plot5'),
                                    tags$div(class="text-center",
                                             style= "font-size: 18px !important; font-family :Arial, sans-serif;",
                                             i18n()$t("Distribution géographique")
                                    ),
                                    uiOutput("uiMapsgeom"))
          
          # Identification activer
          verif.indic$data$mapsIfanadiana <- TRUE 
          
          # Frequence d'utilisation
          act.raster$raster.refresh <- act.raster$raster.refresh + 1 
          
        }else{
          
          viewGraphe[[i]] <- column(width = 12, hr(),
                                    tags$div(class="text-center", 
                                             h3(i18n()$t("L'indicateur choisi n'a pas suffisamment de données pour permettre la visualisation de sa distribution géographique. Veuillez choisir un autre indicateur"))
                                    ), hr())
          
        }
        
      }
      
    }
    
    # Affichage des graphes
    output$plotGraphe <- renderUI({ 
      
      fluidRow(
        
        viewGraphe
        
      )
      
    })
    
    # Afficher des tables sur les graphes précédents
    output$tableInfo <- renderUI({ 
      
      fluidRow(
        
        box( width = 12, #title = i18n()$t("Information des graphes"),  collapsible = TRUE, solidHeader = TRUE,
             DT::dataTableOutput("tablePlot"),
             fluidRow(
               p(class = 'text-center',
                 downloadButton('bt_export_results_plot', i18n()$t('Exporter la table'))
               )
             )
        )
        
      )
      
    })
    
    # Vérification si la valeur de l'indicateur n'est pas vide
    if (!is.null(input$sIndicateur) && input$sIndicateur != "") {
      
      # Label du variable choisi
      label.input <- as.character(var.input$variable)
      
      lab.plot.translation$plot.title.ifd <- i18n()$t('Résultats pour Ifanadiana')
      lab.plot.translation$plot.title.y1.labs <- i18n()$t('Accès aux soins de santé')
      lab.plot.translation$plot.title.y2.labs <- i18n()$t('Prévalence')
      lab.plot.translation$plot.title.catchment <- i18n()$t("Résultats par zone d’intervention")
      lab.plot.translation$plot.title.commune <- i18n()$t('Résultats par commune')
      
      lab.plot.translation$plot.title.equity.eco <- i18n()$t('Inégalités économiques')
      lab.plot.translation$plot.title.xeco.labs <- i18n()$t('Groupe de richesse (1 = le plus pauvre; 5 = le plus riche)')
      lab.plot.translation$plot.title.xeco.comp.labs <- i18n()$t('Groupe de richesse (Q1-Q2 = le plus pauvre; Q3-Q5 = le plus riche)')
      lab.plot.translation$plot.title.equity.dst <- i18n()$t('Inégalités géographiques')
      lab.plot.translation$plot.title.xdst.labs <- i18n()$t('Groupe de distance (Km)')
      #lab.plot.translation$plot.title.xdst.comp.labs <- i18n()$t('Groupe de distance (Km)')
      lab.plot.translation$plot.title.y1.labsSII <- i18n()$t('Inégalité absolue (SII)')
      lab.plot.translation$plot.title.y2.labsRCI <- i18n()$t('Inégalité relative (RCI)')
      
      lab.plot.translation$plot.title.y1.labsGeo <- i18n()$t('Accès (%)')
      lab.plot.translation$plot.title.y2.labsGeo <- i18n()$t('Prévalence')
      
      lab.plot.translation$plot.title.year.labs <- i18n()$t('Année')
      lab.plot.translation$plot.title.mean.labs <- i18n()$t('Moyenne')
      lab.plot.translation$plot.title.catchment.labs <- i18n()$t('Localité')
      lab.plot.translation$plot.title.quantile.labs <- i18n()$t('Quantile')
      lab.plot.translation$plot.title.group.labs <- i18n()$t('Interaction')
      lab.plot.translation$plot.title.commune.labs <- i18n()$t('Commune')
      lab.plot.translation$plot.title.ciLow.labs <- i18n()$t('Min CI')
      lab.plot.translation$plot.title.ciUp.labs <- i18n()$t('Max CI')
      lab.plot.translation$plot.title.sii.labs <- i18n()$t('SII')
      lab.plot.translation$plot.title.rci.labs <- i18n()$t('RCI')
      
      lab.plot.translation$plot.title.y1.mort <- i18n()$t('Mortalité <br> (décès / 1000)')
      lab.plot.translation$plot.title.y2.mort <- i18n()$t('Changement absolue <br> (décès / 1000)')
      lab.plot.translation$plot.title.y3.mort <- i18n()$t('Changement <br> relative (%)')
      lab.plot.translation$plot.title.estmate.labs <- i18n()$t('Estimation')
      lab.plot.translation$plot.title.absolue.labs <- i18n()$t('Absolue')
      lab.plot.translation$plot.title.relative.labs <- i18n()$t('Relative')
      lab.plot.translation$plot.title.intervention.labs <- i18n()$t('Intervention')
      lab.plot.translation$plot.title.indicateur.labs <- i18n()$t('Indicateur')
      
      ####################################
      ## Onglet : Comparaison générale
      ####################################
      
      if( (verif.indic$data$ifanadiana == TRUE || verif.indic$data$categorie == TRUE  || verif.indic$data$parCommune == TRUE) && variable.temp != "mortality") {
        
        
        if (!indicator.type %in% c("Composite coverage index","Indice de couverture composite")) {
          
          # Actualiser l'information du plot 11 et 12
          r.ifd.plot(label.input, input$selected_language, FALSE, as.numeric(vals$year[session$token]))
          
          # Actualiser l'information du plot 6
          r.commune.plot(label.input, as.numeric(vals$year[session$token]))
          
        }else{
          
          # Actualiser l'information du plot 11 et 12
          r.ifd.plot(label.input, input$selected_language, TRUE, as.numeric(vals$year[session$token]))
          
        }
        
        # Ajouter la table du district d'Ifanadiana
        if(verif.indic$data$ifanadiana == TRUE){
          
          if(nrow(dbTable$data) == 0 && is.null(dbTable$data)){
            
            dbTable$data <- structure.table(var.indicatorSelect, 
                                            i18n()$t('District d’Ifanadiana'),
                                            ifd.results, 
                                            " ", input$selected_language, as.numeric(vals$year[session$token]))
            
          }else{
            
            dbTable$data <- rbind(dbTable$data,
                                  structure.table(var.indicatorSelect, 
                                                  i18n()$t('District d’Ifanadiana'),
                                                  ifd.results, 
                                                  " ", input$selected_language, as.numeric(vals$year[session$token]))
            )
            
          }
          
        }
        
        # Ajouter la table par zone d'intervention
        if(verif.indic$data$categorie == TRUE){
          
          if(nrow(dbTable$data) == 0 && is.null(dbTable$data)){
            
            dbTable$data <- structure.table(var.indicatorSelect, 
                                            i18n()$t('Par zone d’intervention'),
                                            catch.results, 
                                            " ", input$selected_language, as.numeric(vals$year[session$token]))
            
          }else{
            
            dbTable$data <- rbind(dbTable$data,
                                  structure.table(var.indicatorSelect, 
                                                  i18n()$t('Par zone d’intervention'),
                                                  catch.results,
                                                  " ", input$selected_language, as.numeric(vals$year[session$token]))
            )
            
          }
          
        }
        
        # Ajouter la table par commune
        if(verif.indic$data$parCommune == TRUE && 
           !indicator.type %in% c("Composite coverage index","Indice de couverture composite") ){
          
          if(nrow(dbTable$data) == 0 && is.null(dbTable$data)){
            
            dbTable$data <- structure.table(var.indicatorSelect, 
                                            i18n()$t('Par Commune'),
                                            commune.results,
                                            " ", input$selected_language, as.numeric(vals$year[session$token]))
            
          }else{
            
            dbTable$data <- rbind(dbTable$data,
                                  structure.table(var.indicatorSelect, 
                                                  i18n()$t('Par Commune'),
                                                  commune.results, 
                                                  " ", input$selected_language, as.numeric(vals$year[session$token]))
            )
            
          }
          
        }
        
        # Legende du plot categorie
        output$uiImgLegendCategorie <- renderUI({ 
          
          NULL
          
        })
        
        # Ploter l'information
        output$plot11 <- renderPlotly({
          
          if (!indicator.type %in% c("Composite coverage index","Indice de couverture composite")) {
            # Afficher le plot
            ifd.plot(label.input, 1, lab.plot.translation, as.numeric(vals$year[session$token])) #, FALSE
          }else{
            # Afficher le plot
            ifd.plot.composite(label.input, 1, lab.plot.translation, as.numeric(vals$year[session$token]))
          }
          
          
        })
        
        # Ploter l'information
        output$plot12 <- renderPlotly({
          
          if (!indicator.type %in% c("Composite coverage index","Indice de couverture composite")) {
            # Afficher le plot
            ifd.plot(label.input, 2, lab.plot.translation, as.numeric(vals$year[session$token])) #, FALSE
          }else{
            # Afficher le plot
            ifd.plot.composite(label.input, 2, lab.plot.translation, as.numeric(vals$year[session$token]))
          }
          
        })
        
        # Ploter l'information
        output$plot6 <- renderPlotly({
          
          # Afficher le plot
          commune.plot(label.input, lab.plot.translation, as.numeric(vals$year[session$token]))
          
        })
        
      } # Fin graphiques District d'Ifanadiana et Par zone d'intervention
      
      if (verif.indic$data$categorie == TRUE && variable.temp == "mortality") {
        
        # Ajouter la table par zone d'intervention
        dbTable$data <- structure.table(var.indicatorSelect,
                                        i18n()$t('Par zone d’intervention'),
                                        mortality.table,
                                        " ", input$selected_language, as.numeric(vals$year[session$token]))
        
        # Legende du plot quantile économique 
        output$uiImgLegendCategorie <- renderUI({ 
          
          tags$div(class ="text-center", id="imgLegend", tags$img(src = i18n()$t("./mortality_fr.png")) )
          
        })
        
        # Ploter l'information
        output$plot12 <- renderPlotly({
          
          # Afficher le plot
          langue_sesion <- input$selected_language
          mortality.plot(langue_sesion, lab.plot.translation)
          
        })
        
        
      }
      
      ####################################
      ## Onglet : Inégalité
      ####################################
      
      if(verif.indic$data$economique == TRUE || verif.indic$data$geographique == TRUE) {
        
        if (!indicator.type %in% c("Composite coverage index","Indice de couverture composite")) {
          
          # Actualiser l'information du plot 2
          r.equity.plotWealth(label.input, input$selected_language, FALSE, as.numeric(vals$year[session$token]))
          # Actualiser l'information du plot 3 et 4
          r.equity.plotDistance(label.input, input$selected_language, FALSE, as.numeric(vals$year[session$token]))
          
        }else{
          
          # Actualiser l'information du plot 2
          r.equity.plotWealth(label.input, input$selected_language, TRUE, as.numeric(vals$year[session$token]))
          # Actualiser l'information du plot 3 et 4
          r.equity.plotDistance(label.input, input$selected_language, TRUE, as.numeric(vals$year[session$token]))
          
        }
        
        # Ajouter la table par inégalités économiques : ses5.results et ses.results
        if(verif.indic$data$economique == TRUE){
          
          if(nrow(dbTable$data) == 0 && is.null(dbTable$data)){
            
            if(!indicator.type %in% c("Composite coverage index","Indice de couverture composite")){
              dbTable$data <- structure.table(var.indicatorSelect, 
                                              i18n()$t('Inégalités économiques'),
                                              ses5.results,
                                              "normal", input$selected_language, as.numeric(vals$year[session$token]))
            }else{
              dbTable$data <- structure.table(var.indicatorSelect, 
                                              i18n()$t('Inégalités économiques'),
                                              ses.results,
                                              "composite", input$selected_language, as.numeric(vals$year[session$token]))
            }
            
            
          }else{
            
            if(!indicator.type %in% c("Composite coverage index","Indice de couverture composite")){
              
              dbTable$data <- rbind(dbTable$data,
                                    structure.table(var.indicatorSelect,
                                                    i18n()$t('Inégalités économiques'),
                                                    ses5.results,
                                                    "normal", input$selected_language, as.numeric(vals$year[session$token]))
              )
              
              # ses.results
              dbTable$data <- rbind(dbTable$data,
                                    structure.table(var.indicatorSelect, 
                                                    i18n()$t('Inégalités économiques'),
                                                    ses.results, 
                                                    "ses.results", input$selected_language, as.numeric(vals$year[session$token]))
              )
              
            }else{
              
              # ses.results
              dbTable$data <- rbind(dbTable$data,
                                    structure.table(var.indicatorSelect, 
                                                    i18n()$t('Inégalités économiques'),
                                                    ses.results, 
                                                    "composite", input$selected_language, as.numeric(vals$year[session$token]))
              )
              
            }
            
            # ses5.results
            
            
            
          }
          
        }
        
        # Ajouter la table par inégalités économiques : dist3.results et dist.results
        if(verif.indic$data$geographique == TRUE){
          
          if(nrow(dbTable$data) == 0 && is.null(dbTable$data)){
            
            if(!indicator.type %in% c("Composite coverage index","Indice de couverture composite")) {
              dbTable$data <- structure.table(var.indicatorSelect, 
                                              i18n()$t('Inégalités géographiques'),
                                              dist3.results, 
                                              "normal", input$selected_language, as.numeric(vals$year[session$token]))
            }else{
              dbTable$data <- structure.table(var.indicatorSelect, 
                                              i18n()$t('Inégalités géographiques'),
                                              dist.results, 
                                              "composite", input$selected_language, as.numeric(vals$year[session$token]))
            }
            
            
          }else{
            
            if(!indicator.type %in% c("Composite coverage index","Indice de couverture composite")) {
              # dist3.results
              dbTable$data <- rbind(dbTable$data,
                                    structure.table(var.indicatorSelect, 
                                                    i18n()$t('Inégalités géographiques'),
                                                    dist3.results, 
                                                    "normal", input$selected_language, as.numeric(vals$year[session$token]))
              )
              
              # dist.results
              dbTable$data <- rbind(dbTable$data,
                                    structure.table(var.indicatorSelect, 
                                                    i18n()$t('Inégalités géographiques'),
                                                    dist.results,
                                                    "dist.results", input$selected_language, as.numeric(vals$year[session$token])))
            }else{
              
              # dist.results
              dbTable$data <- rbind(dbTable$data,
                                    structure.table(var.indicatorSelect, 
                                                    i18n()$t('Inégalités géographiques'),
                                                    dist.results,
                                                    "composite", input$selected_language, as.numeric(vals$year[session$token])))
              
            }
            
            
          }
          
        }
        
        # Plot graphiques
        if(!indicator.type %in% c("Composite coverage index","Indice de couverture composite")) {
          
          # Plot Inégalités Economiques
          # Ploter l'information
          output$plot21 <- renderPlotly({
            
            # Afficher le plot
            equity.plot(label.input, type.plot = 'wealth', 1, lab.plot.translation, as.numeric(vals$year[session$token]))
            
          })
          
          # Labels X du plot quantile economique
          output$labsx.economique <- renderText({
            
            lab.plot.translation$plot.title.xeco.labs
            
          })
          
          # Legende du plot quantile économique 
          if (as.numeric(vals$year[session$token]) == 2020) {
            
            output$uiImgLegendEconomique <- renderUI({ 
              tags$div(id="imgLegend", class ="text-center", tags$img(src = i18n()$t("./legend_fr.png")) )
            })
            
          } else {
            
            output$uiImgLegendEconomique <- renderUI({ 
              tags$div(id="imgLegend", class ="text-center", tags$img(src = i18n()$t("./legend_fr_2018.png")) )
            })
            
          }
          
          
          # Ploter l'information
          output$plot22 <- renderPlotly({
            
            # Afficher le plot
            equity.plot(label.input, type.plot = 'wealth', 2, lab.plot.translation, as.numeric(vals$year[session$token]))
            
          })
          
          # Ploter l'information
          output$plot23 <- renderPlotly({
            
            # Afficher le plot
            equity.plot(label.input, type.plot = 'wealth', 3, lab.plot.translation, as.numeric(vals$year[session$token]))
            
          })
          
          # Plot Inégalités Géographiques
          # Ploter l'information
          output$plot31 <- renderPlotly({
            
            # Afficher le plot
            equity.plot(label.input, type.plot = 'distance', 1, lab.plot.translation, as.numeric(vals$year[session$token]))
            
          })
          
          # Labels X du plot quantile geographique
          output$labsx.geographique <- renderText({
            
            lab.plot.translation$plot.title.xdst.labs
            
          })
          
          # Legende du plot quantile géogrpahique
          if (as.numeric(vals$year[session$token]) == 2020) {
            
            output$uiImgLegendGeographique <- renderUI({ 
              tags$div(id="imgLegend", class ="text-center", tags$img(src = i18n()$t("./legend_fr.png")) )
            })
            
          }else {
            
            output$uiImgLegendGeographique <- renderUI({ 
              tags$div(id="imgLegend", class ="text-center", tags$img(src = i18n()$t("./legend_fr_2018.png")) )
            })
            
          }
          
          # Ploter l'information
          output$plot32 <- renderPlotly({
            
            # Afficher le plot
            equity.plot(label.input, type.plot = 'distance', 2, lab.plot.translation, as.numeric(vals$year[session$token]))
            
          })
          
          # Ploter l'information
          output$plot33 <- renderPlotly({
            
            # Afficher le plot
            equity.plot(label.input, type.plot = 'distance', 3, lab.plot.translation, as.numeric(vals$year[session$token]))
            
          })
          
          # # Ploter l'information
          # output$plot4 <- renderPlotly({
          #   
          #   # Afficher le plot
          #   trends.plot(label.input)
          #   
          # })
          
        }else{
          
          # Plot Inégalités Economiques
          # Ploter l'information
          output$plot21 <- renderPlotly({
            
            # Afficher le plot
            equity.plot.composite(label.input, type.plot = 'wealth', lab.plot.translation, as.numeric(vals$year[session$token]))
            
          })
          
          # Labels X du plot quantile economique
          output$labsx.economique <- renderText({
            
            lab.plot.translation$plot.title.xeco.comp.labs
            
          })
          
          # Legende du plot quantile économique 
          output$uiImgLegendEconomique <- renderUI({ 
            
            tags$div(id="imgLegend", class ="text-center", tags$img(src = i18n()$t("./legend_plot_fr.png")) )
            
          })
          
          
          # Plot Inégalités Géographiques
          # Ploter l'information
          output$plot31 <- renderPlotly({
            
            # Afficher le plot
            equity.plot.composite(label.input, type.plot = 'distance', lab.plot.translation, as.numeric(vals$year[session$token]))
            
          })
          
          # Labels X du plot quantile geographique
          output$labsx.geographique <- renderText({
            
            lab.plot.translation$plot.title.xdst.labs
            
          })
          
          # Legende du plot quantile géogrpahique
          output$uiImgLegendGeographique <- renderUI({ 
            
            tags$div(id="imgLegend", class ="text-center", tags$img(src = i18n()$t("./legend_plot_fr.png")) )
            
          })
          
          
        }
        
        
        
      }
      
      ######################################
      ## Onglet : Distribution géographique
      ######################################
      
      if(verif.indic$data$mapsIfanadiana == TRUE  && variable.temp != "con.index") {
        
        # Actualiser l'information du plot 5
        r.maps.plot(label.input, as.numeric(vals$year[session$token]))
        
        # Vérification si le données est normal
        if (data.gis.results) {
          
          output$uiMapsgeom <- renderUI({
            
            leafletOutput("mapgeo", height = "510px")
            
          })
          
          # Convertion resulat gis.results to RasterLayer
          r.maps.raster(label.input, lab.plot.translation, as.numeric(vals$year[session$token]))
          
          # Ajouter la table par distribution géographique
          if(nrow(dbTable$data) == 0 && is.null(dbTable$data)){
            
            dbTable$data <- structure.table(var.indicatorSelect, 
                                            i18n()$t('Distribution géographique'),
                                            gis.results, 
                                            " ", input$selected_language, as.numeric(vals$year[session$token]))
            
          }else{
            
            dbTable$data <- rbind(dbTable$data,
                                  structure.table(var.indicatorSelect, 
                                                  i18n()$t('Distribution géographique'),
                                                  gis.results,
                                                  " ", input$selected_language, as.numeric(vals$year[session$token]))
            )
            
          }
          
          # # Ploter l'information
          # output$plot5 <- renderPlot({
          # 
          #   # Afficher le plot
          #   maps.plot(label.input)
          # 
          # })
          
          # print(data.raster)
          # 
          # print(!is.null(data.raster))
          
          if (!is.null(data.raster) & as.numeric(vals$year[session$token]) == 2020) {
            
            # RsterLayers
            if (verif.gis == 0) {
              raster.table$raster.2016 <- data.raster[[1]]
              raster.table$raster.2018 <- data.raster[[2]]
              raster.table$raster.2021 <- data.raster[[3]]
              raster.table$raster.label <- data.raster[[4]]
              
              # Coucleur scale
              val.raster <-c(raster::values(raster.table$raster.2016), 
                             raster::values(raster.table$raster.2018), 
                             raster::values(raster.table$raster.2021))
            }else {
              raster.table$raster.2014 <- data.raster[[1]]
              raster.table$raster.2016 <- data.raster[[2]]
              raster.table$raster.2018 <- data.raster[[3]]
              raster.table$raster.2021 <- data.raster[[4]]
              raster.table$raster.label <- data.raster[[5]]
              
              # Coucleur scale
              val.raster <-c(raster::values(raster.table$raster.2014),
                             raster::values(raster.table$raster.2016), 
                             raster::values(raster.table$raster.2018), 
                             raster::values(raster.table$raster.2021))
            }
            
            # Paramètre de couleur
            colors.map <- terrain.colors(100)
            val.raster <- na.omit(val.raster) # Enlever les valeurs NA
            risk.bins <-c(min(val.raster) * 100, max(val.raster) * 100) # Valeur scale (MIN-MAX)
            
            #risk.bins <-c(10, 40, 60, 80, 100)
            # pal.raster <- colorBin(colors.map, bins=risk.bins, na.color = "transparent", alpha = FALSE,
            #                       reverse = TRUE)
            pal.raster <- colorNumeric(colors.map, risk.bins, na.color = "transparent", alpha = FALSE,
                                       reverse = TRUE)
            
            # Icon set
            leafIcons <- icons(
              iconUrl = ifelse(varHealthcare@data$LIB_INFRA == "CSB 1 Public",
                               "blue-plus.png",
                               "red-plus.png"
              ),
              iconWidth = 15, iconHeight = 15,
              iconAnchorX = 10, iconAnchorY = 10
            )
            
            # Affichage des informations sur la carte de dashboard
            output$mapgeo <- renderLeaflet({
              
              # Si le données gis 2014 est manquante
              if (verif.gis == 0) {
                
                leaflet(data = varHealthcare@data, options = leafletOptions(maxZoom = 15)) %>%
                  setView(lng = 47.70655, lat = -21.09222, zoom = 9) %>%
                  addTiles() %>% #addProviderTiles("Esri.WorldImagery", group = "Satellite") %>%
                  
                  addPolygons(data = varCommune, color = "purple", weight = 3, fill = F, group = "Commune")  %>%
                  addPolygons(data = varRoads, color = "red", weight = 4, group = i18n()$t("Route"))  %>%
                  
                  addCircleMarkers(lng = ~ as.data.frame(varVillages@coords)$coords.x1,
                                   lat = ~ as.data.frame(varVillages@coords)$coords.x2,
                                   color = "grey",
                                   radius = 5,
                                   stroke = FALSE,
                                   label = ~ varVillages@data$LIB_LOC,
                                   #fillOpacity = 0.5,
                                   group = "Village") %>%
                  
                  addMarkers(lng = ~ LONGITUDE,
                             lat = ~ LATITUDE,
                             icon = leafIcons,
                             label = ~ paste0(substr(varHealthcare@data$LIB_INFRA, 0,5), " : ", LIB_FKT),
                             group = i18n()$t("CSB 1 et 2")) %>%
                  
                  leafem::addMouseCoordinates() %>%
                  
                  addResetMapButton() %>%
                  
                  clearImages() %>%
                  
                  addRasterImage(raster.table$raster.2016 * 100,
                                 colors = pal.raster,
                                 opacity = 0.5,
                                 group = paste0(i18n()$t("Annee "),"2016","_ID",act.raster$raster.refresh),
                                 layerId = paste0(i18n()$t("Valeur pour l'indicateur "),"2016","_ID",act.raster$raster.refresh, " (%)") ) %>%
                  
                  addRasterImage(raster.table$raster.2018 * 100,
                                 colors = pal.raster,
                                 opacity = 0.5,
                                 group = paste0(i18n()$t("Annee "),"2018","_ID",act.raster$raster.refresh),
                                 layerId = paste0(i18n()$t("Valeur pour l'indicateur "),"2018","_ID",act.raster$raster.refresh, " (%)") ) %>%
                  
                  addRasterImage(raster.table$raster.2021 * 100,
                                 colors = pal.raster,
                                 opacity = 0.5,
                                 group = paste0(i18n()$t("Annee "),"2021","_ID",act.raster$raster.refresh),
                                 layerId = paste0(i18n()$t("Valeur pour l'indicateur "),"2021","_ID",act.raster$raster.refresh, " (%)") ) %>%
                  
                  leafem::addImageQuery(raster.table$raster.2016 * 100,
                                        type=c("mousemove", "click"),
                                        layerId = paste0(i18n()$t("Valeur pour l'indicateur "),"2016","_ID",act.raster$raster.refresh, " (%)"),
                                        prefix = "", digits=2,
                                        group = paste0(i18n()$t("Annee "),"2016","_ID",act.raster$raster.refresh)) %>%
                  
                  leafem::addImageQuery(raster.table$raster.2018 * 100,
                                        type=c("mousemove", "click"),
                                        layerId = paste0(i18n()$t("Valeur pour l'indicateur "),"2018","_ID",act.raster$raster.refresh, " (%)"),
                                        prefix = "", digits=2,
                                        group = paste0(i18n()$t("Annee "),"2018","_ID",act.raster$raster.refresh)) %>%
                  
                  leafem::addImageQuery(raster.table$raster.2021 * 100,
                                        type=c("mousemove", "click"),
                                        layerId = paste0(i18n()$t("Valeur pour l'indicateur "),"2021","_ID",act.raster$raster.refresh, " (%)"),
                                        prefix = "", digits=2,
                                        group = paste0(i18n()$t("Annee "),"2021","_ID",act.raster$raster.refresh)) %>%
                  
                  addLegend(position = c("bottomleft") ,
                            pal = pal.raster,
                            values = risk.bins,
                            title = raster.table$raster.label) %>%
                  
                  #addFullscreenControl() %>%
                  
                  hideGroup("Village") %>%
                  
                  addScaleBar(position = c("bottomright"))  %>%
                  
                  addLayersControl(baseGroups = c(paste0(i18n()$t("Annee "),"2016","_ID",act.raster$raster.refresh), paste0(i18n()$t("Annee "),"2018","_ID",act.raster$raster.refresh), paste0(i18n()$t("Annee "),"2021","_ID",act.raster$raster.refresh)),
                                   overlayGroups = c(i18n()$t("Route"), i18n()$t("CSB 1 et 2"), "Village"),
                                   options = layersControlOptions(collapsed = FALSE))
                
              } else {
                
                leaflet(data = varHealthcare@data, options = leafletOptions(maxZoom = 15)) %>%
                  setView(lng = 47.70655, lat = -21.09222, zoom = 9) %>%
                  addTiles() %>% #addProviderTiles("Esri.WorldImagery", group = "Satellite") %>%
                  
                  addPolygons(data = varCommune, color = "purple", weight = 3, fill = F, group = "Commune")  %>%
                  addPolygons(data = varRoads, color = "red", weight = 4, group = i18n()$t("Route"))  %>%
                  
                  addCircleMarkers(lng = ~ as.data.frame(varVillages@coords)$coords.x1,
                                   lat = ~ as.data.frame(varVillages@coords)$coords.x2,
                                   color = "grey",
                                   radius = 5,
                                   stroke = FALSE,
                                   label = ~ varVillages@data$LIB_LOC,
                                   #fillOpacity = 0.5,
                                   group = "Village") %>%
                  
                  addMarkers(lng = ~ LONGITUDE,
                             lat = ~ LATITUDE,
                             icon = leafIcons,
                             label = ~ paste0(substr(varHealthcare@data$LIB_INFRA, 0,5), " : ", LIB_FKT),
                             group = i18n()$t("CSB 1 et 2")) %>%
                  
                  leafem::addMouseCoordinates() %>%
                  
                  addResetMapButton() %>%
                  
                  clearImages() %>%
                  
                  addRasterImage(raster.table$raster.2014 * 100,
                                 colors = pal.raster,
                                 opacity = 0.5,
                                 group = paste0(i18n()$t("Annee "),"2014","_ID",act.raster$raster.refresh),
                                 layerId = paste0(i18n()$t("Valeur pour l'indicateur "),"2014","_ID",act.raster$raster.refresh, " (%)") ) %>%
                  
                  addRasterImage(raster.table$raster.2016 * 100,
                                 colors = pal.raster,
                                 opacity = 0.5,
                                 group = paste0(i18n()$t("Annee "),"2016","_ID",act.raster$raster.refresh),
                                 layerId = paste0(i18n()$t("Valeur pour l'indicateur "),"2016","_ID",act.raster$raster.refresh, " (%)") ) %>%
                  
                  addRasterImage(raster.table$raster.2018 * 100,
                                 colors = pal.raster,
                                 opacity = 0.5,
                                 group = paste0(i18n()$t("Annee "),"2018","_ID",act.raster$raster.refresh),
                                 layerId = paste0(i18n()$t("Valeur pour l'indicateur "),"2018","_ID",act.raster$raster.refresh, " (%)") ) %>%
                  
                  addRasterImage(raster.table$raster.2021 * 100,
                                 colors = pal.raster,
                                 opacity = 0.5,
                                 group = paste0(i18n()$t("Annee "),"2021","_ID",act.raster$raster.refresh),
                                 layerId = paste0(i18n()$t("Valeur pour l'indicateur "),"2021","_ID",act.raster$raster.refresh, " (%)") ) %>%
                  
                  leafem::addImageQuery(raster.table$raster.2014 * 100,
                                        type=c("mousemove", "click"),
                                        layerId = paste0(i18n()$t("Valeur pour l'indicateur "),"2014","_ID",act.raster$raster.refresh, " (%)"),
                                        prefix = "", digits=2,
                                        group = paste0(i18n()$t("Annee "),"2014","_ID",act.raster$raster.refresh)) %>%
                  
                  leafem::addImageQuery(raster.table$raster.2016 * 100,
                                        type=c("mousemove", "click"),
                                        layerId = paste0(i18n()$t("Valeur pour l'indicateur "),"2016","_ID",act.raster$raster.refresh, " (%)"),
                                        prefix = "", digits=2,
                                        group = paste0(i18n()$t("Annee "),"2016","_ID",act.raster$raster.refresh)) %>%
                  
                  leafem::addImageQuery(raster.table$raster.2018 * 100,
                                        type=c("mousemove", "click"),
                                        layerId = paste0(i18n()$t("Valeur pour l'indicateur "),"2018","_ID",act.raster$raster.refresh, " (%)"),
                                        prefix = "", digits=2,
                                        group = paste0(i18n()$t("Annee "),"2018","_ID",act.raster$raster.refresh)) %>%
                  
                  leafem::addImageQuery(raster.table$raster.2021 * 100,
                                        type=c("mousemove", "click"),
                                        layerId = paste0(i18n()$t("Valeur pour l'indicateur "),"2021","_ID",act.raster$raster.refresh, " (%)"),
                                        prefix = "", digits=2,
                                        group = paste0(i18n()$t("Annee "),"2021","_ID",act.raster$raster.refresh)) %>%
                  
                  addLegend(position = c("bottomleft") ,
                            pal = pal.raster,
                            values = risk.bins,
                            title = raster.table$raster.label) %>%
                  
                  #addFullscreenControl() %>%
                  
                  hideGroup("Village") %>%
                  
                  addScaleBar(position = c("bottomright"))  %>%
                  
                  addLayersControl(baseGroups = c(paste0(i18n()$t("Annee "),"2014","_ID",act.raster$raster.refresh), paste0(i18n()$t("Annee "),"2016","_ID",act.raster$raster.refresh), paste0(i18n()$t("Annee "),"2018","_ID",act.raster$raster.refresh), paste0(i18n()$t("Annee "),"2021","_ID",act.raster$raster.refresh)),
                                   overlayGroups = c(i18n()$t("Route"), i18n()$t("CSB 1 et 2"), "Village"),
                                   options = layersControlOptions(collapsed = FALSE))
              } # end if
              
            })
            
          } else if (!is.null(data.raster) & as.numeric(vals$year[session$token]) == 2018) {
            
            # RsterLayers
            raster.table$raster.2014 <- data.raster[[1]]
            raster.table$raster.2016 <- data.raster[[2]]
            raster.table$raster.2018 <- data.raster[[3]]
            raster.table$raster.label <- data.raster[[4]]
            
            # Paramètre de couleur
            colors.map <- terrain.colors(100)
            
            # Coucleur scale
            val.raster <-c(raster::values(raster.table$raster.2014),
                           raster::values(raster.table$raster.2016), 
                           raster::values(raster.table$raster.2018))
            val.raster <- na.omit(val.raster) # Enlever les valeurs NA
            risk.bins <-c(min(val.raster) * 100, max(val.raster) * 100) # Valeur scale (MIN-MAX)
            
            #risk.bins <-c(10, 40, 60, 80, 100)
            
            # pal.raster <- colorBin(colors.map, bins=risk.bins, na.color = "transparent", alpha = FALSE,
            #                       reverse = TRUE)
            
            
            pal.raster <- colorNumeric(colors.map, risk.bins, na.color = "transparent", alpha = FALSE,
                                       reverse = TRUE)
            
            # Icon set
            leafIcons <- icons(
              iconUrl = ifelse(varHealthcare@data$LIB_INFRA == "CSB 1 Public",
                               "blue-plus.png",
                               "red-plus.png"
              ),
              iconWidth = 15, iconHeight = 15,
              iconAnchorX = 10, iconAnchorY = 10
            )
            
            # Affichage des informations sur la carte de dashboard
            output$mapgeo <- renderLeaflet({
              
              leaflet(data = varHealthcare@data, options = leafletOptions(maxZoom = 15)) %>%
                setView(lng = 47.70655, lat = -21.09222, zoom = 9) %>%
                addTiles() %>% #addProviderTiles("Esri.WorldImagery", group = "Satellite") %>%
                
                addPolygons(data = varCommune, color = "purple", weight = 3, fill = F, group = "Commune")  %>%
                addPolygons(data = varRoads, color = "red", weight = 4, group = i18n()$t("Route"))  %>%
                
                addCircleMarkers(lng = ~ as.data.frame(varVillages@coords)$coords.x1,
                                 lat = ~ as.data.frame(varVillages@coords)$coords.x2,
                                 color = "grey",
                                 radius = 5,
                                 stroke = FALSE,
                                 label = ~ varVillages@data$LIB_LOC,
                                 #fillOpacity = 0.5,
                                 group = "Village") %>%
                
                addMarkers(lng = ~ LONGITUDE,
                           lat = ~ LATITUDE,
                           icon = leafIcons,
                           label = ~ paste0(substr(varHealthcare@data$LIB_INFRA, 0,5), " : ", LIB_FKT),
                           group = i18n()$t("CSB 1 et 2")) %>%
                
                leafem::addMouseCoordinates() %>%
                
                addResetMapButton() %>%
                
                clearImages() %>%
                
                addRasterImage(raster.table$raster.2014 * 100,
                               colors = pal.raster,
                               opacity = 0.5,
                               group = paste0(i18n()$t("Annee "),"2014","_ID",act.raster$raster.refresh),
                               layerId = paste0(i18n()$t("Valeur pour l'indicateur "),"2014","_ID",act.raster$raster.refresh, " (%)") ) %>%
                
                addRasterImage(raster.table$raster.2016 * 100,
                               colors = pal.raster,
                               opacity = 0.5,
                               group = paste0(i18n()$t("Annee "),"2016","_ID",act.raster$raster.refresh),
                               layerId = paste0(i18n()$t("Valeur pour l'indicateur "),"2016","_ID",act.raster$raster.refresh, " (%)") ) %>%
                
                addRasterImage(raster.table$raster.2018 * 100,
                               colors = pal.raster,
                               opacity = 0.5,
                               group = paste0(i18n()$t("Annee "),"2018","_ID",act.raster$raster.refresh),
                               layerId = paste0(i18n()$t("Valeur pour l'indicateur "),"2018","_ID",act.raster$raster.refresh, " (%)") ) %>%
                
                leafem::addImageQuery(raster.table$raster.2014 * 100,
                                      type=c("mousemove", "click"),
                                      layerId = paste0(i18n()$t("Valeur pour l'indicateur "),"2014","_ID",act.raster$raster.refresh, " (%)"),
                                      prefix = "", digits=2,
                                      group = paste0(i18n()$t("Annee "),"2014","_ID",act.raster$raster.refresh)) %>%
                
                leafem::addImageQuery(raster.table$raster.2016 * 100,
                                      type=c("mousemove", "click"),
                                      layerId = paste0(i18n()$t("Valeur pour l'indicateur "),"2016","_ID",act.raster$raster.refresh, " (%)"),
                                      prefix = "", digits=2,
                                      group = paste0(i18n()$t("Annee "),"2016","_ID",act.raster$raster.refresh)) %>%
                
                leafem::addImageQuery(raster.table$raster.2018 * 100,
                                      type=c("mousemove", "click"),
                                      layerId = paste0(i18n()$t("Valeur pour l'indicateur "),"2018","_ID",act.raster$raster.refresh, " (%)"),
                                      prefix = "", digits=2,
                                      group = paste0(i18n()$t("Annee "),"2018","_ID",act.raster$raster.refresh)) %>%
                
                addLegend(position = c("bottomleft") ,
                          pal = pal.raster,
                          values = risk.bins,
                          title = raster.table$raster.label) %>%
                
                #addFullscreenControl() %>%
                
                hideGroup("Village") %>%
                
                addScaleBar(position = c("bottomright"))  %>%
                
                addLayersControl(baseGroups = c(paste0(i18n()$t("Annee "),"2014","_ID",act.raster$raster.refresh), paste0(i18n()$t("Annee "),"2016","_ID",act.raster$raster.refresh), paste0(i18n()$t("Annee "),"2018","_ID",act.raster$raster.refresh)),
                                 overlayGroups = c(i18n()$t("Route"), i18n()$t("CSB 1 et 2"), "Village"),
                                 options = layersControlOptions(collapsed = FALSE))
              
            })
            
          }
          
        }else{
          
          output$uiMapsgeom <- renderUI({
            
            fluidRow(
              
              hr(),
              tags$div(class="text-center", 
                       h3(i18n()$t("L'indicateur choisi n'a pas suffisamment de données pour permettre la visualisation de sa distribution géographique. Veuillez choisir un autre indicateur"))
              ),
              hr()
              
            )
            
          })
        }
        
      }
      
      #print(nrow(dbTable$data) )
      
      # if (nrow(dbTable$data) == 0) {
      #   disable("bt_export_results_plot")
      # }else{
      #   enable("bt_export_results_plot")
      # }
      
      # Table d'information sur la table plot
      output$tablePlot <- DT::renderDataTable(
        
        DT::datatable( dbTable$data,
                       extensions = 'FixedColumns',
                       options = list(initComplete = JS(
                         "function(settings, json) {",
                         "$(this.api().table().header()).css({'background-color': '#49d', 'color': '#fff'});",
                         "}"),
                         language = fromJSON(i18n()$t("./data/other/French.json")),
                         searching = FALSE,
                         columnDefs = list(list(visible=FALSE, targets=c(0)),
                                           list(className = 'dt-center', width = '10px', targets = "_all")),
                         scrollX = TRUE,
                         fixedColumns = list(leftColumns = 3,
                                             rightColumns = 0)
                       )
        )
      )
      
    }
    
    # Aouter les données dans la table globale
    db_table_plot$dbPlot <- dbTable$data
    
  }else{
    
    # Affichage des graphes
    output$plotGraphe <- renderUI({ 
      
      NULL
      
    })
    
    # Afficher des tables sur les graphes précédents
    output$tableInfo <- renderUI({ 
      
      NULL
      
    })
    
  }
  
})

# Expoter les données du dataTable Plot
output$bt_export_results_plot = downloadHandler(
  
  # Renommer le données à télechrger selon le filtre
  filename <- function() {
    
    paste("bt_export_results_plot", "csv", sep=".")
    
  },
  
  # Recuperer les informations et nommer avec le nom précédent
  content = function(file) {
    s = input$tablePlot_rows_all
    write.csv(db_table_plot$dbPlot[s, , drop = FALSE], file)
  }
  
)
