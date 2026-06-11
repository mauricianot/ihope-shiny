
output$uiAboutIHope <- renderUI({
  fluidRow(
    div(class = "col-sm-12 col-md-12 col-lg-12",
        box(width = '100%',
          tags$p(HTML(i18n()$t("Le tableau de bord I-HOPE a été développé conjointement par <a href='https://pivotworks.org/' target='_blank'>PIVOT</a>, <a href='https://www.ird.fr/' target='_blank'>IRD</a>, <a href='https://hms.harvard.edu/' target='_blank'>HMS</a> et <a href='https://www.instat.mg/' target='_blank'>INSTAT</a> dans le cadre de l'étude de cohorte «<a href='https://academic.oup.com/ije/article/47/5/1394/5043125' target='_blank'><i>I-HOPE: Ifanadiana Health Outcomes and Prosperity longitudinal Evaluation</i></a>», qui vise à comprendre l'impact d'une intervention de renforcement du système de santé (RSS) mise en œuvre en partenariat entre le ministère de la Santé et PIVOT dans le district d'Ifanadiana. La cohorte se compose d'un échantillon représentatif du district de 1 600 ménages répartis dans 80 grappes géographiques, suivi tous les 2 ans. L'enquête est réalisée par l'Institut national de statistique de Madagascar. Les questionnaires et les estimations des indicateurs sont basés sur des méthodes des Enquête <a href='https://dhsprogram.com/' target='_blank'>Démographiques et de Santé</a>. Une explication plus détaillée de l'intervention, des méthodes et des résultats présentés dans ce tableau de bord est disponible dans l'article par <a href='https://gh.bmj.com/content/5/12/e003647' target='_blank'>Garchitorena et al. (2020)</a>."))),
          tags$p(HTML(i18n()$t('Pour chaque indicateur, plusieurs visualisations sont disponibles via le tableau de bord I-HOPE (voir ci-dessous). Pour chaque visualisation, un tableau avec les données correspondantes est disponible en téléchargement.'))),
          tags$ul(
            tags$li(HTML("<p>",i18n()$t("<b>Résultats pour le district d'Ifanadiana dans son ensemble, par zone d'intervention * et par commune.</b> C’est la moyenne pour chaque année en utilisant les informations de tous les répondants vivant dans les ménages de la zone correspondante. Nous incluons des intervalles de confiance à 95% pour montrer l'incertitude autour de ces estimations. Plus les données sont désagrégées, plus la taille de l'échantillon dont nous disposions pour estimer les résultats est petite, ce qui explique pourquoi les intervalles de confiance deviennent plus larges. Si l'intervention de RSS est efficace, les indicateurs s'améliorent (augmentation de la couverture, diminution des maladies) davantage dans la zone d'intervention que dans le reste du district d'Ifanadiana."), "</p>",
                         "<p>",
                         i18n()$t("<i>* Veuillez noter que la zone d'intervention a été défini comme les communes où les programmes de RSS sont mis en œuvre depuis 2014 (Ranomafana, Kelilalina, Ifanadiana et Tsaratanana). Les communes qui ont rejoint le bassin versant à partir de 2017 sont représentées comme hors de la zone d’intervention.</i>"),
                         "</p>")),
            tags$li(HTML("<p>", i18n()$t("<b>Inégalités économiques et géographiques.</b> Ceux-ci montrent des changements d'indicateurs pour différents groupes de la population. Pour évaluer les inégalités économiques, nous avons estimé la richesse des ménages en fonction de leurs biens et des conditions de logement, et nous les avons classés des plus pauvres aux plus riches. Pour évaluer les inégalités géographiques, nous avons estimé la distance des ménages au centre de santé le plus proche et nous les avons classés du plus éloigné au moins éloigné. Les inégalités sont illustrées par les tendances par groupe et le calcul des inégalités absolues et relatives. Le but d'une intervention de RSS est d'augmenter la couverture des soins globale tout en réduisant la différence entre les groupes les plus aisés et les plus défavorisés. Une réduction des inégalités économiques et géographiques dans le temps est donc souhaitable. Pour interpréter les changements dans les inégalités absolues et relatives, considérons l'exemple suivant dans la figure ci-dessous."), "</p>",
                         "<p>",
                         i18n()$t("Au départ (2014), le groupe le plus pauvre a une couverture de 10%, contre 30% pour le groupe le plus riche. En termes relatifs, cela signifie que la couverture dans le groupe le plus riche est 3 fois plus élevée que dans le groupe le plus pauvre. La différence absolue entre les deux groupes est de 20%. Si la couverture dans le groupe le plus riche est passée à 60% en 2018, cela signifie qu'elle a augmenté de 30%, mais cela signifie aussi qu'elle a doublé par rapport à 2014. Pour maintenir le même niveau d'inégalités relatives qu'en 2014, la couverture dans le groupe le plus pauvre devrait doubler (de 10 à 20%). Pour maintenir le même niveau d'inégalités absolues qu'en 2014, il faudrait qu'elle augmente d'autant que pour le groupe le plus riche, soit 30% (de 10 à 40%). Afin de réduire les inégalités, les augmentations dans le groupe le plus pauvre devraient être plus importantes que celles décrites ci-dessus."),
                         "</p>",
                         "<p>",
                         i18n()$t("<i>Plus d’informations sur l'estimation et l'interprétation des inégalités dans la couverture des soins sont disponibles dans un article dédié de <a href='https://journals.plos.org/plosmedicine/article?id=10.1371/journal.pmed.1001390' target='_blank'>Barros et Vitora (2013)</a>.</i>"),
                         "</p>")),
            tags$li(HTML("<p>", i18n()$t("<b>Distribution géographique.</b> Ceci montre une carte interactive du district d'Ifanadiana avec la distribution spatiale de chaque indicateur. Nous avons utilisé les valeurs moyennes des 80 grappes géographiques (20 ménages par grappe) et interpolé les valeurs pour faciliter la visualisation des tendances spatiales (voir exemple dessous). Les indicateurs avec très peu d'observations (moins de 300) ne sont pas présentés en raison de la forte incertitude qui leur est associée."),
                         "</p>"))
          ),
          fluidRow(
            
            p(class = 'text-center',
              column(width = 6, HTML(i18n()$t("<img src='./Inequality-explanation-fr.jpeg' width='100%' title= 'Explication des inégalités' height='auto'/>")) ),
              column(width = 6, HTML(i18n()$t("<img src='./Map-explanation_modified-fr.jpeg' width='100%' title= 'Explication de la carte' height='auto'/>")) )
              
            )
            
          ),
          hr(),
          fluidRow(
            
            p(class = 'text-center',
              tags$img(src = "logoPivot.png", width = "90px", height = "90px"),
              tags$img(src = "logoIRD.png", width = "320px", 
                       height = "90px", style="margin: 20px;"),
              tags$img(src = "logoHarvard.svg", width = "320px", 
                       height = "90px", style="padding: 5px;"),
              tags$img(src = "logoINSTAT.png")
            )
          ),
          hr(),
          tags$footer(i18n()$t("Développé par"), 
                      tags$a(href = "https://www.linkedin.com/in/andres-garchitorena-12907715/", 
                             "Andres GARCHITORENA", 
                             target="_blank"), 
                      i18n()$t(" et "), 
                      tags$a(href = "https://www.linkedin.com/in/mauricianot/", 
                             "Mauricianot RANDRIAMIHAJA", 
                             target="_blank"), 
                      class = "text-center"
          )
          
        )
    )
  )
})