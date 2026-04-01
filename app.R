# ====================The University Analyzer==================================
# -----------------------------------------------------------------------------
# This application takes data I've sourced, cleaned, and hosted from the IPEDS 
# data system maintained by the National Center for Education Statistics, a branch
# of the Department of Education. It's purpose is to consolidate in an easy to
# access manner crucial information about every school in their files (which
# should be just about every school in the nation) and display this information
# in a reactive manner upon request. All of the data used in this application are
# from the 2022-23 school year. For further information on variables, please see
# the data dictionary on the IPEDS website. If there are questions about how I
# renamed the variables, please see the accompanying .r file I used to clean the
# data before hosting it. For any further questions, you may contact:
# luke.r.petrus@outlook.com
# Cheers,
# Luke Petrus

# Load packages
library(tidyverse)
library(shiny)
library(bslib)
library(leaflet)
library(shinydashboard)
library(DT)

setwd("C:/Users/Luke/OneDrive/Documents/School/Fall_2025/STAT 408 - Graphing/Project")

#Import my data (should be open access)
cleaned_school_data <- read_csv("https://docs.google.com/spreadsheets/d/e/2PACX-1vSulPryVs7nMaUOJIlQ_zeRU58f3fxBszrKNrLN7MYHPm3IR-Vdr0kmz88zZHriviQuvQIMvRXnViFt/pub?output=csv") 

# Generate a list of states
states_list <- cleaned_school_data |> 
  select(State) |> 
  unique() |> 
  arrange(State) |> 
  pull()


# ====User Side================================================================


ui <- dashboardPage(skin = "black",
                    
# The Header:
  dashboardHeader(title = "Exploring American Universities, 2022-23", titleWidth = 450),

# The Sidebar
  dashboardSidebar(
    sidebarMenu(
      menuItem("Welcome", tabName = "welcome", icon = icon("door-open")),
      menuItem("National Stats", tabName = "nation", icon = icon("earth-americas")),
      menuItem("State Stats", tabName = "by_state", icon = icon("building-columns")),
      menuItem("School Stats", tabName = "by_school", icon = icon("graduation-cap")),
      menuItem("Findings", tabName = "findings", icon = icon("magnifying-glass"))
      )
    ),

# The Body
  dashboardBody(
    tabItems(
      
# Welcome Page
      tabItem(tabName = "welcome",
              uiOutput("welcome")),
      

# Nation Page
      tabItem(tabName = "nation",
              fluidRow(box(checkboxGroupInput("checkbox1", "Sector", 
                                              c("Public" = "pub",
                                                "Private - Non-profit" = "npriv",
                                                "Private - For-profit" = "fpriv"),
                                              selected = c("pub", "npriv", "fpriv")),
                           width = 2),
                       box(checkboxGroupInput("checkbox2", "Remote", 
                                              c("Remote" = "rem",
                                                "Not Remote" = "nrem"),
                                              selected = c("rem", "nrem")),
                           width = 2),
                       valueBoxOutput("nation_value1", width = 3),
                       valueBoxOutput("nation_value2", width = 2),
                       valueBoxOutput("nation_value3", width = 3)),
              fluidRow(box(leafletOutput("map2"), width = 12)),
              fluidRow(box(plotOutput("nation1")),
                       box(plotOutput("nation2")))),

# State Page
      tabItem(tabName = "by_state",
              fluidRow(
                box(width = 12,
                    selectizeInput(
                      "select2",
                      label = "Choose Your State(s)",
                      selected = "Alabama",
                      multiple = T,
                      choices = as.vector(states_list)),
                    leafletOutput("map3"))),
              fluidRow(
                box(plotOutput("state1", width = "100%")),
                box(plotOutput("state2", width = "100%")))),

# School Page
      tabItem(tabName = "by_school",
              fluidRow(
                box(width = 8,
                  selectizeInput(
                    "select3",
                    label = "Choose a State",
                    selected = "Alabama",
                    multiple = F,
                    choices = as.vector(states_list)),
                    uiOutput("school_selector"),
                    leafletOutput("map4")),
                valueBoxOutput("school_site1"),
                valueBoxOutput("school_site2"),
                valueBoxOutput("school_setting"),
                valueBoxOutput("school_value4")),
              fluidRow(box(width = 4, plotOutput("school1")),
                       box(width = 4, plotOutput("school2")),
                       box(width = 4, plotOutput("school3"))),
              fluidRow(valueBoxOutput("school_value1"),
                       valueBoxOutput("school_value3"),
                       valueBoxOutput("school_value2"))
              ),

# Findings Page
      tabItem(tabName = "findings",
        fluidRow(box(uiOutput("findings"), width = 12)),
        fluidRow(box(uiOutput("citations"), width = 12))
      )
)))


# ====Server Side==============================================================
  

server <- function(input, output) ({

  
# ----Welcome Page-------------------------------------------------------------  
  
  
# HTML Welcome Content   
  output$welcome <- renderUI(HTML(
  "<!DOCTYPE html>
  <html>
  <h1>Welcome to the University Analyzer.</h1><br>
  <p>A university education is one of the largest investments many young Americans
     will ever make. Understandably, it is important to these young people to
     get the best deal they can. To that end, the purpose of this site is to help
     people understand the differences between universities nationwide. The 
     following pages show a variety of maps, plots, and graphs that attempt to 
     give a summary sense for what is normal and put the performance of any given
     university into context. The goal of this project was to create an easy-to-use
     reference for people looking for quick information about any university. 
  </p>
  <p>
     The data for this project was sourced from the Integrated Postsecondary Education
     Data System maintained by the National Center for Education Statistics, a
     subsidiary of the Department of Education. They collect the data by survey each year
     from each institution they have on file. Not all universities report all things,
     so in many instances there are fields that some universities have left blank.
     In many cases, these are the for-profit schools, which include esthetician
     schools, barber schools, massage therapy schools and the like. In general, 
     the larger and more public a university, the more likely they are to have 
     reported all things. In general, I have stuck to analyzing the most commonly 
     reported variables to minimizedistortion due to this cause.
  </p>
  <h3>Questions:</h3>
  <ul>
    <li>What differences can be seen between public and private education?</li>
    <li>How do remote schools compare to traditional universities?</li>
    <li>How do states compare within the nation?</li>
    <li>What role does For Profit education play in America?</li>
    <li>Where does <i>your</i> favorite school fall on the distribution?</li>
  </ul>
  </html>"))

  
# ----State Stats Page---------------------------------------------------------  
    
  
# Map
  output$map3 <- renderLeaflet({
    tailored_data3 <- cleaned_school_data |> 
      filter(State %in% input$select2) |> 
      leaflet() |> 
      addProviderTiles(providers$CartoDB.Positron) |> 
      addCircleMarkers(lng = ~Long,
                       lat = ~Lat,
                       radius = ~TotalUndergradsFA/500,
                       label = ~paste(InstName, TotalUndergradsFA, sep = ": "),
                       opacity = 0.0,
                       color = "grey",
                       fillOpacity = 0.25,
                       fillColor = ~ifelse(Sector == "Public, 4-year or above" | 
                                           Sector == "Public, 2-year", 
                                           "blue", "orange")) |> 
      mapOptions(zoomToLimits = "always") |> 
      addLegend(colors = c("blue", "orange"), labels = c("Public", "Private"))
  })
    
# Net Prices Dot Plot
  output$state1 <- renderPlot({
    cleaned_school_data |> 
      filter(State %in% input$select2) |> 
      ggplot() +
        geom_dotplot(aes(x = InStateOffCampPrice, fill = Sector), binpositions = "all", 
                     stackgroups = T) +
        labs(
          title = "Average Net Price After Grants & Aid",
          subtitle = "2022-23",
          x = "Avg. Net Price (USD)",
          y = "Count"
        ) +
        facet_wrap(~State, scales = "free") +
        theme(title = element_text(face = "bold"),
              axis.text.y = element_blank())
  })

# School Sector Bar Plot 
  output$state2 <- renderPlot({
    cleaned_school_data |> 
      filter(State %in% input$select2) |> 
      ggplot() +
        geom_bar(aes(x = Sector, fill = Sector)) +
      labs(
        title = "Universities by Sector",
        subtitle = "2022-23",
        x = "Sector",
        y = "Count"
      ) +
      facet_wrap(~State) +
      theme(title = element_text(face = "bold"),
            axis.text.x = element_text(angle = 315, vjust = 0.5, hjust = 0),
            legend.position = "none",
            plot.margin = margin(10, 50, 10, 50))
  })
  
  
# ----National Stats Page------------------------------------------------------  
  

# I/O Public/Private Checkbox
  nat_school_data <- reactive({
    req(input$checkbox1)
    cleaned_school_data |>
      filter(Sector %in% switch(paste(input$checkbox1, collapse = " "),
        "pub" = c("Public, 4-year or above",
                  "Public, 2-year",
                  "Public, less-than 2-year"),
        "npriv" = c("Private not-for-profit, 4-year or above",
                   "Private not-for-profit, 2-year",
                   "Private not-for-profit, less-than 2-year"),
        "fpriv" = c("Private for-profit, 4-year or above",
                    "Private for-profit, less-than 2-year",
                    "Private for-profit, 2-year"),
        "pub npriv" = c("Public, 4-year or above",
                        "Public, 2-year",
                        "Public, less-than 2-year",
                        "Private not-for-profit, 4-year or above",
                        "Private not-for-profit, 2-year",
                        "Private not-for-profit, less-than 2-year"),
        "pub fpriv" = c("Public, 4-year or above",
                        "Public, 2-year",
                        "Public, less-than 2-year",
                        "Private for-profit, 4-year or above",
                        "Private for-profit, less-than 2-year",
                        "Private for-profit, 2-year"),
        "npriv fpriv" = c("Private not-for-profit, 4-year or above",
                           "Private not-for-profit, 2-year",
                           "Private not-for-profit, less-than 2-year",
                           "Private for-profit, 4-year or above",
                           "Private for-profit, less-than 2-year",
                           "Private for-profit, 2-year"),
        "pub npriv fpriv" = c("Public, 4-year or above",
                       "Public, 2-year",
                       "Public, less-than 2-year",
                       "Private not-for-profit, 4-year or above",
                       "Private for-profit, 4-year or above",
                       "Private for-profit, less-than 2-year",
                       "Private for-profit, 2-year",
                       "Private not-for-profit, 2-year",
                       "Private not-for-profit, less-than 2-year"))) |> 
      filter(IsRemote %in% switch(paste(input$checkbox2, collapse = " "),
                                  "rem" = "Yes",
                                  "nrem" = c("No", "Not Aplicable", NA, "Not Reported"),
                                  "rem nrem" = c("Yes", "No", "Not Aplicable", NA, "Not Reported")))
    })

# Map
  output$map2 <- renderLeaflet({
    leaflet(nat_school_data()) |> 
      addProviderTiles(providers$CartoDB.Positron) |> 
      setView(-103, 41, zoom = 4) |> 
      addCircleMarkers(lng = ~Long,
                       lat = ~Lat,
                       radius = ~TotalUndergradsFA/3000,
                       label = ~paste(InstName, TotalUndergradsFA, sep = ": "),
                       opacity = 0.0,
                       color = "grey",
                       fillOpacity = 0.25,
                       fillColor = ~ifelse(Sector == "Public, 4-year or above" | 
                                           Sector == "Public, 2-year", 
                                           "blue", "orange")
      ) |> 
      addLegend(colors = c("blue", "orange"), labels = c("Public", "Private"))
  })  
   
# Avg Net Price Histogram
  output$nation1 <- renderPlot({
      ggplot(nat_school_data()) +
        geom_histogram(aes(x = InStateOffCampPrice), bins = 75) +
        labs(
          title = "Average Net Price after Grant & Scholarship Aid",
          x = "Price (USD)",
          y = "Count"
        ) +
        theme(title = element_text(face = "bold"))
  })

# School Sector Bar Plot    
  output$nation2 <- renderPlot({
    ggplot(nat_school_data()) +
      geom_bar(aes(x = Sector, fill = Sector)) +
      labs(
        title = "Universities by Sector in the United States",
        subtitle = "2022-23",
        x = "Sector",
        y = "Count"
      ) +
    theme(title = element_text(face = "bold"),
          axis.text.x = element_text(angle = 315, vjust = 0.5, hjust = 0))
  })

# Average Tuition Value
  output$nation_value1 <- renderValueBox({
    nat_ANP <- round(mean(nat_school_data()$InStateOffCampPrice, na.rm = T), 2)
    valueBox(paste("$", nat_ANP, sep = " "), "Mean Average Net Price", 
             icon = icon("tag"), color = "aqua")
  })
  
# Total # of Schools
  output$nation_value2 <- renderValueBox({
    total_schools <- nrow(nat_school_data())
    valueBox(total_schools, "Total # of Schools", icon = icon("angles-up"), color = "aqua")
  })
  
# Total # of Students
  output$nation_value3 <- renderValueBox({
    total_students <- sum(nat_school_data()$TotalUndergradsFA, na.rm = T)
    valueBox(total_students, "Total # of Students", icon = icon("user-graduate"), color = "aqua")
  })

  
# ----School Stats Page--------------------------------------------------------  
  
  
# I/O chain for selecting a school
  output$school_selector <- renderUI({
    inst_list1 <- cleaned_school_data |> 
      filter(State == input$select3) |> 
      select(InstName) |> 
      arrange(InstName) |> 
      pull()
    selectizeInput("select4",
                   label = "Choose a School",
                   multiple = F,
                   choices = inst_list1)
  })

# Map
  output$map4 <- renderLeaflet({
    tailored_data4 <-cleaned_school_data |>
      filter(InstName == input$select4)
      leaflet(tailored_data4) |>
      setView(lng = tailored_data4$Long,
              lat = tailored_data4$Lat,
              zoom = 7) |> 
      addProviderTiles(providers$CartoDB.Positron) |>
      addMarkers(lng = ~Long,
                 lat = ~Lat,
                 label = ~InstName)
  })
    
# Avg Net Price Histogram w/ School Indicator
  output$school1 <- renderPlot({
    inst1 <- cleaned_school_data |>
      filter(InstName == input$select4) |>
      select(InStateOffCampPrice) |>
      pull()
    ggplot(cleaned_school_data) +
      geom_density(aes(x = InStateOffCampPrice), alpha = 0.3) +
      labs(
        title = "Average Net Price after Grant & Scholarship Aid",
        x = "Price (USD)",
        y = "Count"
      ) +
      geom_vline(color = "orange", linewidth = 1, xintercept = as.integer(inst1),
                 alpha = 0.75) +
      theme(title = element_text(face = "bold"))
  })
 
# 50th Pct Reading SAT Histogram w/ School Indicator
  output$school2 <- renderPlot({
    inst2 <- cleaned_school_data |> 
      filter(InstName == input$select4) |> 
      select(ReadSAT50Pct) |> 
      pull()
    ggplot(cleaned_school_data) +
      geom_density(aes(x = ReadSAT50Pct), alpha = 0.3) +
      labs(
        title = "50th Percentile Reading SAT Score",
        x = "SAT Score",
        y = "Count"
      ) +
      geom_vline(color = "orange", linewidth = 1, xintercept = inst2, 
                 alpha = 0.75) +
      theme(title = element_text(face = "bold"))
  })

# 50th Pct Reading SAT Histogram w/ School Indicator 
  output$school3 <- renderPlot({
    inst3 <- cleaned_school_data |> 
      filter(InstName == input$select4) |> 
      select(MathSAT50Pct) |> 
      pull()
    ggplot(cleaned_school_data) +
      geom_density(aes(x = MathSAT50Pct), alpha = 0.3) +
      labs(
        title = "50th Percentile Math SAT Score",
        x = "SAT Score",
        y = "Count"
      ) +
      geom_vline(color = "orange", linewidth = 1, xintercept = inst3, 
                 alpha = 0.75) +
      theme(title = element_text(face = "bold"))
  })

# Average Net Price Value  
  output$school_value1 <- renderValueBox({
    inst_ANP <- cleaned_school_data |> 
      filter(InstName == input$select4) |> 
      select(InStateOffCampPrice) |> 
      pull()
    valueBox(paste("$", inst_ANP, sep = " "), "Average Net Price", 
             icon = icon("tag"), color = "aqua")
  })
 
# 50th Pct Math SAT Value
  output$school_value2 <- renderValueBox({
    inst_MathSAT <- cleaned_school_data |> 
      filter(InstName == input$select4) |> 
      select(MathSAT50Pct) |> 
      pull()
    valueBox(inst_MathSAT, "50th Percentile Math SAT", 
             icon = icon("calculator"), color = "aqua")
  })
  
# 50th Pct Read SAT Value
  output$school_value3 <- renderValueBox({
    inst_ReadSAT <- cleaned_school_data |> 
      filter(InstName == input$select4) |> 
      select(ReadSAT50Pct) |> 
      pull()
    valueBox(inst_ReadSAT, "50th Percentile Reading SAT",
             icon = icon("book"), color = "aqua")
  })
  
# Total Undergrads Value
  output$school_value4 <- renderValueBox({
    inst_enrolled <- cleaned_school_data |> 
      filter(InstName == input$select4) |> 
      select(TotalUndergradsFA) |> 
      pull()
    valueBox(inst_enrolled, "# of Undergraduates in 2022-23", 
             icon = icon("people-group"), color = "aqua")
  })

# School Website Value
  output$school_site1 <- renderValueBox({
    school_site1a <- cleaned_school_data |> 
      filter(InstName == input$select4) |> 
      select(Website) |> 
      pull()
    school_site1a <- ifelse(str_detect(school_site1a, "https://"), 
                            school_site1a, 
                            paste("https://", school_site1a, sep = ""))
    school_name <- cleaned_school_data |> 
      filter(InstName == input$select4) |> 
      select(InstName) |> 
      pull()
    valueBox(HTML(paste("<a href = ", school_site1a, ">", "Website", "</>", 
                        sep = " ")), 
             school_name, 
             icon = icon("link"), 
             color = "orange")
  })
  
# Tuition Calculator Website Value
  output$school_site2 <- renderValueBox({
    school_site2a <- cleaned_school_data |> 
      filter(InstName == input$select4) |> 
      select(NetPriceCalc) |> 
      pull()
    school_site2a <- ifelse(str_detect(school_site2a, "https://"), 
                            school_site2a, 
                            paste("https://", school_site2a, sep = ""))
    school_name <- cleaned_school_data |> 
      filter(InstName == input$select4) |> 
      select(InstName) |> 
      pull()
    valueBox(HTML(paste("<a href = ", school_site2a, ">", "Net Price Calculator", 
                        "</>", sep = " ")), 
             school_name, 
             icon = icon("link"), 
             color = "orange")
  })
  
# School Setting Value
  output$school_setting <- renderValueBox({
    school_setting1 <- cleaned_school_data |> 
      filter(InstName == input$select4) |> 
      select(Setting) |> 
      pull()
    valueBox(school_setting1, "School Setting", icon = icon("location-crosshairs"))
  })
  
  
# ----Findings Page------------------------------------------------------------  
  
    
# HTML Findings Content   
  output$findings <- renderUI({HTML(
    "<!DOCTYPE html>
     <html>
     <h1>Findings</h1><br>
     <h3>Public vs Private</h3>
     <p>The first clear finding is the price difference between public and private
        universities. Not exactly unexpected, but insightful nonetheless to be
        able to see the $20,000 difference between the sectors. Moreover,
        it is clear that there are many more private universities, especially
        less than 2-year for-profit institutions, than there are public institutions
        of any kind.</p>
     <h3>Remote Education</h3>
     <p>Another interesting point raised by this data pertains to remote universities.
        These institutions stand out on the map for the size of their student bodies,
        especially since they are largely private. This raises questions about the
        efficacy of those programs. It would be very interesting to add another 
        tab looking at the outcomes of students from high-enrollment remote 
        universities as compared to outcomes from traditional universities.</p>
     <h3>State Comparisons</h3>
     <p>California is the immediately noticeable outlier in the upper direction 
        when comparing states with eachother. Cali just simply has an enormous number
        of schools and students. This is at least partially explained by the very
        large population there. It would be interesting to see how California's 
        student to non-student ratio would look in comparison to other states, but
        is beyond my present scope. Beyond this, many other states are interesting,
        and it is fascinating to see how the sector distributions match up across
        the states.</p>
     <h3>For-Profit Education</h3>
     <p>What is clearly shown by these charts is the sizeable activity in the
        for-profit school sector. While public institutions remain the overwhelming
        workhorses of American education, a large number of American students 
        are enrolled at these for-profit institutions receiving instruction in trades, beauty, 
        massage, and many other useful skills. It is imoportant not to forget these 
        students when having discussions about education in America and these graphics 
        help to render them visible.</p>
     </html>"
  )})
  
# Citations
  output$citations <- renderUI({HTML(
    "<!DOCTYPE html>
     <html>
     <h1>Citations</h1>
     <h3>Data</h3>
     <li>IPEDS, Department of Education
         <ul><li>Data available <a href = https://docs.google.com/spreadsheets/d/e/2PACX-1vSulPryVs7nMaUOJIlQ_zeRU58f3fxBszrKNrLN7MYHPm3IR-Vdr0kmz88zZHriviQuvQIMvRXnViFt/pub?output=csv>here</a>.</li></ul></li>
     <h3>R Packages</h3>
     <li>R Core Team (2025). <i>R: A Language and Environment for
         Statistical Computing</i>. R Foundation for Statistical
         Computing, Vienna, Austria. <a>https://www.R-project.org</a>. </li>
     <li>Wickham H, Averick M, Bryan J, Chang W, McGowan LD,
         François R, Grolemund G, Hayes A, Henry L, Hester J, Kuhn
         M, Pedersen TL, Miller E, Bache SM, Müller K, Ooms J,
         Robinson D, Seidel DP, Spinu V, Takahashi K, Vaughan D,
         Wilke C, Woo K, Yutani H (2019). “Welcome to the
         tidyverse.” <i>Journal of Open Source Software</i>, *4*(43),
         1686.
         <a>https://doi.org/10.21105/joss.01686</a>. </li>
     <li>Chang W, Cheng J, Allaire J, Sievert C, Schloerke B, Xie
         Y, Allen J, McPherson J, Dipert A, Borges B (2025).
         <i>shiny: Web Application Framework for R</i>.
         <a>https://doi.org/10.32614/CRAN.package.shiny</a>, R package
         version 1.11.1,
         <a>https://CRAN.R-project.org/package=shiny</a>. </li>
     <li>Sievert C, Cheng J, Aden-Buie G (2025). <i>bslib: Custom
         'Bootstrap' 'Sass' Themes for 'shiny' and 'rmarkdown'</i>.
         <a>https://doi.org/10.32614/CRAN.package.bslib</a>, R package
         version 0.9.0, <a>https://CRAN.R-project.org/package=bslib</a>. </li>
     <li>Cheng J, Schloerke B, Karambelkar B, Xie Y, Aden-Buie G
         (2025). <i>leaflet: Create Interactive Web Maps with the
         JavaScript 'Leaflet' Library</i>.
         <a>https://doi.org/10.32614/CRAN.package.leaflet</a>, R package
         version 2.2.3,
         <a>https://CRAN.R-project.org/package=leaflet</a>. </li>
     <li>Chang W, Borges Ribeiro B (2025). <i>shinydashboard: Create
         Dashboards with 'Shiny'</i>.
         <a>https://doi.org/10.32614/CRAN.package.shinydashboard</a>, R
         package version 0.7.3,
         <a>https://CRAN.R-project.org/package=shinydashboard</a>. </li>
     <li>Xie Y, Cheng J, Tan X, Aden-Buie G (2025). <i>DT: A Wrapper
         of the JavaScript Library 'DataTables'</i>.
         <a>https://doi.org/10.32614/CRAN.package.DT</a>, R package
         version 0.34.0, <a>https://CRAN.R-project.org/package=DT</a>. </li>
     <h3>Other Sources</h3>
     <li>I used chatGPT (or more accurately, Copilot) no more than twice to look
         up the cause of errors that were stumping me. 0% of this code is AI 
         generated.</li>
     <li>HTML Element Reference. <a>https://www.w3schools.com/TAGs/</a> </li>
     <li>FontAwesome Icons. <a>https://fontawesome.com/search?ic=free-collection</a> </li>
     <li>Wickham H,Çetinkaya-Rundel M, Grolemund G. <i>R for Data Science (2e)</i>. O'reilly.</li>
     </html>"
  )})
})


# =============================================================================
