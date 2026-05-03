# Trust in Institutions vs. Perceptions of Corruption: A Global Analysis
# Data set: World Values Survey Wave 7 (2017-2021)
# Research Question:
# How does confidence in law enforcement, military, political and public
# institutions relate to people's opinion about corruption across different countries?
# Hypothesis:
# People who have higher confidence in law enforcement, military, political
# and public institutions are more likely to believe that corruption is lower
# in their country.
# The 8 institutions we are using from WVS Wave 7: police, civil services, armed forces, 
# parliament, political parties, elections, the courts, the government

# loading libraries and dataset

library(shiny) 
library(bslib)
library(tidyverse)
library(rio)
library(plotly)
library(sf)
library(rnaturalearth)
library(rnaturalearthdata)

dataset <- import("WVS_Cross-National_Wave_7_Rdata_v6_0.rdata") 

# cleaning, sorting, and setting up data for our research

# keeping only the variables we need (our 8 institutions)
wvsdata <- dataset %>%
  select(
    country  = B_COUNTRY_ALPHA, regionWB = regionWB,
    armedforces = Q65, police = Q69, courts = Q70,
    government = Q71, polparties = Q72,parliament = Q73,
    civilservice = Q74, elections = Q76,
    # Corruption opinion (Q112: 1=no corruption, 10=abundant)
    corruptionopinion = Q112,
    
    # Corruption in specific groups (Q113-Q117: 1=none, 4=all)
    # although not part of our 8 institutions, it will be used later for plot 6
    
    corruptstate = Q113, corruptbusiness = Q114,
    corruptlocal = Q115, corruptcivil = Q116,
    corruptmedia = Q117)

# replacing negative codes (missing values) with NA
indexed_data <- wvsdata %>%
  mutate(
    armedforces = if_else(armedforces < 0, NA, armedforces),
    police = if_else(police < 0, NA, police),
    courts = if_else(courts < 0, NA, courts),
    government = if_else(government < 0, NA, government),
    polparties = if_else(polparties < 0, NA, polparties),
    parliament = if_else(parliament < 0, NA, parliament),
    civilservice = if_else(civilservice < 0, NA, civilservice),
    elections = if_else(elections < 0, NA, elections),
    corruptionopinion = if_else(corruptionopinion < 0, NA, corruptionopinion),
    corruptstate = if_else(corruptstate < 0, NA, corruptstate),
    corruptbusiness = if_else(corruptbusiness < 0, NA, corruptbusiness),
    corruptlocal  = if_else(corruptlocal < 0, NA, corruptlocal),
    corruptcivil = if_else(corruptcivil < 0, NA, corruptcivil),
    corruptmedia  = if_else(corruptmedia < 0, NA, corruptmedia))

# flipping the numbers for confidence scale: original 1=great deal, 4=none -> 
# new 4=great deal, 1=none because it's easier to understand
indexed_data <- indexed_data %>%
  mutate(
    armedforces  = 5 - armedforces,
    police = 5 - police,
    courts  = 5 - courts,
    government = 5 - government,
    polparties = 5 - polparties,
    parliament  = 5 - parliament,
    civilservice = 5 - civilservice,
    elections  = 5 - elections)

# creating the overall confidence index across all 8 institutions
indexed_data <- indexed_data %>%
  mutate(
    confidenceindex = (armedforces + police + courts + government +
                         polparties + parliament + civilservice +
                         elections) / 8)

# the WVS data codebook variables pdf shows that regionWB is a contextual variable
# used for world regions (pg. 214, Geographic region (7 groups) [World Bank, 2019]). 
# These are the 7 regions: https://ourworldindata.org/grapher/world-regions-according-to-the-world-bank
# We now know the regions but not the number associated it with it that will help us code

# so we ran a separate code to check what number from 1-7 was for each region. 
# library(tidyverse)
# library(rio)
# wvsdata <- import("/Users/ananyabhatia/Desktop/academia/CURRENT COURSES/SDA 100/SDA 100 Data/World Values Survey/WVS_Cross-National_Wave_7_Rdata_v6_0.rdata")
# regions <- wvsdata %>%
# count(regionWB, B_COUNTRY_ALPHA)
# View(regions)

# this showed us the countries and what region no. they were grouped in and we compared this
# with the region names on the website and it matched

# for example #3 has to be for North America because it includes only Canada and USA
# another example: India, Pakistan, Bangladesh, Maldives are #2 which has to be South Asia

# We did not want too many options as it might look crowded, so we decided to further group 
# them into 5 categories from the 7 categories. 

indexed_data <- indexed_data %>% 
  mutate(region = case_when(
    regionWB == 1 ~ "Sub-Saharan Africa", 
    regionWB == 2 ~ "Asia-Pacific",    # includes south asia
    regionWB == 3 ~ "Americas",        # includes north america
    regionWB == 4 ~ "MENA",            # middle east & north africa
    regionWB == 5 ~ "Americas",         # includes latin america/caribbean regions
    regionWB == 6 ~ "Europe & Central Asia", 
    regionWB == 7 ~ "Asia-Pacific",    # includes east asia & pacific
    TRUE ~ "Other" ))                # handles any missing or undefined codes

# we grouped south asia (2) and east asia & pacific (7) into one category "Asia-Pacific"
# we grouped north america (3) and latin america/caribbean regions (5) into one category "Americas"

# keeping respondents who answered all key questions
clean_data <- indexed_data %>%
  filter(!is.na(confidenceindex), !is.na(corruptionopinion),!is.na(region)) 

# calculating averages for trust in institutions and corruption opinion
# for maps and scatter plot
countries <- clean_data %>%
  group_by(country, region) %>%
  summarise(avgconfidence = mean(confidenceindex, na.rm = TRUE),
            avgcorruption = mean(corruptionopinion, na.rm = TRUE),
            avgcorruptstate = mean(corruptstate, na.rm = TRUE),
            avgcorruptbusiness = mean(corruptbusiness, na.rm = TRUE),
            avgcorruptlocal = mean(corruptlocal, na.rm = TRUE),
            avgcorruptcivil = mean(corruptcivil, na.rm = TRUE),
            avgcorruptmedia = mean(corruptmedia, na.rm = TRUE),
            n = n(),
            .groups = "drop")

# will use to show maps in plot 3 and 4
world_sf <- ne_countries(scale = "medium", returnclass = "sf")

# these are the different colours we used for each region across all plots
region_colours <- c(
  "Americas" = "red",
  "Asia-Pacific" = "forestgreen",
  "Europe & Central Asia" = "royalblue",
  "MENA"  = "purple",
  "Sub-Saharan Africa"  = "gold",
  "Other" = "grey")

all_regions <- c("Americas", "Asia-Pacific", "Europe & Central Asia",
                 "MENA", "Sub-Saharan Africa")   # will be used later for filters

# Institution variable names and labels for Plot 2
institutionvars <- c(
  "All Institutions" = "confidenceindex",
  "Police" = "police", "Armed Forces" = "armedforces",
  "Courts" = "courts", "Government" = "government",
  "Political Parties" = "polparties","Parliament" = "parliament",
  "Civil Service" = "civilservice", "Elections" = "elections")

 # STARTING TO BUILD FRONT END OF OUR APP

ui <- fluidPage(
  br(),
  div(
      h2(strong("Trust in Institutions vs. Perceptions of Corruption: A Global Analysis")), 
      
      p("World Values Survey Wave 7 (2017-2021)",
        style = "color: grey; font-size: 14px"),
      
      p("Aniruddha Gupte",
        style = "color: grey; font-size: 13px")
  ),
  
  # WORKING ON EACH TAB

  tabsetPanel(
    tabPanel(
      "Introduction", 
      br(),
      fluidRow(
        column(10, offset = 1,
               div(style = "background:whitesmoke; padding:30px; border-radius:8px;",
                   h3("About This Project", style = "color:steelblue;"),
      p("The systems and institutions we rely on should be fair. However, corruption remains 
      a significant concern accross the globe. This project explores whether there is a 
      relationship between how much confidence people have in their political and public 
      institutions and what they believe about the level of corruption in their country."),
      hr(),
      h3("Our Research Question", style = "color:steelblue;"),
      p(strong("How does confidence in political and public institutions relate 
      to people's opinion about corruption across different countries?")),
      hr(),
      h3("Our Hypothesis", style = "color:steelblue;"),
      p("People who report higher confidence in political and public institutions also 
      tend to report that corruption is less widespread in their country."),
      hr(),
      h3("Data and Methodology", style = "color:steelblue;"),
      p("The data comes from the World Values Survey Wave 7, which
      interviewed over 129,000 people across 77 countries between
      2017 and 2022. It is one of the largest cross-national surveys
      of public opinion ever conducted."),
      p(strong("The 8 institutions we analyzed:")),
      tags$ul( # source: https://shiny.posit.co/r/getstarted/build-an-app/customizing-ui/interface.html
        # used the website above to learn about bullets, bold, italics, etc. 
        tags$li("The Police (Q69)"),
        tags$li("The Civil Service (Q74)"),
        tags$li("The Armed Forces (Q65)"),
        tags$li("Parliament (Q73)"),
        tags$li("Political Parties"),
        tags$li("Elections (Q76)"),
        tags$li("The Courts (Q70)"),
        tags$li("The Government (Q71)")
      ),
      p(strong("Why these Institutions?")),
      p("We focused on these eight because they represent political and public
        institutions the best, or what we call 'state actors' that shape policy and law or enforce it.
        We chose not to focus on institutions like the church, business, charitable organizations,
        major companies, etc. because they are non-state actors, can be private companies,
        and are not directly responsible for making policy, laws, etc. We also selected political
        parties and elections because although they can have independent organizations, 
        they are still an essential process in governance"),
      p(strong("Variables:")),
      p(em("Institutional Confidence Index:")),
      p("For each of the 8 institutions listed above, the survey asked
      respondents how much confidence they have in that institution.
      The original scale ran from 1 (a great deal) to 4 (none at all),
      so we reversed it so that 4 means high confidence and 1 means none for better
      understanding. We then averaged the 8 ratings into a single confidence index
      for each respondent."),
      p(em("Corruption Opinon:")),
      p("The respondents answered question 'Q112' which asks
      how widespread they believe corruption and bribery is in their country.
      The scale runs from 1 (there is no corruption) to 10 (there is
      abundant corruption throughout). A higher score means the respondent
      believes their country is more corrupt."),
      p("Regional classifications were based on World Bank numeric codes (regionWB) 
      provided in the WVS Wave 7 Codebook (originally 7 regions) and we grouped them 
      into five regions to make the plots easier to read and avoid clutter"),
               )
      )
      )
      ),
  
    tabPanel(
      "Distributions",
      br(),
      p(em("This section shows how both confidence in institutions and opinions on corruption levels 
      are spread globally and by each region. Plots 1 and 2 show the starting point for 
           our research.")),
      br(),
      sidebarLayout(
        sidebarPanel(
          width = 3,
          checkboxGroupInput(
            inputId  = "regionfilter",
            label    = "Select World Region:",
            choices  = all_regions,
            selected = all_regions),
          radioButtons(
            inputId  = "institutionfilter",
            label    = "Select Institution:",
            choices  = institutionvars,
            selected = "confidenceindex"
            ),
        hr(),
        p("How to use filters: Use the checkboxes to compare specific regions. 
        The charts will update automatically. You can also focus on a specific institution 
        using the radio buttons.", 
          style = "color:grey; font-size:12px;")
      ),
        
        mainPanel( 
          width = 9,
          h4("Distribution of Corruption Opinion"),
          p("Plot 1 is a bar chart that shows the distribution of corruption opinion
          globally and within a selected region. Each bar represents a score on a scale from 1 
            (no corruption) to 10 (abundant corruption). The height of the bar 
            indicates how many individual respondents chose that specific value."),
          br(),
          plotOutput("plot1"),
          br(),
          p("As we can see, majority of the population worldwide believes that corruption 
          is a massive problem (with all regions and institutions selected). We can see this 
          clearly from the large spike at score 10 which is the most common answer. 
          While some people chose scores in the middle (between 5 and 8), almost nobody globally 
          feels their country is corruption-free, which is why the bars for scores 1 through 4 
          are so tiny. This shows a global consensus that the public and political systems 
            are struggling with corruption."),
          hr(),
          
          h4("Distribution of Confidence in Institutions"),
          p("Plot 2 shows the distribution of confidence levels in institutions globally 
            and within a selected region. This plot changes based on your selection:"),
          tags$ul(
            tags$li("Selecting all regions and institutions will show a density
                    plot of the overall confidence index."),
            tags$li("Selecting a single institution will show a bar chart for
                    those specific reponses for each or multiple regions"),
          ),
          br(),
          plotOutput("plot2"),
          br(),
          p("There is a trust gap between Asia-Pacific and Americas. The Asia-Pacific region 
          (green) stands out with the highest peak to the right,
          showing higher institutional trust, while the Americas (red) show the opposite trend.
          The peak is on the far left side which means a high no. of the population reported
          lower confidence in institutions. Most other regions, like Europe & Central Asia
          and Sub-Saharan Africa are in the middle with mixed levels of trust."),
          p("We see more trust gaps between different types of institutions (when all regions
            are selected). The scores for armed forces is the highest peaking on the right side at 3,
            showing that globally, people have higher confidence in them. On the other hand, 
            the scores for both political parties and the parliament is peaking
            highest on the left side at 2, showing that globally people have the lowest
            confidence in these two institutions."),
          hr(),
          )
      )
      ),
    
    tabPanel(
      "World Maps",
      br(),
      p(em("These maps show geographic variations to identify global hotspots for 
           institutional trust and corruption levels opinion.")),
      br(),
      sidebarLayout(
        sidebarPanel(
          width = 3,
          sliderInput(
            inputId = "min_resp_map",
            label = "Minimum respondents per country:",
            min = 50,
            max  = 2000,
            value = 1000, # will show 1000 by default 
            step = 50),
          hr(),
          p("Hover over any country to see its name and value.",
            style = "color:grey; font-size:12px;"),
          p("This slider has been set to 1000 as default.",
            style = "color:grey; font-size:12px;"),
        p("If we set it too low, it makes the data look inaccurate.",
          style = "color:grey; font-size:12px;"),
      p("A higher setting is better for representing all regions as the sample
        size is larger, which is statistically signficant and reliable data",
        style = "color:grey; font-size:12px;")
      ),
    
        mainPanel(
          width = 9,
          
          h4("Geographical Variation of Institutional Trust by Country"),
          p("Plot 3 map shows how confidence in institutions varies geographically.
            If you hover over each country, you can see the average confidence
            score each country has for its institutions. The confidence scale is the same
            as before: 4 (high) to 1 (none). To show this visually, brighter yellow means
            high and dark purple means low."),
          plotlyOutput("plot3", height = "360px"),
        p("As we can see, institutional trust can vary by region. For example, the Americas
          overall has lower confidence, however, the Latin American countries like Mexico, Brazil, Venezuela, etc.
          have the lowest average confidence score. On the other hand, countries in
          Asia-Pacific like China, Uzbekistan, Vietnam, etc. have the highest average 
          confidence score. Once again, there is a clear visual gap between the 
          two geographical regions."),
        p("Another observation is that none of the countries are yellow, the lightest colour
          is light green which is only for a few countries. Most of the countries are a
          darker shade of green and blue. This shows a global trend in less confidence
          in institutions overall."),
          hr(),
      
          h4("Geographical Variation of Corruption Opinion by Country"),
        p("Plot 4 map shows how opinions of corruption in systems varies geographically.
            If you hover over each country, you can see the average corruption
            opinion score each country has. The scale for this is the same
            as before: 10 (high) to 1 (none). To show this visually, brighter yellow means
            high and dark purple means low."),
        
          plotlyOutput("plot4", height = "360px"),
        p("As we can see, opinions on corruption can also vary by region. Countries like
        Brazil, Peru, Mexico, Colombia, etc. are a brighter yellow colour showing that 
        the Latin American part of the 'Americas' have a higher score. Even a few Sub-Saharan
        African, MENA, and European & Central Asian countries like Nigera, Libya, Iraq, Kyrgyzstan,
        Greece, etc have a ligher orange/yellow colour, showing higher opinion on 
        corruption being present in their systems. On the other hand, some countries in Asia-Pacific 
        show lower opinions on corruption such as China, South Korea, etc. Germany seems 
        to have one of the lowest scores (part of Europe & Central Asia)."),
        p("All of this variation is interesting because overall, most countries have a higher
          score on corruption opinion. The colour of the map is also not that dark and leans
          towards orange to lighter orange/yellow. This confirms what we saw in Plot 1"),
        hr(),
          )
      )
      ),
    
    tabPanel(
      "Global Groups",
      br(),
      p(em("This section tests our hypothesis directly by looking at the relationship
      between confidence in institutins and perception of corruption levels, 
           and identifying which specific countries/regions are viewed as most corrupt.")), 
      br(),
      sidebarLayout(
        sidebarPanel(
          width = 3,
          
          checkboxGroupInput(
            inputId  = "regionsscatter",
            label    = "World Regions:",
            choices  = all_regions,
            selected = all_regions),
          
          numericInput(
            inputId = "min_resp_scatter",
            label   = "Min respondents per country:",
            value   = 1000, # will show 1000 by default
            min     = 50,
            max     = 5000),
          hr(),
          p("Hover over any dot or bar to see its name and value.",
            style = "color:grey; font-size:12px;"),
          p("This numeric input has been set to 1000 as default.",
            style = "color:grey; font-size:12px;"),
          p("If we set it too low, it makes the data look inaccurate.",
            style = "color:grey; font-size:12px;"),
          p("A higher setting is better for representing all regions as the sample
        size is larger, which is statistically signficant and reliable data",
            style = "color:grey; font-size:12px;")
        ),
        mainPanel(
          width = 9,
          h4("Institutional Confidence vs. Corruption Opinion by Region"),
          p("This scatter plot 5 tests our hypothesis to find a possible relationship
            between our two main variables. Every dot represents a country, colour coded
            according to regions. The size of the dot is no. of survey respondents in that
            country. The black trend line is showing the direction of the relationship."),
          plotlyOutput("plot5"),
          br(),
          p("What we thought before generating plot: If the hypothesis holds, the trend 
          line should slope downward."),
          p("The results: The downward slope confirms our hypothesis. As we move to the
          right (higher institutional confidence), the dots move lower (lower corruption
          opinion."),
          p("Again, we can see the gap between Asia-Pacific (green) and Americas (red).
            Asia-Pacific is on the right side and some dots are lower than others, meaning
            higher institutional trust and lower perceived corruption, and vice versa
            for the Americas."),
          hr(),
          
          h4("Which Groups Are Seen as Most Corrupt Globally?"),
          p("Plot 6 is a horizontal bar chart that identifies which specific groups/institutions
            are perceived to be the most corrupt globally. We used some variables outside our
            8 institutions such as Business Executives and Media/Journalists. We wanted to see
            whether the public view on corruption shown in plot 1 is only a political and public
            institutions related problem, a general issue across all groups, or specific groups."),
          plotlyOutput("plot6"),
          br(),
          p("As we can see, even with outside groups included, State and Local Authorities
            (for ex: parliament, police) are seen as the most corrupt. What's interesting
            is that the perception of corruption levels for our new variable Business Executives 
            is higher than civil servants (included in original 8)."),
          p("Another interesting obervation is that groups like state and local authorities
            that are responsible for making and enforcing policies and laws and have power
            over those processes are viewed as the most corrupt globally."),
          hr(),
          )
        )
      ),
    
    tabPanel(
      "Results",
      br(),
      fluidRow(
        column(10, offset = 1,
               div(style = "background:whitesmoke; padding:30px; border-radius:8px;",
                   
      h3("Results Summary", style = "color:steelblue;"),
      p("We asked whether people who have higher confidence in their political and public 
      institutions are more likely to believe that corruption is lower in their country.
      After analyzing data from over 129,000 respondents across 77 countries, the answer is 
      a clear yes.  While institutional trust and corruption levels vary by region with the Americas showing higher skepticism and parts of 
      the Asia-Pacific showing more confidence, the relationship remains the same - where trust 
      is low, the perception of corruption is high. This effect was visible across 
      our graphs, maps, and confirmed by our scatter plot."),
      
      p(strong("The data supports our hypothesis. This is a correlation, which means these two things 
               move together. While we can't prove which one causes the other, the charts show a very 
               consistent and predictable link between trust and corruption across the entire world.")),
      
      p("Please note that we cannot say for sure if high trust causes people to see less corruption, or if seeing 
        less corruption causes people to trust more. It is possible that both things are being driven 
        by a third factor. For example, a country’s overall wealth, its history, or the quality of its laws
        might be what is actually causing both trust to stay high and corruption to stay low. What we can say for 
        sure is that these two things are linked in a consistent and geographically predictable way across 
        the globe."),
      hr(),
      
      h3("What do we know now that we did not know before?", style = "color:steelblue;"),
      p("This project helped us go beyond guessing and engage with real-world data about
        how people across the world perceive corruption and confidence in their institutions.
        We did not know there would be higher global perception of corruption. We also learned
        that almost no region reaches a very high level of trust in institutions. Keeping both
        observations in mind, it is also interesting to see that people see State and Local
        Authorities as the most corrupt institution globally. This shows that the public's 
        frustration is focused on those insitutions who have the most power and authority,
        who are viewed as more corrupt than the media or civil servants."),
 
     br(),
      p(em("Source: World Values Survey Wave 7 (2017-2021).")),
     hr(),
      )
     )
     )
     )
    )
  )

  # WORKING ON THE BACK END 

server <- function(input, output) {
  
  # Plot 1
  output$plot1 <- renderPlot({
    graph1 <- clean_data %>%  # filtering for regions selected manually by user
      filter(region %in% input$regionfilter)
    
    plot1_data <- graph1 %>%  # cleaning 
      filter(!is.na(corruptionopinion)) %>% 
      mutate(opinionscore = as.factor(round(corruptionopinion))) %>%
      group_by(opinionscore) %>% # grouping scores into categories (1-10)
      summarise(n = n(), .groups = "drop") %>%
      mutate(pct = round(n / sum(n) * 100, 1)) # calculating percentage 
    
    ggplot(plot1_data, # plotting the chart
           aes(x = opinionscore, y = n)) +
      geom_col(width = 0.75, fill = "slategrey") +
      geom_text(aes(label = paste0(pct, "%")),  # showing the % on bar chart
                vjust = -0.5, size = 3.5, colour = "black") + 
      labs(
        title = "Global Corruption Opinion",
        subtitle = "1 = no corruption in my country, 10 = corruption is everywhere",
        x = "Corruption Opinion Score",
        y  = "Number of Respondents",
        caption  = "Source: WVS Wave 7 (2017-2021)") +  
      theme_minimal() 
    })
  
  # Plot 2
  output$plot2 <- renderPlot({
    graph2 <- clean_data %>% # filtering for data manually selected by user
      filter(region %in% input$regionfilter)
    
    # for when the user will select institution, it'll show the label for ex: parliament
    instvar <- input$institutionfilter 
    instlabel <- names(institutionvars[institutionvars == instvar])
   
    meanval <- mean(graph2[[instvar]], na.rm = TRUE) # calculates average trust score line
    
    # Reference: https://www.w3schools.com/r/r_if_else_nested.asp
    # # We used if else to tell the app which type of plot to show: 
    # IF the user selects all regions & institutions, it will show a density curve, 
    # or ELSE, it will show a bar chart when a specific institution is selected
    
    if (instvar == "confidenceindex") {
      # creating density plot first
      ggplot(graph2, aes(x = confidenceindex, fill = region, colour = region)) +
        geom_density(alpha = 0.3, linewidth = 0.5) +
        scale_fill_manual(values = region_colours) + 
        scale_colour_manual(values = region_colours) +
        scale_x_continuous(limits = c(1, 4), breaks = 1:4,
                           labels = c("1","2","3","4")) +
        labs(
          title = "Global Institutional Confidence Distribution",
          subtitle = "Curves peaking further right = higher confidence in that region",
          x  = "Institutional Confidence Index",
          y = "Density",
          caption  = "Source: WVS Wave 7 (2017-2021)"
        ) +
        theme_minimal()
      
    } else { # when the user selects a specific institution
      
      countdata <- graph2 %>%
        filter(!is.na(.data[[instvar]])) %>%
        mutate(score = as.factor(.data[[instvar]])) %>%
        group_by(score) %>%
        summarise(n = n(), .groups = "drop") %>%
        mutate(pct = round(n / sum(n) * 100, 1)) # calculate percentages
      
      # creating bar chart for specific institution
      ggplot(countdata, aes(x = score, y = n)) +
        geom_col(width = 0.65, fill = "steelblue") +
        geom_text(aes(label = paste0(pct, "%")), # showing the % on bar chart
                  vjust = -0.5, size = 3.5, colour = "black") +
        geom_vline(xintercept = meanval - 0.5,  # adding vertical line for the mean
                   linetype = "dashed", colour = "grey", linewidth = 0.8) +
        labs(
          title = paste0("Distribution of Confidence in Institutions: ", instlabel),
          x = paste0(instlabel, " Confidence (1=None, 4=Full)"),
          y = "Number of Respondents",
          caption = "Source: WVS Wave 7 (2017-2021)") +
        theme_minimal() 
    }
      })
  
  # Plot 3
  output$plot3 <- renderPlotly({
    graph3 <- countries %>% filter(n >= input$min_resp_map)
    world_data <- world_sf %>%
      left_join(graph3, by = c("iso_a3" = "country")) %>%
      
      # we found the code iso_a3 by looking at what's inside world_sf using
      # view(world_sf)
      # it let us match the map data to our wvs data using 3-letter country codes
      # which is the standard ISO country codes
      
      mutate(tooltip = if_else( # so average score shows up when hovering over country
        !is.na(avgconfidence), 
        paste0(name, "\nAvg Confidence: ", round(avgconfidence, 2)), # rounds up the #
        paste0(name, "\nNo data")
      ))
    
    map3 <- ggplot(world_data) + 
      geom_sf(aes(fill = avgconfidence, text = tooltip), # info will hover when on a country
              colour = "white", linewidth = 0.1) +
      scale_fill_viridis_c( # using pallette as mentioned in chapter 11
        option = "viridis", # this will create the gradient colours that goes from 
        # dark purple to bright yellow
        na.value = "grey",
        limits = c(1, 4)) +
      labs(caption  = "Source: WVS Wave 7 (2017-2021)") +
      theme_void()
      
    ggplotly(map3, tooltip = "text")
  })
  
  # Plot 4
  output$plot4 <- renderPlotly({
    graph4 <- countries %>% filter(n >= input$min_resp_map)
    world_data <- world_sf %>%
      left_join(graph4, by = c("iso_a3" = "country")) %>%
      
      mutate(tooltip = if_else(!is.na(avgcorruption), # so average score shows up when 
                               # hovering over country
                       paste0(name, "\nCorruption Opinion: ", round(avgcorruption, 2)),
                       paste0(name, "\nNo data")
      ))
    
    map4 <- ggplot(world_data) +
      geom_sf(aes(fill = avgcorruption, text = tooltip), # info will hover when on a country
              colour = "white", linewidth = 0.1) +
      scale_fill_viridis_c(
        option = "plasma", # uses yellow orange gradient palette 
        na.value = "grey",
        limits = c(1, 10)
      ) +
      labs(caption = "Source: WVS Wave 7 (2017-2021)") +
      theme_void()
    
    ggplotly(map4, tooltip = "text")
  })
  
  # Plot 5
  output$plot5 <- renderPlotly({
    graph5 <- countries %>%
      filter(n >= input$min_resp_scatter, region %in% input$regionsscatter) %>%
      # including countries with enough responses and matching regions
      
      mutate(tooltip = paste0( # creating the hover
        country, "\nConfidence: ", round(avgconfidence, 2),
        "\nCorruption Opinion: ", round(avgcorruption, 2),
        "\nRegion: ", region))
    
    scatter5 <- ggplot(graph5, aes(x = avgconfidence, y = avgcorruption, # scatter plot
                        colour = region, text = tooltip)) + # for the hover
      
      geom_point(aes(size = n), alpha = 0.8, show.legend = FALSE) + # will show the dots
      
      geom_smooth(method = "lm", se = FALSE, aes(group = 1),color = "black") +
      # adding the line for scatter plot
      
      scale_colour_manual(values = region_colours) + # added our region colours
      
      scale_x_continuous(limits = c(1.5, 3.5)) + # x and y axis ranges
      scale_y_continuous(limits = c(3, 10), breaks = c(4, 6, 8, 10)) +
      labs(
        x = "Institutional Confidence Index (1=Low, 4=High)",
        y = "Corruption Opinion Score (1=None, 10=High)",
        caption  = "Source: WVS Wave 7 (2017-2021)",
        colour = "Region") +
      theme_minimal() 
    
    ggplotly(scatter5, tooltip = "text")
  })
  
  # Plot 6 - using some variables outside of 8 institution index to see which specific
  # groups are perceived as being the most or least corrupt.
  
  output$plot6 <- renderPlotly({
    graph6 <- countries %>% # filtering by region and min no. of respondents selected
      filter(region %in% input$regionsscatter,
             region != "Other",
             n >= input$min_resp_scatter)
    
    groupscores <- graph6 %>% 
      select(
        "State Authorities" = avgcorruptstate, # labelled new variables
        "Local Authorities" = avgcorruptlocal,
        "Civil Servants" = avgcorruptcivil,
        "Business Executives" = avgcorruptbusiness,
        "Media / Journalists" = avgcorruptmedia) %>%
      
      pivot_longer( # reshaping the data
        cols = c("State Authorities", "Local Authorities", "Civil Servants",
                 "Business Executives", "Media / Journalists"),
        names_to = "group",
        values_to = "score") %>%
      
      group_by(group) %>% # average score for each group
      summarise(avg = round(mean(score, na.rm = TRUE), 2), .groups = "drop") %>%
     
       mutate( # sorting group names by their scores
        group = reorder(group, avg), # reordering from lowest to highest score
        tip = paste0(group, " Score: ", avg)) # created hover text
    
    # creating bar plot using plot_ly to show variation of skills taught in class
    plot_ly(
      data = groupscores,
      x = ~avg, # average score on x axis
      y = ~group, # different groups on y axis
      type = "bar",
      orientation = "h", #setting the orientation to horizontal 
      marker = list(color = "steelblue"),
      hovertext = ~tip,
      hoverinfo = "text") %>% 
      layout(  
        xaxis = list(title = "Average Score", # labeling x axis
                     range = c(0,3)), # setting x axis range
        yaxis = list(title = "Institutions") # labeling y axis
      )
    
  })
}

# loading shiny app!
shinyApp(ui = ui, server = server)

## Sources: 
# We used lecture notes + Help section in R
# Kabacoff, Robert. Modern Data Visualization with R (online)
# https://shiny.posit.co/r/getstarted/shiny-basics/lesson1/ (all lessons)
# https://shiny.posit.co/r/getstarted/build-an-app/customizing-ui/interface.html
# https://mastering-shiny.org/index.html
# https://www.w3schools.com/r/r_if_else_nested.asp
# for nice colours: https://www.nceas.ucsb.edu/sites/default/files/2020-04/colorPaletteCheatsheet.pdf
# https://ourworldindata.org/grapher/world-regions-according-to-the-world-bank
# about wvs: https://www.worldvaluessurvey.org/WVSContents.jsp?CMSID=WVS7PRO&CMSIS7PRO#:~:text=On%20July%2020%2C%202020%20the,were%20interviewed%20for%20this%20wave

# The End, Thank you!
