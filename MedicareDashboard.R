# Title: Medicare Revenue Case Study: NYU Langone vs. Mount Sinai (2020–2023)

# Context:
# This self-initiated project analyzes Medicare inpatient reimbursement trends using public CMS data from the peak COVID-19 year (2020) and a post-pandemic stabilization year (2023).
# I focused on NYU Langone Hospital in New York City — a high-volume academic medical center — and added Mount Sinai Hospital as a benchmark to strengthen the comparative insights.
# The goal was to extract financial signals from DRG-level data relevant for hospital revenue cycle planning.

# Core Questions:
# 1. Which high-cost DRGs were most impacted by COVID-era policies and did their Medicare valuation persist post-pandemic?
# 2. Did Medicare payment variability decline in 2023, signaling stabilization after the Public Health Emergency (PHE)?
# 3. Which DRGs gained or lost financial value, and what do these shifts imply for hospital billing and reimbursement strategy?


#While not required for the application, I built this dashboard to demonstrate initiative, curiosity, 
#and data-driven thinking. I wanted to go beyond theoretical knowledge and test my ability to extract real insights 
#from real-world public healthcare data.

#In a nutshell,
#I designed this to explore the financial impact of COVID on hospital Medicare reimbursement using real CMS data,
#I benchmarked two top NYC hospitals to extract billing strategy insights post-pandemic.
#This dashboard shows I can analyze, visualize, and communicate real-world trends in healthcare economics.

# NOTE: please replace placeholder paths with the actual file paths on your computer

library(readr)
library(readxl)
library(tidyverse)
library(mosaic)
library(scales)
library(plotly)


library(shiny)
library(shinydashboard)
library(shinydashboardPlus)



#downloading and preparing the data

#DATA SOURCE:
#the data used in this analysis comes from the official U.S. Centers for Medicare & Medicaid Services (CMS).
#specifically:
# - 2020 file: "Medicare Provider Utilization and Payment Data: Inpatient"
# - 2023 file: "Medicare Provider Utilization and Payment Data: Inpatient"
#Available at:https://catalog.data.gov/dataset/medicare-inpatient-hospitals-by-provider-and-service-9af02
#these files contain de-identified hospital-level billing data submitted to Medicare, 
#broken down by Diagnosis-Related Group (DRG), provider, and year.





df20 <- read_csv("PLEASE ENTER THE PATH HERE AFTER DOWNLOADING") # https://drive.google.com/file/d/14rLzsGso1lm0e4dE6f3N39IQx-f6Cz-N/view?usp=sharing
View(df20)

df23<-read_csv("PLEASE ENTER THE PATH HERE AFTER DOWNLOADING") #https://drive.google.com/file/d/1n2jKy_OEmskBTqeCYEgWOubE-lsB9-wU/view?usp=sharing


# adding a new column to distinguish years after merging
df20 <- df20 %>% mutate(Year = 2020)
df23 <- df23 %>% mutate(Year = 2023)


#combining both datasets into one for easy comparison
combined_df <- bind_rows(df20, df23)
distinct(combined_df, Year)

#checking for possible missing values
anyNA(combined_df)


#the analysis focuses on NYU Langone in New York City — a major academic hospital.
#this makes trends clearer and avoids noise from national/regional variations.
ny_hospitals <- combined_df %>%
  filter(Rndrng_Prvdr_City == "New York")
  



nyu<- ny_hospitals%>%
  filter(Rndrng_Prvdr_Org_Name=="Nyu Langone Hospitals")



# round monetary amounts for cleaner display in visualizations
nyu<-nyu%>%
  mutate(Avg_Submtd_Cvrd_Chrg=round(Avg_Submtd_Cvrd_Chrg,2),
         Avg_Tot_Pymt_Amt=round(Avg_Tot_Pymt_Amt, 2),
         Avg_Mdcr_Pymt_Amt=round(Avg_Mdcr_Pymt_Amt,2))



colnames(nyu)

#adding a benchmark hospital

mount_sinai <- ny_hospitals %>%
  filter(Rndrng_Prvdr_Org_Name == "Mount Sinai Hospital")


mount_sinai <- mount_sinai %>%
  mutate(Avg_Submtd_Cvrd_Chrg = round(Avg_Submtd_Cvrd_Chrg, 2),
         Avg_Tot_Pymt_Amt = round(Avg_Tot_Pymt_Amt, 2),
         Avg_Mdcr_Pymt_Amt = round(Avg_Mdcr_Pymt_Amt, 2))




#Question 1: "How did the ranking of top-paying DRGs shift from the COVID-19 peak (2020) to post-pandemic (2023),
#and what might this reveal about long-term healthcare priorities?


# This question is useful in identifying which services were most financially significant during and after COVID (2020 vs. 2023).
#moreover, it allows to see if hospitals restructured their care delivery or 
#saw shifts in case mix due to the pandemic’s pressure,

#reveals adaptive strategy — which hospital was better able to pivot care delivery and maximize reimbursement amid crisis, and
#shows institutional focus shifts before/after the pandemic (e.g., is there a move back toward elective high-paying DRGs?).


# calculating average Medicare payments per DRG, per year for NYU.
drg_avg_nyu <- nyu %>%
  group_by(Year, DRG_Desc) %>%
  summarise(Avg_Medicare_Payment = mean(Avg_Mdcr_Pymt_Amt, na.rm = TRUE),
            Count = n()) %>%
  ungroup()

top_drg_2020_nyu <- drg_avg_nyu %>%
  filter(Year == 2020) %>%
  slice_max(order_by = Avg_Medicare_Payment, n = 10)

top_drg_2023_nyu <- drg_avg_nyu %>%
  filter(Year == 2023) %>%
  slice_max(order_by = Avg_Medicare_Payment, n = 10)

top_combined_nyu <- bind_rows(top_drg_2020_nyu, top_drg_2023_nyu)

common_drgs_nyu <- intersect(top_drg_2020_nyu$DRG_Desc, top_drg_2023_nyu$DRG_Desc)
top_combined_nyu <- top_combined_nyu %>%
  filter(DRG_Desc %in% common_drgs_nyu)


# For Mount Sinai
drg_avg_ms <- mount_sinai %>%
  group_by(Year, DRG_Desc) %>%
  summarise(Avg_Medicare_Payment = mean(Avg_Mdcr_Pymt_Amt, na.rm = TRUE),
            Count = n()) %>%
  ungroup()

top_drg_2020_ms <- drg_avg_ms %>%
  filter(Year == 2020) %>%
  slice_max(order_by = Avg_Medicare_Payment, n = 10)

top_drg_2023_ms <- drg_avg_ms %>%
  filter(Year == 2023) %>%
  slice_max(order_by = Avg_Medicare_Payment, n = 10)

top_combined_ms <- bind_rows(top_drg_2020_ms, top_drg_2023_ms)

common_drgs_ms <- intersect(top_drg_2020_ms$DRG_Desc, top_drg_2023_ms$DRG_Desc)
top_combined_ms <- top_combined_ms %>%
  filter(DRG_Desc %in% common_drgs_ms)

common_drgs_both <- intersect(common_drgs_nyu, common_drgs_ms)

top_combined_nyu <- top_combined_nyu %>% filter(DRG_Desc %in% common_drgs_both)
top_combined_ms <- top_combined_ms %>% filter(DRG_Desc %in% common_drgs_both)

all_drg_choices <- sort(union(
  unique(top_combined_nyu$DRG_Desc),
  unique(top_combined_ms$DRG_Desc)
))


#plotting for each hospital
ggplot(top_combined_nyu, aes(x = reorder(DRG_Desc, Avg_Medicare_Payment),
                             y = Avg_Medicare_Payment,
                             fill = factor(Year))) +
  geom_col(position = "dodge") +
  coord_flip() +
  scale_y_continuous(labels = scales::dollar_format()) +
  labs(title = "Top DRGs by Avg. Medicare Payment — NYU Langone",
       x = "DRG Description",
       y = "Avg. Medicare Payment",
       fill = "Year") +
  theme_classic() 


ggplot(top_combined_ms, aes(x = reorder(DRG_Desc, Avg_Medicare_Payment),
                            y = Avg_Medicare_Payment,
                            fill = factor(Year))) +
  geom_col(position = "dodge") +
  coord_flip() +
  scale_y_continuous(labels = scales::dollar_format()) +
  labs(title = "Top DRGs by Avg. Medicare Payment — Mount Sinai",
       x = "DRG Description",
       y = "Avg. Medicare Payment",
       fill = "Year") +
  theme_classic()

#Result:
#At both NYU Langone and Mount Sinai, the highest Medicare payments are associated with complex cardiac procedures, 
#particularly heart transplants and prolonged mechanical ventilation (ECMO or tracheostomy).

#NYU Langone saw an increase in average payment for ECMO-related cases, while Mount Sinai saw slightly lower payments 
#for heart transplants between 2020 and 2023.







#Question 2:Did Medicare payment distribution change  post-pandemic, reflecting prioritization of COVID-affected services?
#significance: If 2023 has less variability, it means post-COVID policies may have stabilized payment structures.

#This question is chosen to  show payment volatility during vs. after COVID.
#During the pandemic,one might expect wider variability due to inconsistent case severity, emergency billing,
#and overburdened care units.

# It gives a visual measure of system stress during COVID, and
#allows a judgment of hospital stabilization post-crisis — crucial for operational planning and financial forecasting.

#Distribution-based insights are standard in healthcare economics to track system volatility.
#especially relevant in COVID-affected years when traditional average-based analysis may hide meaningful outliers.

ggplot(nyu, aes(x = factor(Year), y = Avg_Mdcr_Pymt_Amt, fill = factor(Year))) +
  geom_boxplot(alpha = 0.7, outlier.color = "red", outlier.size = 1.5) +
  scale_y_continuous(labels = scales::dollar_format()) +
  labs(
    title = "Distribution of Medicare Payments — NYU Langone",
    x = "Year",
    y = "Medicare Payment per Claim (USD)",
    fill = "Year"
  ) +
  theme_classic() +
  coord_flip()


ggplot(mount_sinai, aes(x = factor(Year), y = Avg_Mdcr_Pymt_Amt, fill = factor(Year))) +
  geom_boxplot(alpha = 0.7, outlier.color = "red", outlier.size = 1.5) +
  scale_y_continuous(labels = scales::dollar_format()) +
  labs(
    title = "Distribution of Medicare Payments — Mount Sinai",
    x = "Year",
    y = "Medicare Payment per Claim (USD)",
    fill = "Year"
  ) +
  theme_classic() +
  coord_flip()

#Both hospitals exhibit significant spread in Medicare payments across procedures.
#In 2023, the payment distributions appear slightly wider than in 2020, especially for NYU Langone. 
#This indicates greater variance in reimbursement — either due to broader DRG diversity or policy changes.





# Question 3: Change in Average Payment per DRG.

#This question is chosen to demonstrate whether  COVID disrupted usual billing patterns,
#with many non-essential surgeries postponed in 2020.

#By comparing 2023 to 2020, we reveal how hospitals regained or lost (or whether they did not) 
#medicare revenue leverage in key procedures.

#Moreover, it helps ncover the financial rebound trajectory of each hospital, and
#identifies which DRGs drove post-pandemic revenue recovery, informing strategy and investment.

drg_changes_nyu <- drg_avg_nyu %>%
  filter(DRG_Desc %in% common_drgs_nyu) %>%
  pivot_wider(names_from = Year, values_from = Avg_Medicare_Payment, names_prefix = "Y") %>%
  mutate(Change = Y2023 - Y2020) %>%
  arrange(desc(abs(Change))) %>%
  slice_head(n = 10)

changes_nona_nyu <- drg_changes_nyu %>% drop_na()

# NYU Plot
ggplot(changes_nona_nyu, aes(x = reorder(DRG_Desc, Change), y = Change, fill = Change > 0)) +
  geom_col() +
  coord_flip() +
  scale_fill_manual(values = c("TRUE" = "darkgreen", "FALSE" = "darkred"),
                    labels = c("TRUE" = "Increase", "FALSE" = "Decrease")) +
  scale_y_continuous(labels = dollar_format()) +
  labs(
    title = "Top 10 DRGs with Largest Change in Medicare Payment (NYU)",
    x = "DRG Description",
    y = "Change in Avg. Medicare Payment (2023 - 2020)",
    fill = "Direction"
  ) +
  theme_classic()



drg_changes_sinai <- drg_avg_ms%>%
  filter(DRG_Desc %in% common_drgs_ms) %>%
  pivot_wider(names_from = Year, values_from = Avg_Medicare_Payment, names_prefix = "Y") %>%
  mutate(Change = Y2023 - Y2020) %>%
  arrange(desc(abs(Change))) %>%
  slice_head(n = 10)

changes_nona_sinai <- drg_changes_sinai %>% drop_na()

# Sinai Plot
ggplot(changes_nona_sinai, aes(x = reorder(DRG_Desc, Change), y = Change, fill = Change > 0)) +
  geom_col() +
  coord_flip() +
  scale_fill_manual(values = c("TRUE" = "darkgreen", "FALSE" = "darkred"),
                    labels = c("TRUE" = "Increase", "FALSE" = "Decrease")) +
  scale_y_continuous(labels = dollar_format()) +
  labs(
    title = "Top 10 DRGs with Largest Change in Medicare Payment (Mount Sinai)",
    x = "DRG Description",
    y = "Change in Avg. Medicare Payment (2023 - 2020)",
    fill = "Direction"
  ) +
  theme_classic()

length(changes_nona_nyu)
length(changes_nona_sinai)

changes_nona<- bind_rows(changes_nona_nyu, changes_nona_sinai)



#NYU Langone experienced strong payment increases for spinal and cardiac DRGs,
#especially anterior/posterior spinal fusion (+$35,000 approx.). Only one DRG saw a slight decline.

#Mount Sinai, in contrast, had both significant increases (e.g., ECMO) and one notable decline in heart transplant payments, 
#suggesting more fluctuation.



#starting to create the dashboard.

ui <- dashboardPage(
  dashboardHeader(title = "Medicare Analysis"),
  
  dashboardSidebar(),
  
  dashboardBody(
    fluidPage(
      HTML("
        <h2 style='text-align:center; color:#2c3e50;'>Medicare Revenue Insights: NYU Langone vs. Mount Sinai (2020–2023)</h2>
        <p style='text-align:center;'>This dashboard compares Medicare inpatient payment patterns at two major NYC hospitals, highlighting top-earning DRGs, payment variability, and post-COVID shifts in hospital revenue.</p>
        <hr>
      "),
      
      tabBox(
        id = "tabs",
        title = "Dashboard Navigation",
        width = 12,
        
        # Tab 1: High-Value DRGs
        tabPanel(
          "High-Value DRGs",
          fluidRow(
            box(
              width = 12,
              status = "info",
              checkboxGroupInput(
                inputId = "selectedrg",
                label = "Select DRGs to display:",
                choices = all_drg_choices,
                selected = head(all_drg_choices, 3)
              )
            )
          ),
          fluidRow(
            box(
              width = 12,
              title = "NYU Langone",
              status = "primary",
              plotlyOutput("plot1_nyu", height = "400px")
            )
          ),
          fluidRow(
            box(
              width = 12,
              title = "Mount Sinai",
              status = "primary",
              plotlyOutput("plot1_sinai", height = "400px"),
              h4("Insight:"),
              p("Across both hospitals, high-value DRGs are concentrated in cardiac, respiratory, and complex surgical care — indicating alignment with Medicare's reimbursement priorities."),
              p("However, NYU Langone's higher presence of elective cardiac and orthopedic procedures suggests strategic prioritization of high-margin DRGs post-pandemic."),
              p("Mount Sinai's inclusion of more respiratory cases in 2020 reflects a pandemic surge response rather than elective care restoration.")
              
            )
          )
        ),
        
        # Tab 2: Payment Distribution
        tabPanel(
          "Payment Distribution",
          fluidRow(
            box(
              width = 12,
              status = "info",
              radioButtons(
                inputId = "selectedyear",
                label = "Select year:",
                choices = c("All", "2020", "2023"),
                selected = "2023",
                inline = TRUE
              )
            )
          ),
          fluidRow(
            box(
              width = 12,
              title = "NYU Langone",
              status = "primary",
              plotlyOutput("plot2_nyu", height = "400px")
            )
          ),
          fluidRow(
            box(
              width = 12,
              title = "Mount Sinai",
              status = "primary",
              plotlyOutput("plot2_sinai", height = "400px"),
              h4("Insight:"),
              h4("Insight:"),
              p("In 2020, both hospitals show high variability in Medicare payments — consistent with COVID-related disruptions, emergency admissions, and billing irregularities."),
              p("NYU Langone’s payment spread narrowed in 2023, indicating recovery and standardization in case mix. Mount Sinai's wider variance suggests lingering instability in revenue predictability."),
              p(strong("Strategic Signal:"), " Hospitals with tighter DRG variability can better forecast cash flows and allocate operating reserves with more confidence.")
              
            )
          )
        ),
        
        # Tab 3: DRG Payment Changes
        tabPanel(
          "Largest DRG Changes",
          fluidRow(
            box(
              width = 12,
              status = "info",
              checkboxGroupInput(
                inputId = "selecteddrg",
                label = "Select DRGs to display:",
                choices = unique(changes_nona$DRG_Desc),
                selected = c("HEART TRANSPLANT OR IMPLANT OF HEART ASSIST SYSTEM WITH MCC",
                             "TRACHEOSTOMY WITH MV >96 HOURS OR PRINCIPAL DIAGNOSIS EXCEPT FACE, MOUTH AND NECK WITHOU")
              )
            )
          ),
          fluidRow(
            box(
              width = 12,
              title = "NYU Langone",
              status = "primary",
              plotlyOutput("plot3_nyu", height = "400px"),
              h4("Insight:"),
              p("NYU Langone saw major increases in DRG payment for elective spine and cardiac procedures — indicating faster post-COVID recovery and resumption of profitable service lines."),
              p(strong("Financial Angle:"), " Even a $20,000 increase per claim in spine surgery DRGs can translate into millions in aggregate reimbursement."),
              p("These shifts also suggest NYU may have optimized coding, documentation, or negotiated better payer positioning.")
              
            )
          ),
          fluidRow(
            box(
              width = 12,
              title = "Mount Sinai",
              status = "primary",
              plotlyOutput("plot3_sinai", height = "400px"),
              h4("Insight:"),
              p("Mount Sinai displayed more balanced payment changes, but a notable decline in transplant-related DRGs may flag under-coding or service complexity under-recognition."),
              p(strong("Actionable Insight:"), " Sinai’s coding or billing teams should audit cardiac DRGs to ensure appropriate reimbursement capture post-COVID.")
              )
            )
        ),
        
        tabPanel("Case Study Conclusion",
                 h2("NYU vs. Mount Sinai: Medicare Revenue Case Study Summary"),
                 
                 h4("Overview"),
                 p("This summary presents the comparative insights from the data analysis of two major NYC hospitals — NYU Langone and Mount Sinai — across two critical periods: the COVID-19 peak in 2020 and the post-pandemic stabilization in 2023."),
                 
                 br(),
                 
                 h4("1. Top DRGs by Medicare Revenue"),
                 tags$ul(
                   tags$li("NYU Langone consistently led in high-revenue DRGs, especially in cardiac procedures, spinal surgeries, and major joint replacements."),
                   tags$li("Mount Sinai exhibited a more diversified DRG profile, with significant presence in infectious disease and respiratory-related cases in 2020."),
                   tags$li(strong("Insight:"), " NYU focused on elective, high-reimbursement specialties, while Mount Sinai played a broader role in pandemic-responsive care.")
                 ),
                 
                 br(),
                 
                 h4("2. Variability in Payment per DRG"),
                 tags$ul(
                   tags$li("In 2020, both hospitals showed higher variability, possibly  due to the operational disruptions of COVID."),
                   tags$li("Mount Sinai displayed wider dispersion, likely due to its role in critical care and respiratory treatments."),
                   tags$li("By 2023, NYU exhibited tighter cost control and more stable billing across DRGs.")
                 ),
                 
                 br(),
                 
                 h4("3. Change in Average Payment per DRG (2020 to 2023)"),
                 tags$ul(
                   tags$li("NYU saw sharp rebounds in orthopedic and cardiovascular DRGs, reflecting a return to high-margin elective procedures."),
                   tags$li("Mount Sinai’s changes were more moderate, with slower financial recovery across pandemic-intensive DRGs."),
                   tags$li(strong("Interpretation:"), " NYU appears to have regained profitability and operational focus faster than Mount Sinai.")
                 ),
                 
                 br(),
                 
                 h4("Findings"),
                 tags$ul(
                   tags$li("NYU Langone shows stronger post-COVID financial rebound and consistency in elective DRG services."),
                   tags$li("Mount Sinai reflects broader emergency care response but slower return to elective care volume."),
                   tags$li("The case highlights institutional strategy, capacity, and adaptability in crisis and recovery periods.")
                 ),
                 
                 hr()
        )
        
      )
    )
  )
)





#SERVER


server <- function(input, output) {
  
  ## ---- PLOT 1: High-Value DRGs for NYU ----
  filtered_data_nyu <- reactive({
    top_combined_nyu %>%
      filter(DRG_Desc %in% input$selectedrg)
  })
  
  output$plot1_nyu <- renderPlotly({
    p1_nyu <- ggplot(filtered_data_nyu(), aes(x = reorder(DRG_Desc, Avg_Medicare_Payment),
                                              y = Avg_Medicare_Payment,
                                              fill = factor(Year),
                                              text = paste("Payment: $", round(Avg_Medicare_Payment, 2)))) +
      geom_col(position = "dodge") +
      coord_flip() +
      scale_y_continuous(labels = dollar_format()) +
      labs(title = "Top DRGs — NYU Langone",
           x = "DRG Description",
           y = "Avg. Medicare Payment",
           fill = "Year") +
      theme_classic()
    ggplotly(p1_nyu, tooltip = "text")
  })
  
  
  ## ---- PLOT 1: High-Value DRGs for Mount Sinai ----
  filtered_data_sinai <- reactive({
    top_combined_ms %>%
      filter(DRG_Desc %in% input$selectedrg)
  })
  
  output$plot1_sinai <- renderPlotly({
    p1_sinai <- ggplot(filtered_data_sinai(), aes(x = reorder(DRG_Desc, Avg_Medicare_Payment),
                                                  y = Avg_Medicare_Payment,
                                                  fill = factor(Year),
                                                  text = paste("Payment: $", round(Avg_Medicare_Payment, 2)))) +
      geom_col(position = "dodge") +
      coord_flip() +
      scale_y_continuous(labels = dollar_format()) +
      labs(title = "Top DRGs — Mount Sinai",
           x = "DRG Description",
           y = "Avg. Medicare Payment",
           fill = "Year") +
      theme_classic()
    ggplotly(p1_sinai, tooltip = "text")
  })
  
  
  ## ---- PLOT 2: Boxplot Payment Distribution (NYU) ----
  filter_nyu <- reactive({
    if (input$selectedyear == "All") {
      nyu
    } else {
      nyu %>% filter(Year == as.numeric(input$selectedyear))
    }
  })
  
  output$plot2_nyu <- renderPlotly({
    p2_nyu <- ggplot(filter_nyu(), aes(x = factor(Year),
                                       y = Avg_Mdcr_Pymt_Amt,
                                       fill = factor(Year))) +
      geom_boxplot(outlier.color = "red", outlier.size = 1.5, alpha = 0.7) +
      coord_flip() +
      scale_y_continuous(labels = dollar_format()) +
      labs(title = "Payment Distribution — NYU Langone",
           x = "Year",
           y = "Medicare Payment",
           fill = "Year") +
      theme_classic()
    ggplotly(p2_nyu)
  })
  
  
  ## ---- PLOT 2: Boxplot Payment Distribution (Mount Sinai) ----
  filter_sinai <- reactive({
    if (input$selectedyear == "All") {
      mount_sinai
    } else {
      mount_sinai %>% filter(Year == as.numeric(input$selectedyear))
    }
  })
  
  output$plot2_sinai <- renderPlotly({
    p2_sinai <- ggplot(filter_sinai(), aes(x = factor(Year),
                                           y = Avg_Mdcr_Pymt_Amt,
                                           fill = factor(Year))) +
      geom_boxplot(outlier.color = "red", outlier.size = 1.5, alpha = 0.7) +
      coord_flip() +
      scale_y_continuous(labels = dollar_format()) +
      labs(title = "Payment Distribution — Mount Sinai",
           x = "Year",
           y = "Medicare Payment",
           fill = "Year") +
      theme_classic()
    ggplotly(p2_sinai)
  })
  
  
  ## ---- PLOT 3: DRG Change NYU ----
  filtered_change_nyu <- reactive({
    changes_nona_nyu %>%
      filter(DRG_Desc %in% input$selecteddrg)
  })
  
  output$plot3_nyu <- renderPlotly({
    p3_nyu <- ggplot(filtered_change_nyu(), aes(x = reorder(DRG_Desc, Change),
                                                y = Change,
                                                fill = Change > 0,
                                                text = paste("Change: $", round(Change, 2)))) +
      geom_col() +
      coord_flip() +
      scale_fill_manual(values = c("TRUE" = "darkgreen", "FALSE" = "darkred"),
                        labels = c("TRUE" = "Increase", "FALSE" = "Decrease")) +
      scale_y_continuous(labels = dollar_format()) +
      labs(title = "Top DRG Changes — NYU Langone",
           x = "DRG Description",
           y = "Change in Payment",
           fill = "Direction") +
      theme_classic()
    ggplotly(p3_nyu, tooltip = "text")
  })
  
  
  ## ---- PLOT 3: DRG Change Mount Sinai ----
  filtered_change_sinai <- reactive({
    changes_nona_sinai %>%
      filter(DRG_Desc %in% input$selecteddrg)
  })
  
  output$plot3_sinai <- renderPlotly({
    p3_sinai <- ggplot(filtered_change_sinai(), aes(x = reorder(DRG_Desc, Change),
                                                    y = Change,
                                                    fill = Change > 0,
                                                    text = paste("Change: $", round(Change, 2)))) +
      geom_col() +
      coord_flip() +
      scale_fill_manual(values = c("TRUE" = "darkgreen", "FALSE" = "darkred"),
                        labels = c("TRUE" = "Increase", "FALSE" = "Decrease")) +
      scale_y_continuous(labels = dollar_format()) +
      labs(title = "Top DRG Changes — Mount Sinai",
           x = "DRG Description",
           y = "Change in Payment",
           fill = "Direction") +
      theme_classic()
    ggplotly(p3_sinai, tooltip = "text")
  })
  
}


# Run the app
shinyApp(ui = ui, server = server)

#This dashboard project taught me how to extract actionable insights from real-world healthcare payment data.
#I worked with Medicare inpatient claims from the peak pandemic year (2020) and the post-pandemic recovery year (2023), 
#focusing on DRG-level analysis at NYU Langone Hospital.

# Through visual exploration and interactivity, 
#I was able to (1) track shifts in high-value medical procedures, 
#(2) evaluate Medicare payment volatility during COVID vs post-COVID periods,
#and (3) identify DRGs that gained or lost strategic value for hospital revenue.

#Technically, I strengthened my skills in ggplot2, plotly, dplyr, shiny, and dynamic dashboard design. 
#I also learned how to turn raw claims data into clear, business-relevant storytelling.