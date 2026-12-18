# =========================================================================================================================================================================
# APPSTAT 102.1: EXPLORATORY DATA ANALYSIS - MIDTERM LABORATORY EXAM
# Exploratory Data Analysis on the Framingham Heart Study Dataset
#Prepared By:
#Besyag, Joeni Mae A.
# =========================================================================================================================================================================
# PACKAGES USED IN THE CODE
#==========================================================================================================================================================================
library(shiny)
library(shinydashboard)
library(ggplot2)
#==========================================================================================================================================================================
# 1. Loading Data, Detecting Duplicates, and Structuring the Data
#==========================================================================================================================================================================
Heart <- read.csv("d:/Users/user/Downloads/Framingham (1).csv") #Imports the data from the files
num_duplicates <- sum(duplicated(Heart)) #Detects duplicate first before deletion
Heart <- Heart[!duplicated(Heart), ]  #"!" symbol is used to negate the function, so it only extracts the values that are not duplicates

continuous_vars <- c("Age", "CigsPerDay", "totChol", "sysBP", "diaBP",
                     "BMI", "Heart_Rate", "Glucose")  #structures character to be used in the succeeding processes
#==========================================================================================================================================================================
# 2. Dashboard Layout/Design
#==========================================================================================================================================================================
ui <- dashboardPage(             #Creates canvas for the dashboard
  skin = "blue",
  dashboardHeader(title = "Framingham Heart Study (EDA)"),    #Creates the main title of the dashboard
  dashboardSidebar(                                           #Creates the control panels for the different tabs
    sidebarMenu(
      menuItem("Missing Values",                             #Adds the tab titled "Missing Values", this tab shows
               tabName = "missing",                          #the number of missing values in each column/variable.
               icon = icon("table")),
      menuItem("Descriptive Stats",                          #Adds the tab titled "Descriptive Stats", this tab shows
               tabName = "descriptive",                      #the table for the descriptive statistics of quantitative
               icon = icon("calculator")),                   #data.
      menuItem("Univariate Analysis",                        #Adds the tab titled "Univariate Analysis", this tab shows
               tabName = "univariate",                       #the report on the analysis of each of the variables.
               icon = icon("chart-bar")),
      menuItem("Imputed Data",                               #Adds the tab titled "Imputed Data", this tab shows the
               tabName = "imputed",                          #graph comparison between raw dataset and the cleaned dataset
               icon = icon("database")),
      menuItem("Multivariate (CHD)",                         #Adds the tab titled "Multivariate (CHD), this tab shows
               tabName = "multivariate",                     #the the mini-multivariate analysis performed. 
               icon = icon("project-diagram"))
    ),
    #This part adds footnote to the dashboard interface:
    tags$div(
      style = "position: absolute; bottom: 10px; left: 10px; width: 90%; color: #b8c7ce; font-size: 11px; line-height: 1.4;",
      hr(style = "border-top: 1px solid #4b646f; margin: 5px 0;"),
      p(strong("Prepared By:")),
      p("Besyag, Joeni Mae A.")
    )
  ),
#----------------------------------------------------------------------------------------------------------------------------------------------------------------------------
# 2.A. Design for Missing Values Tab
#-----------------------------------------------------------------------------------------------------------------------------------------------------------------------------
  dashboardBody(                                             #It creates the main body of the dashboard.
    tags$head(
      #This formats the table to be used for the tabular presentation of missing values. It indicates
      #the size fonts and the alignment of characters.
      tags$style(HTML("
                      #missingHorizontalTable table { width: 100% !important; table-layout: fixed; }
                      #missingHorizontalTable th { text-align: center !important; vertical-align: middle !important; font-size: 11px; padding: 4px 2px !important; }
                      #misisngHorizontalTable td { text-align: center !important; vertical-align: middle !important; font-size: 10px; padding: 4px 2px !important; }
                      "))
    ),
    tabItems(
      tabItem(tabName = "missing",
              fluidRow(
                box(width = 12,
                    status = "info",
                    solidHeader = FALSE,
                    htmlOutput("duplicateStatement")) 
              ),
              #This designs the table with the necessary format like the title and the size of the graph itself.
              fluidRow(
                box(title = "Number of Missing Values Across All Variables (Expressed in %)",
                    width = 16,
                    status = "primary",
                    solidHeader = TRUE,
                    tableOutput("missingHorizontalTable"))
              ),
              #This creates the design of the control panel in the first tab:
              fluidRow(
                box(title = "variable Selection",
                    width = 4,
                    status = "warning",
                    solidHeader = TRUE,
                    selectInput("missingPieVar", "Select Variable for Pie Overview:",
                                choices = names(Heart)),
                    p(em("Click any variable to know how many missing values are in each variable."))),
                #This creates a space for the pie graphs later on.
                box(title = "Pie Chart for the Number of Missing Values",
                    width = 8,
                    status = "primary",
                    solidHeader = TRUE,
                    plotOutput("missingPiePlot", height = "350px"))
              )
      ),
#--------------------------------------------------------------------------------------------------------------------------------------------------
# 2. B. Design for Descriptive Statistics Tab
#--------------------------------------------------------------------------------------------------------------------------------------------------
      # Creates the actual appearance of table for the descriptive statistics of quantitative data.
      #Allows to add title.
      tabItem(tabName = "descriptive",
              fluidRow(box(title = "Descriptive Statistics for Quantitative Data",
                           width = 16,
                           status = "primary",
                           solidHeader = TRUE,
                           tableOutput("summaryTable")))),
#--------------------------------------------------------------------------------------------------------------------------------------------------
# 2. C. Design for Univariate Analysis Tab
#--------------------------------------------------------------------------------------------------------------------------------------------------
      tabItem(tabName = "univariate",
              fluidRow(
                #This creates the control panel for the third tab:
                column(width = 4,
                       box(title = "Variable Selection", 
                           width = NULL,             #Allows the main container determine its width.
                           status = "warning",
                           solidHeader = TRUE,
                           selectInput("uniVar", "Choose Variable:", choices = names(Heart)[-1])
                           ),
                #This creates another panel for the Interpretation of the graph.
                       box(title = "Interpretation",
                           width = NULL,
                           status = "info",
                           solidHeader = TRUE,
                           div(style = "max-height: 250px; overflow-y: auto; padding-right: 10px; text-align: justify;", #This formats the panel, including the font-szie and alignment
                               htmlOutput("dynamicInterpretation")  #This function allows the panel to interactive.
                           )
                       )
                ),
                #This creates a panel or space for the graphs that will be presented later.
                column(width = 8,
                       box(title = "Distribution Summary",
                           width = NULL,
                           status = "primary",
                           solidHeader = TRUE,
                           plotOutput("uniPlot"),
                           br(),
                           htmlOutput("uniInterpretation"))
                       )
              )
      ),
#----------------------------------------------------------------------------------------------------------------------------------------------------
# 2. D. Design for the Imputed Data Tab
#----------------------------------------------------------------------------------------------------------------------------------------------------
      tabItem(tabName = "imputed",
              #This creates a panel for the header statement:
              fluidRow(
                box(width = 12,
                    status = "info",
                    solidHeader = FALSE,
                    p(strong("Imputed Data Graphs")),
                    p("This section contains comparison of distribution of data befor and after performing the necessary
                      methods in handling missing values and outliers."))
              ),
              #This creates the control panel where we can choose what variable we want an overview of:
              fluidRow(
                box(title = "Variable Selection",
                    width = 4,
                    status = "warning",
                    solidHeader = TRUE,
                    selectInput("imputedVar", "Select Cleaned Variable to View:",
                                choices = names(Heart))),
              #This creates a panel or space for the graphs:
                box(title = "Comparison of Graphs Between Original Dataset and Cleaned Dataset",
                    width = 8,
                    status = "primary",
                    solidHeader = TRUE,
                    div(style = "overflow-x: auto; width: 100%",
                        plotOutput("imputedGraph", height = "550px")))
              )
      ),
#-----------------------------------------------------------------------------------------------------------------------------------------------------
# 2. E. Design for the Mini-multivariate Tab
#-----------------------------------------------------------------------------------------------------------------------------------------------------
      tabItem(tabName = "multivariate",
              fluidRow(
                #This creates control panel:
                column(width = 4,
                       box(title = "Variable Selection",
                           width = NULL,
                           status = "warning",
                           solidHeader = TRUE,
                           selectInput("multiVar", "Select Metric:",
                                choices = c("totChol", "sysBP", "diaBP", "Glucose"))),
                
                       box(title = "Interpretation",
                           width = NULL,
                           status = "info",
                           solidHeader = TRUE,
                           div(style = "max-height: 250px; overflow-y: auto; padding-right: 10px; text-align: justify;",
                               htmlOutput("multiInterpretationHTML")     #Makes it interactive, it links the contents in the server code.
                    ))
              ),
                #This designs the panel or space for the graphs that will be presented later:
              column(width = 8,
                     box(title = "Group Differences",
                         width = NULL, 
                         status = "primary",
                         solidHeader = TRUE, 
                         plotOutput("multiPlot"))
              )
      )
)
)
)
)
#==================================================================================================================================================================================
# 3. Creation of Content of the each tabs
#==================================================================================================================================================================================
server <- function(input, output, session) {                 #The server contains the functions that perform calculations and creation of graphs.
  
#This types out the information about duplicates:
  output$duplicateStatement <- renderUI({                    #The output$duplicateStatement tells the server to create an output box where we can place the render UI.
    tags$p(style = "font-size: 16px; font-weight: bold; color: #2C3E50; margin: 5px 0;",                #tags$p allows the server to manipulate the font of the text.
           paste0("The initial investigation shows ",
                  num_duplicates, " number of duplicates from the primary raw input data framework."))
  })
  
#This types out the information (about missing values) into a table.
  output$missingHorizontalTable <- renderTable({
    na_pct <- colMeans(is.na(Heart)) * 100              #Counts the number of missing values per variable.
    
    clean_vars <- !grepl("^id|id\\.|metric",            #excludes the ID No from the table
                         names(na_pct),
                         ignore.case = TRUE)
    na_pct <- na_pct[clean_vars]
    
    formatted_pct <- paste0(round(na_pct, 2), "%")
    
    horizontal_df <- as.data.frame(matrix(formatted_pct, nrow = 1))      #Allows the table to be presented horizontally.
    colnames(horizontal_df) <- names(na_pct)
    horizontal_df
  }, include.rownames = FALSE)
  
#This creates now the actual graphs:
  output$missingPiePlot <- renderPlot({
    selected_col <- Heart[[input$missingPieVar]]     #input$ holds the choices made by the user in the conrol panel
    total_n <- length(selected_col) 
    missing_n <- sum(is.na(selected_col))
    present_n <- total_n - missing_n
    
    pct_missing <- (missing_n / total_n) * 100
    pct_present <- 100 - pct_missing
    
    slices <- c(pct_present, pct_missing)
    lbls <- c(paste0("Present\n", present_n, " (", round(pct_present, 1), "%)"), 
              paste0("Missing\n", missing_n, " (", round(pct_missing, 1), "%)"))
    
    par(mar = c(2, 2, 4, 2))                         #the par() limits the size of a particular panel or canvas and mar() puts margin in it.
#This part designs the pie graph itself:
    pie(slices, labels = lbls, col = c("#E5F5E0", "#FFCCCC"),
        main = paste("Percentage of Missing Values for", input$missingPieVar),
        init.angle = 90)
  })
  
#This part types out the information about the Descriptive Statistics into a table:
  output$summaryTable <- renderTable({
    df_quant <- Heart[intersect(continuous_vars, names(Heart))]           #this part calls the continuous variables (note that we created a character before)
    
    get_mode <- function(x) {
      x_clean <- na.omit(x)
      if (length(x_clean) == 0) return(NA)
      ux <- unique(x_clean)
      ux[which.max(tabulate(match(x_clean, ux)))]
    }
#This calculates statistical measures for every variable:
    stats_list <- lapply(df_quant, function(x) {
      c(
        Mean     = mean(x, na.rm = TRUE),
        Median   = median(x, na.rm = TRUE),
        Mode     = get_mode(x),
        Range    = max(x, na.rm = TRUE) - min(x, na.rm = TRUE),
        IQR      = IQR(x, na.rm = TRUE),
        SD       = sd(x, na.rm = TRUE),
        Variance = var(x, na.rm = TRUE)
      )
    })
#This binds the calculations into a table:
    summary_df <- as.data.frame(do.call(rbind, stats_list))
    cbind(Variable = rownames(summary_df), summary_df)
  }, digits = 2, width = "100%")

#This part creates every content in the Univariate Analysis tab:
  output$uniPlot <- renderPlot({
    v_data <- Heart[[input$uniVar]]
#This creates and designs the graphs for each variable:
    if (input$uniVar %in% continuous_vars) {
      par(mfrow = c(1, 2))
      hist(v_data,
           col = "lightgreen",
           border = "black",
           main = paste("Histogram of:", input$uniVar),
           xlab = input$uniVar,
           ylab = "Frequency")
      
      boxplot(as.numeric(v_data),
              col = "lightcoral",
              border = "black",
              main = paste("Boxplot of:", input$uniVar),
              ylab = input$uniVar)
    } else {
      par(mfrow = c(1, 1))             #This allows the graph to expand and occupy the whole panel since there will be only one graph to be presented.
      barplot(table(v_data),
              col = "skyblue",
              border = "black",
              main = paste("Barplot of:", input$uniVar),
              ylab = "Frequency")
    }
  })
#This part types the legends below the graph. We use the HTML() to make the text appear in separate rows. The "<" symbol separates it.
  output$uniInterpretation <- renderText({
   req(input$uniVar)
    if (input$uniVar == "Education") {
      HTML("<strong>Legend:</strong><br/>       
              1 = High school or below<br/>
              2 = High school graduate/GED<br/>
              3 = Some college/vocational school<br/>
              4 = College graduate ")
      
    } else if (input$uniVar == "Sex") {
      paste("<strong>Legend:</strong><br/>
              0 = Female<br/>
              1 = Male")
      
    } else if (input$uniVar %in% c("Smoker", "BPMeds", "Stroke", "Hypertension", "Diabetes", "TenYearCHD")) {
      paste(paste("<strong>Legend:</strong><br/>
                  0 = No<br/>
                  1 = Yes"))
      
    } else {
      paste("This is a quantitative data. The graphs shown visualize the distribution characteristics and spread attributes of the data.")
    }
  })
#This part types out the actual interpretation of the graphs. The if-else functions allow different texts to appear, depending on the user's choice of variable.
  output$dynamicInterpretation <- renderUI({
    current_variable <- as.character(input$uniVar)
    if (current_variable == "Sex") {
      tagList(
        tags$p(strong("Sex (Categorical)")),
        tags$p("The graph shows a higher representation of female participants as compared to male participants. ")
      )
    } else if (current_variable == "Age") {
      tagList(
        tags$p(strong("Age (Categorical)")),
        tags$p("The distribution shows a moderately right skewed shape having a peak between ages 40-50 or the younger middle-aged group, and a continuous downward trend towards the older ages until 70. No extreme outliers are present meaning the age of the participants fall within a normal range.")
      )
    } else if (current_variable == "Education") {
      tagList(
        tags$p(strong("Highest Educational Level")),
        tags$p("The bar plot shows a visible downward trend where high school or below (1) has the highest number of participants, followed by high school graduate/GED (2), then some college/vocational (3) and the college graduate (4) having the least number of participants.")
      )
    } else if (current_variable == "Smoker") {
      tagList(
        tags$p(strong("Smoking Status")),
        tags$p("The graph of smoking status is nearly evenly split between non-smokers (0) and smokers (1). This means that there are almost equal number of participants between those who smoke and those who doesn’t.")
      )
    } else if (current_variable == "CigsPerDay") {
      tagList(
        tags$p(strong("Cigarettes consumed per day")),
        tags$p("The distribution is heavily right skewed having a prominent spike at 0, representing the non-smoking group. Among active smokers, daily consumption ranges from 1-2 cigarettes per day with a few extreme outliers where smokers consume 60 cigarettes per day.")
      )
    } else if (current_variable == "BPMeds") {
      tagList(
        tags$p(strong("Intake of Blood Pressure Medication")),
        tags$p("The bar plot shows that a vast majority of the participants do not take blood pressure medications with only a very small frequency of active usage. ")
      )
    } else if (current_variable == "Stroke") {
      tagList(
        tags$p(strong("Stroke status")),
        tags$p("A great proportion of the participants show no stroke history (0). Participants with recorded stroke history (1), only constitute a tiny fraction. This shows a low prevalence of stroke from the participants.")
      )
    } else if (current_variable == "Hypertension") {
      tagList(
        tags$p(strong("Hypertension Status")),
        tags$p("The graph shows that more than two-thirds of the cohort do not have hypertension (0), while the remaining less than one-third are hypertensive (1).")
      )
    } else if (current_variable == "Diabetes") {
      tagList(
        tags$p(strong("Diabetic")),
        tags$p("The distribution shows that the vast majority from the cohort are non-diabetic while diabetic individuals only represent a very small portion.")
      )
    } else if (current_variable == "totChol") {
      tagList(
        tags$p(strong("Total Cholesterol Level")),
        tags$p("The distribution for total cholesterol is right-skewed where majority of the cohort have a total cholesterol of 200 mg/dL to 260 mg/dL range. The boxplot shows several lower outliers, just above the 100 mg/ dL normal level. There are also several upper outliers exceeding 350 mg/dL including extreme isolated outliers reaching 600 mg/dL and 700 mg/dL which are very high levels.")
      )
    } else if (current_variable == "sysBP") {
      tagList(
        tags$p(strong("Systolic Blood Pressure")),
        tags$p("The systolic blood pressure distribution reveals a right-skewed shape where the highest number of participants have a systolic level of 130 mmHg. Most participants fall within 100-150 mmHg. Several outliers exist which starts from 200 mmHg up to 300 mmHg. ")
      )
    } else if (current_variable == "diaBP") {
      tagList(
        tags$p(strong("Diastolic Blood Pressure")),
        tags$p("A relatively symmetrical distribution is seen in the graph. The typical middle 50% of participants lie between 75-90 mmHg. Numerous outliers exist within 110 mmHg to 145 mmHg alongside a few lower outliers below 60mmHg.")
      )
    } else if (current_variable == "BMI") {
      tagList(
        tags$p(strong("Body Mass Index")),
        tags$p("The BMI distribution is right skewed with a peak at around 25-30 kg/m2. Most participants’ measurements lie between approximately 23-28 kg/m2. Multiple outliers exist above 35 kg/m2 and a few extreme outliers above 50 kg/m2.  A distinct lower outlier is present around 15kg/m2.")
      )
    } else if (current_variable == "Heart Rate") {
      tagList(
        tags$p(strong("Heart rate")),
        tags$p("The distribution of heart rate is right-skewed with a peak at around 75bpm and it is concentrated between 60-85 bpm. The bpm of the cohort ranges from a minimum of around 44 bpm to a maximum of around 122 bpm.")
      )
    } else if (current_variable == "Glucose") {
      tagList(
        tags$p(strong("Blood Glucose Level")),
        tags$p("The glucose level distribution reveals a heavily skewed shape. The majority of the participants fall within 60-85mg/dL range. A few lower outliers exist just below 50mg/dL and numerous upper outliers starting from 100 mg/dL extending to an extreme of 400 mg/dL.")
      )
    } else {
      tagList(
        tags$p(strong("Development of Coronary Heart Disease within 10 years")),
        tags$p("The bar plot shows that approximately 85% of the participants did not develop coronary heart disease (CHD) within 10 years, while approximately 15% did develop CHD.")
      )
    }
  })
#This part detects the outliers and addresses them by winsorization.
  Heart_outlier <- Heart
  for (var_name in continuous_vars) {
    if (var_name %in% names(Heart_outlier)) {
      q_bounds <- quantile(Heart_outlier[[var_name]], probs=c(0.01, 0.99),      #this calculates the 1st and 99th percentile
                           na.rm=TRUE)
      
      Heart_outlier[[var_name]][!is.na(Heart_outlier[[var_name]]) &             #This part isolates values that are below the
        Heart_outlier[[var_name]] < q_bounds[1]] <- q_bounds[1]                 #lower boundary and replaces them with the lower bound
      Heart_outlier[[var_name]] [!is.na(Heart_outlier[[var_name]]) &            #This part isolates values that are above the upper
        Heart_outlier[[var_name]] > q_bounds[2]] <- q_bounds[2]                 #boundary and replaces them with the upper bound.
    }
  }
#This part calculates the mode of categorical variables.
  get_mode <- function(x) {
    x_clean <- na.omit(x)
    if (length(x_clean) == 0) return(NA)
    ux <- unique(x_clean)
    ux[which.max(tabulate(match(x_clean, ux)))]
  }
#This part imputes the new dataset after addressing the outliers.
  Heart_impute <- Heart_outlier
  valid_continuous <- intersect(continuous_vars, names(Heart_impute))
  for(var_name in valid_continuous) {
    if (sum(is.na(Heart_impute[[var_name]])) > 0) {
      predictors <- valid_continuous[valid_continuous != var_name &
                                       colSums(is.na(Heart_impute[valid_continuous])) == 0]
      if (length(predictors) > 0) {
        formula_str <- paste(var_name, "~", paste(predictors, collapse = "+"))
        complete_rows <- !is.na(Heart_impute[[var_name]])
        lm_model <- lm(as.formula(formula_str), data = Heart_impute[complete_rows, ])
        missing_rows <- is.na(Heart_impute[[var_name]])
        Heart_impute[[var_name]][missing_rows] <- predict(lm_model, newdata = Heart_impute[missing_rows, ])
      } else {
        mean_val <- mean(Heart_impute[[var_name]], na.rm = TRUE)
        Heart_impute[[var_name]][is.na(Heart_impute[[var_name]])] <- mean_val
      }
    }
  }
#This part renders the graph of the imputed dataset:
  output$imputedGraph <- renderPlot({
    req(input$imputedVar)
    
    raw_data <- Heart[[input$imputedVar]]
    clean_data <- Heart_impute[[input$imputedVar]]
  
    if (input$imputedVar %in% continuous_vars) {
      par(mfrow = c(2,2), mar = c(4, 4, 3, 1))
      
      hist(raw_data, col = "darkgray",
           border = "black",
           main = paste("Original Histogram:", input$imputedVar),
           xlab = input$imputedVar)
      hist(clean_data, col = "cadetblue",
           border = "black",
           main = paste("Cleaned Histogram:", input$imputedVar),
           xlab = input$imputedVar)
      
      boxplot(as.numeric(raw_data),
              col = "darkgray",
              border = "black",
              main = paste("Original Boxplot:", input$imputedVar),
              ylab = input$imputedVar)
      boxplot(as.numeric(clean_data),
              col = "plum",
              border = "black",
              main = paste("Cleaned Boxplot:", input$imputedVar),
              ylab = input$imputedVar)
      } else {
        par(mfrow = c(1, 2), mar = c(4, 4, 3, 1))
        raw_table <- table(raw_data, useNA = "ifany")
        if (any(is.na(raw_data))) {
          names(raw_table)[is.na(names(raw_table))] <- "Missing Values"
        }
        
        barplot(raw_table,
                col = "darkgray",
                border = "black",
                main = paste("Original Barplot:", input$imputedVar),
                ylab = "Frequency")
        barplot(table(clean_data),
                col = "bisque",
                border = "black",
                main = paste("Cleaned Barplot:", input$imputedVar),
                ylab = "Frequency")
      }
  })
  
#This part creates the contents for mini-multivariate analysis:
  Heart_clean <- na.omit(Heart)                            #This performs listwise deletion.
  output$multiPlot <- renderPlot({
    Heart_clean$TenYearCHD_Factor <- factor(Heart_clean$TenYearCHD, 
                                            levels = c(0, 1), 
                                            labels = c("No Risk (0)", "CHD Risk (1)"))
    
    ggplot(Heart_clean, aes(x = TenYearCHD_Factor, y = .data[[input$multiVar]], fill = TenYearCHD_Factor)) +
      geom_violin(trim = FALSE, alpha = 0.7) +
      geom_boxplot(width = 0.1, fill = "white", outlier.shape = NA, color = "black") +          #This part adds a mini boxplot inside
      scale_fill_manual(values = c("No Risk (0)" = "#E5F5E0", "CHD Risk (1)" = "#FFCCCC")) +
      labs(title = paste("Distribution Density of", input$multiVar, "by CHD Group"),
           x = "Ten-Year Coronary Heart Disease (CHD) Status", 
           y = input$multiVar) +
      theme_minimal() +
      theme(legend.position = "none",
            plot.title = element_text(face = "bold", size = 14, hjust = 0.5))
  })
#This part creates contents for interpretation panel:
  output$multiInterpretationHTML <- renderUI({
    req(input$multiVar)
    current_variable <- as.character(input$multiVar)
    
    if (current_variable == "totChol") {
      tagList(tags$p(strong("Total Cholesterol by CHD Group")),
              tags$p("WRITE PARAGRAPH HERE."))
    } else if (current_variable == "sysBP") {
      tagList(tags$p(strong("Systolic Blood Pressure by CHD Group")),
              tags$p("WRITE PARAGRAPH HERE."))
    } else if (current_variable == "diaBP") {
      tagList(tags$p(strong("Diastolic Blood Pressure by CHD Group")),
              tags$p("WRITE PARAGRAPH HERE."))
    } else if (current_variable == "Glucose") {
      tagList(tags$p(strong("Blood Glucose Level by CHD Group")), 
              tags$p("WRITE PARAGRAPH HERE."))
    }
  })
}
#=================================================================================================================
# 4. Launching the dashboard.
#=================================================================================================================
shinyApp(ui = ui, server = server)

  
