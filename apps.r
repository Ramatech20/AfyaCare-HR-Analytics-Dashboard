
# ==========================================================
# AFYACARE MEDICAL GROUP
# HUMAN RESOURCE ANALYTICS DASHBOARD
# VERSION 1.0 - EXECUTIVE OVERVIEW
# ==========================================================

# 1. LOAD REQUIRED PACKAGES
library(shiny)
library(shinydashboard)
library(readxl)
library(dplyr)
library(ggplot2)
library(plotly)
library(DT)
library(scales)

# 2. IMPORT DATA
hr_data <- read_excel("C:/Users/Work/Documents/AfyaCare_HR_Analytics_Case_Study.xlsx", sheet = "Employee_Data")

# Convert categorical variables to factors where appropriate
hr_data <- hr_data %>%
  mutate(
    Department = as.factor(Department),
    Branch = as.factor(Branch),
    Gender = as.factor(Gender),
    Employment_Status = as.factor(Employment_Status),
    Employment_Type = as.factor(Employment_Type)
  )

# 3. DASHBOARD HEADER
header <- dashboardHeader(
  title = "AfyaCare | HR Analytics",
  titleWidth = 280
)

# 4. SIDEBAR
sidebar <- dashboardSidebar(
  width = 280,
  
  sidebarMenu(
    menuItem(
      "Executive Overview",
      tabName = "overview",
      icon = icon("dashboard")
    ),
    
    menuItem(
      "Employee Records",
      tabName = "employees",
      icon = icon("users")
    )
  ),
  
  hr(),
  
  h4("Dashboard Filters", style = "padding-left: 15px;"),
  
  selectInput(
    "department",
    "Department",
    choices = c("All", sort(unique(as.character(hr_data$Department)))),
    selected = "All"
  ),
  
  selectInput(
    "branch",
    "Branch",
    choices = c("All", sort(unique(as.character(hr_data$Branch)))),
    selected = "All"
  ),
  
  selectInput(
    "gender",
    "Gender",
    choices = c("All", sort(unique(as.character(hr_data$Gender)))),
    selected = "All"
  ),
  
  selectInput(
    "employment_type",
    "Employment Type",
    choices = c("All", sort(unique(as.character(hr_data$Employment_Type)))),
    selected = "All"
  ),
  
  selectInput(
    "status",
    "Employment Status",
    choices = c("All", sort(unique(as.character(hr_data$Employment_Status)))),
    selected = "All"
  )
)

# 5. MAIN DASHBOARD BODY
body <- dashboardBody(
  
  tags$head(
    tags$style(HTML("
      .content-wrapper, .right-side {
        background-color: #f4f6f9;
      }

      .main-header .logo {
        background-color: #102a43 !important;
        color: white !important;
        font-weight: bold;
      }

      .main-header .navbar {
        background-color: #102a43 !important;
      }

      .main-sidebar {
        background-color: #183b56;
      }

      .box {
        border-radius: 8px;
        border-top: 3px solid #159a9c;
      }

      .small-box {
        border-radius: 8px;
      }

      .content {
        padding: 20px;
      }
    "))
  ),
  
  tabItems(
    
    # ==========================================
    # TAB 1: EXECUTIVE OVERVIEW
    # ==========================================
    
    tabItem(
      tabName = "overview",
      
      fluidRow(
        box(
          width = 12,
          status = "primary",
          solidHeader = FALSE,
          title = "AfyaCare Human Resource Overview",
          
          p(
            "Monitor workforce composition, employee performance,
            compensation and organizational distribution."
          )
        )
      ),
      
      # KPI CARDS
      fluidRow(
        valueBoxOutput("total_employees", width = 4),
        valueBoxOutput("active_employees", width = 4),
        valueBoxOutput("exited_employees", width = 4)
      ),
      
      fluidRow(
        valueBoxOutput("average_salary", width = 4),
        valueBoxOutput("average_performance", width = 4),
        valueBoxOutput("average_engagement", width = 4)
      ),
      
      # CHARTS
      fluidRow(
        box(
          title = "Active Employees by Department",
          width = 6,
          status = "primary",
          plotlyOutput("department_chart", height = "350px")
        ),
        
        box(
          title = "Employee Distribution by Branch",
          width = 6,
          status = "primary",
          plotlyOutput("branch_chart", height = "350px")
        )
      ),
      
      fluidRow(
        box(
          title = "Average Monthly Salary by Department",
          width = 6,
          status = "primary",
          plotlyOutput("salary_chart", height = "350px")
        ),
        
        box(
          title = "Employment Status Distribution",
          width = 6,
          status = "primary",
          plotlyOutput("status_chart", height = "350px")
        )
      )
    ),
    
    # ==========================================
    # TAB 2: EMPLOYEE RECORDS
    # ==========================================
    
    tabItem(
      tabName = "employees",
      
      fluidRow(
        box(
          title = "Employee Information",
          width = 12,
          status = "primary",
          
          DTOutput("employee_table")
        )
      )
    )
  )
)

# 6. DASHBOARD UI
ui <- dashboardPage(
  header,
  sidebar,
  body,
  skin = "blue"
)

# 7. SERVER LOGIC
server <- function(input, output, session) {
  
  # FILTER DATA
  filtered_data <- reactive({
    
    data <- hr_data
    
    if (input$department != "All") {
      data <- data %>%
        filter(as.character(Department) == input$department)
    }
    
    if (input$branch != "All") {
      data <- data %>%
        filter(as.character(Branch) == input$branch)
    }
    
    if (input$gender != "All") {
      data <- data %>%
        filter(as.character(Gender) == input$gender)
    }
    
    if (input$employment_type != "All") {
      data <- data %>%
        filter(as.character(Employment_Type) == input$employment_type)
    }
    
    if (input$status != "All") {
      data <- data %>%
        filter(as.character(Employment_Status) == input$status)
    }
    
    data
  })
  
  # ACTIVE EMPLOYEES
  active_data <- reactive({
    filtered_data() %>%
      filter(Employment_Status == "Active")
  })
  
  # KPI 1: TOTAL EMPLOYEES
  output$total_employees <- renderValueBox({
    valueBox(
      value = comma(nrow(filtered_data())),
      subtitle = "Total Employee Records",
      icon = icon("users"),
      color = "aqua"
    )
  })
  
  # KPI 2: ACTIVE EMPLOYEES
  output$active_employees <- renderValueBox({
    valueBox(
      value = comma(nrow(active_data())),
      subtitle = "Active Employees",
      icon = icon("user-check"),
      color = "green"
    )
  })
  
  # KPI 3: EXITED EMPLOYEES
  output$exited_employees <- renderValueBox({
    exited <- filtered_data() %>%
      filter(Employment_Status == "Exited") %>%
      nrow()
    
    valueBox(
      value = comma(exited),
      subtitle = "Exited Employees",
      icon = icon("user-times"),
      color = "red"
    )
  })
  
  # KPI 4: AVERAGE SALARY
  output$average_salary <- renderValueBox({
    avg_salary <- mean(
      active_data()$Monthly_Salary_KES,
      na.rm = TRUE
    )
    
    valueBox(
      value = ifelse(
        is.nan(avg_salary),
        "N/A",
        paste0("KES ", comma(round(avg_salary)))
      ),
      subtitle = "Average Monthly Salary",
      icon = icon("money-bill-wave"),
      color = "yellow"
    )
  })
  
  # KPI 5: AVERAGE PERFORMANCE
  output$average_performance <- renderValueBox({
    avg_performance <- mean(
      active_data()$Performance_Rating,
      na.rm = TRUE
    )
    
    valueBox(
      value = ifelse(
        is.nan(avg_performance),
        "N/A",
        round(avg_performance, 2)
      ),
      subtitle = "Average Performance Rating",
      icon = icon("chart-line"),
      color = "purple"
    )
  })
  
  # KPI 6: AVERAGE ENGAGEMENT
  output$average_engagement <- renderValueBox({
    avg_engagement <- mean(
      active_data()$Engagement_Score,
      na.rm = TRUE
    )
    
    valueBox(
      value = ifelse(
        is.nan(avg_engagement),
        "N/A",
        round(avg_engagement, 2)
      ),
      subtitle = "Average Engagement Score",
      icon = icon("heart"),
      color = "teal"
    )
  })
  
  # CHART 1: DEPARTMENT DISTRIBUTION
  output$department_chart <- renderPlotly({
    
    chart_data <- active_data() %>%
      count(Department, name = "Employees") %>%
      arrange(Employees)
    
    p <- ggplot(
      chart_data,
      aes(
        x = reorder(Department, Employees),
        y = Employees,
        text = paste(
          "Department:", Department,
          "<br>Employees:", Employees
        )
      )
    ) +
      geom_col(fill = "#159a9c", width = 0.7) +
      coord_flip() +
      labs(x = NULL, y = "Number of Employees") +
      theme_minimal(base_size = 12)
    
    ggplotly(p, tooltip = "text")
  })
  
  # CHART 2: BRANCH DISTRIBUTION
  output$branch_chart <- renderPlotly({
    
    chart_data <- active_data() %>%
      count(Branch, name = "Employees")
    
    p <- ggplot(
      chart_data,
      aes(
        x = reorder(Branch, Employees),
        y = Employees,
        text = paste(
          "Branch:", Branch,
          "<br>Employees:", Employees
        )
      )
    ) +
      geom_col(fill = "#2874a6", width = 0.7) +
      coord_flip() +
      labs(x = NULL, y = "Number of Employees") +
      theme_minimal(base_size = 12)
    
    ggplotly(p, tooltip = "text")
  })
  
  # CHART 3: SALARY BY DEPARTMENT
  output$salary_chart <- renderPlotly({
    
    chart_data <- active_data() %>%
      group_by(Department) %>%
      summarise(
        Average_Salary = mean(
          Monthly_Salary_KES,
          na.rm = TRUE
        ),
        .groups = "drop"
      ) %>%
      arrange(Average_Salary)
    
    p <- ggplot(
      chart_data,
      aes(
        x = reorder(Department, Average_Salary),
        y = Average_Salary,
        text = paste(
          "Department:", Department,
          "<br>Average Salary: KES",
          comma(round(Average_Salary))
        )
      )
    ) +
      geom_col(fill = "#7451a6", width = 0.7) +
      coord_flip() +
      scale_y_continuous(labels = comma) +
      labs(x = NULL, y = "Average Monthly Salary (KES)") +
      theme_minimal(base_size = 12)
    
    ggplotly(p, tooltip = "text")
  })
  
  # CHART 4: EMPLOYMENT STATUS
  output$status_chart <- renderPlotly({
    
    chart_data <- filtered_data() %>%
      count(Employment_Status, name = "Employees")
    
    plot_ly(
      chart_data,
      labels = ~Employment_Status,
      values = ~Employees,
      type = "pie",
      hole = 0.55,
      textinfo = "label+percent",
      marker = list(
        colors = c("#159a9c", "#e76f51")
      )
    ) %>%
      layout(showlegend = TRUE)
  })
  
  # EMPLOYEE DATA TABLE
  output$employee_table <- renderDT({
    
    datatable(
      filtered_data() %>%
        select(
          Employee_ID,
          Gender,
          Age,
          Department,
          Job_Title,
          Branch,
          Employment_Type,
          Monthly_Salary_KES,
          Performance_Rating,
          Employment_Status
        ),
      options = list(
        pageLength = 10,
        scrollX = TRUE,
        searching = TRUE
      ),
      filter = "top",
      rownames = FALSE
    )
    
  })
  
}

# 8. RUN APPLICATION
shinyApp(ui = ui, server = server)
