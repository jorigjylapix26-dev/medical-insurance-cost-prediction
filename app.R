# ============================================================
# DS 501 Case Study 3
# Medical Insurance Cost Prediction
# Author: Jori Gjylapi
#
# An interactive Shiny application demonstrating multiple
# linear regression, interaction effects, exploratory data
# analysis, and predictive model evaluation.
#
# The application follows the six phases of the
# Data Science Project Lifecycle.
#
# Dataset: insurance.csv
# Dependencies: shiny, ggplot2, bslib
# ============================================================

library(shiny)
library(ggplot2)
library(bslib)

# Global visualization theme
theme_set(
  theme_minimal(base_size = 13) +
    theme(
      plot.title = element_text(
        face = "bold",
        color = "#23476A",
        size = 16
      ),
      
      plot.subtitle = element_text(
        color = "#64748B",
        size = 11
      ),
      
      axis.title = element_text(
        face = "bold",
        color = "#334155"
      ),
      
      axis.text = element_text(
        color = "#475569"
      ),
      
      panel.grid.minor = element_blank(),
      
      panel.grid.major = element_line(
        color = "#E5E7EB"
      ),
      
      legend.title = element_text(
        face = "bold"
      ),
      
      legend.position = "bottom",
      
      plot.background = element_rect(
        fill = "white",
        color = NA
      ),
      
      plot.margin = margin(15, 20, 15, 15)
    )
)

# Import and prepare data
insurance <- read.csv("insurance.csv")

insurance$sex <- factor(insurance$sex)
insurance$smoker <- factor(insurance$smoker)
insurance$region <- factor(insurance$region)

insurance <- unique(insurance)

# Numerical variables
numeric_vars <- c(
  "Age" = "age",
  "BMI" = "bmi",
  "Children" = "children",
  "Medical Charges" = "charges"
)

# Categorical variables
categorical_vars <- c(
  "Sex" = "sex",
  "Smoking Status" = "smoker",
  "Region" = "region"
)

# Define exploratory risk groups
insurance$risk_group <- with(
  insurance,
  ifelse(
    smoker == "no",
    "Nonsmoker",
    ifelse(
      bmi < 30,
      "Smoker (BMI < 30)",
      "Smoker (BMI >= 30)"
    )
  )
)

insurance$risk_group <- factor(insurance$risk_group)

# User interface
ui <- navbarPage(
  title = "Medical Insurance Cost Prediction",
  
  theme = bs_theme(
    version = 5,
    bootswatch = "flatly",
    primary = "#23476A",
    base_font = font_google("Inter")
  ),

  header = tags$head(
    tags$style(HTML("
      .tab-content {
        max-width: 1450px;
        margin: 0 auto;
        padding: 20px 24px 40px;
      }

      h2 {
        color: #23476A;
        font-weight: 700;
        margin-top: 24px;
        margin-bottom: 18px;
      }

      h3 {
        color: #23476A;
        font-weight: 600;
        margin-top: 28px;
        margin-bottom: 14px;
      }

      h4 {
        font-weight: 600;
        margin-top: 20px;
      }

      p, li {
        line-height: 1.7;
      }

      p {
        margin-bottom: 14px;
      }

      li {
        margin-bottom: 6px;
      }

      hr {
        margin: 32px 0;
        opacity: 0.18;
      }

      pre {
        background-color: #F5F7FA;
        border: 1px solid #DEE2E6;
        border-radius: 6px;
        padding: 16px;
      }

      .well {
        background-color: #F5F7FA;
        border: 1px solid #DEE2E6;
        border-radius: 8px;
        box-shadow: none;
      }

      .table {
        margin-top: 16px;
        margin-bottom: 24px;
      }

      .navbar-brand {
        font-weight: 600;
      }

      .metric-card {
        background-color: #F5F7FA;
        border: 1px solid #DEE2E6;
        border-radius: 8px;
        padding: 22px;
        margin-bottom: 20px;
        height: 125px;
      }

      .metric-value {
        color: #23476A;
        font-size: 32px;
        font-weight: 700;
      }

      .metric-label {
        color: #64748B;
        font-size: 14px;
      }
    "))
  ),
  
  tabPanel(
    "Overview",
    
    h2("Medical Insurance Cost Prediction"),

    fluidRow(
      
      column(
        3,
        div(
          class = "metric-card",
          div(class = "metric-value",
              format(nrow(insurance), big.mark = ",")),
          div(class = "metric-label",
              "Observations After Cleaning")
        )
      ),
      
      column(
        3,
        div(
          class = "metric-card",
          div(class = "metric-value", "6"),
          div(class = "metric-label",
              "Explanatory Variables")
        )
      ),
      
      column(
        3,
        div(
          class = "metric-card",
          div(class = "metric-value", "85.84%"),
          div(class = "metric-label",
              "Interaction Model Testing R-squared")
        )
      ),
      
      column(
        3,
        div(
          class = "metric-card",
          div(class = "metric-value", "31.71%"),
          div(class = "metric-label",
              "Reduction in Mean Absolute Error")
        )
      )
      
    ),
    
    p(
      style = "font-size: 13px; color: #64748B;",
      "Model performance statistics reflect the original
      baseline and interaction model comparison using
      an 80/20 training and testing split."
    ),
    
    tags$hr(),
    
    h3("Phase 1: Discovery"),
    
    h4("Project Motivation"),
    
    p("Predictive modeling is an important component of
    actuarial science, insurance risk assessment, and
    healthcare financing. This project investigates
    how multiple linear regression can be used to
    model individual medical charges."),
    
    p("As an actuarial mathematics student, I am
  particularly interested in how statistical
  modeling can be used to quantify financial risk,
  estimate expected costs, and identify factors
  associated with differences in insurance related
  expenditures."),
    
    h4("Research Question"),
    
    p("How accurately can simulated individual medical
    charges be predicted using demographic and
    health-related characteristics, and how does
    incorporating interaction effects improve
    predictive performance?"),
    
    h4("Initial Hypothesis"),
    
    p("Age, BMI, and smoking status are expected to
    be associated with medical charges. Including
    multiple explanatory variables is expected to
    improve predictive performance."),
    
    h4("Dataset Description"),
    
    p("The Medical Cost Personal Dataset contains
    1,338 simulated observations and seven variables.
    The dataset was originally created for Brett
    Lantz's Machine Learning with R."),
    
    p("The synthetic nature of the dataset was identified
    after the initial dataset selection. Its implications
    are discussed in the findings and limitations."),
    
    h4("Evaluation Criteria"),
    
    p("Predictive performance is evaluated using mean
    absolute error (MAE), root mean squared error
    (RMSE), and testing R-squared."),
    
    tags$hr(),
    
    h3("Phase 2: Data Preparation"),
    
    p("The dataset was imported into R and examined
    for variable types, missing values, duplicate
    observations, and descriptive statistics."),
    
    h4("Data Cleaning"),
    
    tags$ul(
      tags$li("No missing values were identified."),
      tags$li("One duplicate observation was removed."),
      tags$li("Sex, smoking status, and region were
            converted to categorical factors."),
      tags$li("1,337 observations remained after cleaning.")
    ),
    
    h4("Variable Descriptions"),
    
    tableOutput("variable_description"),
    
    h4("Dataset Preview"),
    
    tableOutput("data_preview")
  ),
  
  tabPanel(
    "Data Exploration",
    
    h2("Phase 3: Model Planning"),
    
    p("Exploratory data analysis was conducted to identify
    relationships between explanatory variables and
    medical charges, investigate potential interaction
    effects, and inform model selection."),
    
    h3("Interactive Data Exploration"),
    
    sidebarLayout(
      
      sidebarPanel(
        
        selectInput(
          "plot_type",
          "Plot Type:",
          choices = c("Histogram", "Scatterplot", "Boxplot")
        ),
        
        selectInput(
          "x_var",
          "X Variable:",
          choices = numeric_vars
        ),
        
        conditionalPanel(
          condition = "input.plot_type != 'Histogram'",
          
          selectInput(
            "y_var",
            "Y Variable:",
            choices = numeric_vars,
            selected = "charges"
          )
        ),
        
        selectInput(
          "color_var",
          "Color By:",
          choices = c(
            "None" = "none",
            "Sex" = "sex",
            "Smoking Status" = "smoker",
            "Region" = "region"
          )
        )
      ),
      
      mainPanel(
        plotOutput("eda_plot", height = "450px")
      )
    ),
    
    tags$hr(),
    
    h3("Key Exploratory Findings"),
    
    h4("Distribution of Medical Charges"),
    
    p("Medical charges exhibit a positively skewed
    distribution, with most observations concentrated
    at lower charges and a smaller number of
    substantially higher charges."),
    
    h4("Age and Medical Charges"),
    
    p("Medical charges generally increase with age.
    However, the observations form several distinct
    strata, suggesting that additional variables
    influence this relationship."),
    
    h4("Smoking Status and BMI"),
    
    p("Smoking status is strongly associated with
    medical charges. Furthermore, the relationship
    between BMI and medical charges appears to differ
    substantially between smokers and nonsmokers.
    This motivates the inclusion of an interaction
    between BMI and smoking status."),
    
    h4("Identification of Cost Strata"),
    
    plotOutput("risk_group_plot", height = "450px"),
    
    p("Grouping observations by smoking status and a
    BMI threshold of 30 reveals three primary cost
    strata."),
    
    tags$ul(
      tags$li("Lower stratum: Nonsmokers."),
      tags$li("Middle stratum: Smokers with a BMI below 30."),
      tags$li("Upper stratum: Smokers with a BMI of at least 30.")
    ),
    
    p("These groups explain much of the separation
    observed in the original age versus medical
    charges scatterplot, although exceptions and
    overlapping observations remain."),
    
    h4("Model Selection"),
    
    p("Multiple linear regression was selected because
  medical charges constitute a continuous numerical
  response variable, making this a supervised
  regression problem rather than a classification
  or clustering problem. Multiple linear regression
  provides an interpretable framework for estimating
  the relationships between medical charges and
  multiple explanatory variables while allowing
  categorical predictors and interaction effects
  to be incorporated into the model."),
    
    p("Two primary model specifications were selected
    for comparison:"),
    
    tags$ul(
      tags$li("Baseline multiple linear regression
            containing all six explanatory variables."),
      
      tags$li("Multiple linear regression containing
            all six explanatory variables and an
            interaction between BMI and smoking status.")
    ),
    
    p("The apparent BMI threshold and nonlinear age
    relationship also suggest opportunities for
    further model refinement.")
    
  ),
  
  tabPanel(
    "Regression Model",

    withMathJax(),
    
    h2("Phase 4: Model Building"),
    
    p("Multiple linear regression is used to estimate
  simulated medical charges as a function of
  demographic and health-related characteristics.
  The controls below allow users to modify the
  model specification and training data proportion."),
    
    h2("Multiple Linear Regression"),
    
    p("Select the explanatory variables and model
    configuration used to predict medical charges."),
    
    sidebarLayout(
      
      sidebarPanel(
        
        checkboxGroupInput(
          "predictors",
          "Select Predictors:",
          choices = c(
            "Age" = "age",
            "Sex" = "sex",
            "BMI" = "bmi",
            "Children" = "children",
            "Smoking Status" = "smoker",
            "Region" = "region"
          ),
          selected = c(
            "age", "sex", "bmi",
            "children", "smoker", "region"
          )
        ),

        sliderInput(
          "train_percent",
          "Training Data Percentage:",
          min = 50,
          max = 90,
          value = 80,
          step = 5
        ),
        
        conditionalPanel(
          condition = "input.predictors &&
                     input.predictors.includes('bmi') &&
                     input.predictors.includes('smoker')",
          
          checkboxInput(
            "interaction",
            "Include BMI-Smoking Interaction",
            value = TRUE
          )
        )
      ),
      
      mainPanel(
        
        h3("Model Formula"),
        verbatimTextOutput("model_formula"),
        
        h3("Training and Testing Data"),
        textOutput("split_info"),
        
        h3("Regression Summary"),
        verbatimTextOutput("model_summary")
      )
    ),

      tags$hr(),
      
      h3("Mathematical Methodology"),
      
      h4("Multiple Linear Regression"),
      
      p("Multiple linear regression models a numerical
    response variable as a linear combination of
    explanatory variables and an error term."),
      
      p("$$Y_i = \\beta_0 + \\sum_{j=1}^{p}
    \\beta_j X_{ij} + \\varepsilon_i$$"),
      
      p("The regression coefficients represent the
    estimated change in the response variable
    associated with a one-unit increase in the
    corresponding predictor, holding other
    predictors constant, in the absence of
    interaction effects."),
      
      h4("Ordinary Least Squares"),
      
      p("The regression coefficients are estimated using
    ordinary least squares (OLS), which minimizes
    the sum of squared differences between observed
    and predicted medical charges."),
      
      p("$$\\hat{\\boldsymbol{\\beta}} =
    \\arg\\min_{\\boldsymbol{\\beta}}
    \\sum_{i=1}^{n}(y_i-\\hat{y}_i)^2$$"),
      
      h4("Baseline Model"),
      
      p("The baseline model includes all six original
    explanatory variables."),
      
      tags$pre(
        "charges ~ age + sex + bmi + children + smoker + region"
      ),
      
      h4("Categorical Variables"),
      
      p("Categorical predictors are represented using
    indicator variables. Each coefficient describes
    an estimated difference relative to a reference
    category, holding other predictors constant."),
      
      p("The reference categories are female,
    nonsmoker, and northeast."),
      
      h4("Interaction Effects"),
      
      p("The exploratory analysis indicated that the
    relationship between BMI and medical charges
    differs between smokers and nonsmokers."),
      
      p("An interaction term allows the estimated
    effect of BMI to depend on smoking status."),
      
      p("$$\\hat{Y} = \\beta_0 + \\beta_1 BMI
    + \\beta_2 S + \\beta_3(BMI \\times S)$$"),
      
      p("Here, S is an indicator variable equal to one
    for smokers and zero for nonsmokers.
    Other predictors are omitted from this
    equation for clarity."),
      
      p("For nonsmokers:"),
      
      p("$$\\frac{\\partial \\hat{Y}}
    {\\partial BMI} = \\beta_1$$"),
      
      p("For smokers:"),
      
      p("$$\\frac{\\partial \\hat{Y}}
    {\\partial BMI} = \\beta_1 + \\beta_3$$"),
      
      h4("Regression Assumptions"),
      
      tags$ul(
        tags$li("Correct specification of the conditional
            mean relationship."),
        
        tags$li("Independence of errors."),
        
        tags$li("Constant variance of errors
            (homoscedasticity)."),
        
        tags$li("No perfect multicollinearity among
            explanatory variables."),
        
        tags$li("Normally distributed errors for exact
            classical statistical inference.")
      ),
      
      p("Residual analysis is used to investigate
    potential violations of these assumptions.
    These assumptions are not guaranteed to hold
    for the selected dataset."),
      
      h4("Training and Testing"),
      
      p("The dataset is randomly divided into training
    and testing subsets. The training subset is used
    to estimate regression coefficients, while the
    testing subset is used to evaluate predictive
    performance on observations not used to fit
    the model.")

  ),
  
  tabPanel(
    "Model Evaluation",
    
    h2("Phase 4: Model Building - Evaluation"),
    
    p("The selected regression model is evaluated using
      observations from the testing dataset that were
      not used to estimate its coefficients."),
    
    h3("Interactive Model Evaluation"),
    
    p("The following metrics and visualizations update
      automatically when the model configuration is
      modified in the Regression Model tab."),
    
    h3("Evaluation Metrics"),
    
    tableOutput("evaluation_metrics"),
    
    fluidRow(
      
      column(
        6,
        h3("Actual vs. Predicted Charges"),
        plotOutput("prediction_plot", height = "400px")
      ),
      
      column(
        6,
        h3("Prediction Error Analysis"),
        plotOutput("residual_plot", height = "400px")
      )
      
    ),
    
    tags$hr(),
    
    h3("Mathematical Definitions of Evaluation Metrics"),
    
    withMathJax(),
    
    h4("Mean Absolute Error (MAE)"),
    
    p("$$MAE = \\frac{1}{n}
      \\sum_{i=1}^{n}|y_i-\\hat{y}_i|$$"),
    
    p("MAE measures the average absolute difference
      between actual and predicted medical charges.
      It is expressed in dollars and provides a
      directly interpretable measure of prediction
      error."),
    
    h4("Root Mean Squared Error (RMSE)"),
    
    p("$$RMSE = \\sqrt{\\frac{1}{n}
      \\sum_{i=1}^{n}(y_i-\\hat{y}_i)^2}$$"),
    
    p("RMSE measures prediction error while assigning
      greater weight to larger errors. Like MAE,
      it is expressed in dollars."),
    
    h4("Coefficient of Determination (R-squared)"),
    
    p("$$R^2 = 1 -
      \\frac{\\sum_{i=1}^{n}(y_i-\\hat{y}_i)^2}
      {\\sum_{i=1}^{n}(y_i-\\bar{y})^2}$$"),
    
    p("Testing R-squared measures predictive performance
      relative to predicting the mean of the testing
      observations. A value closer to one indicates
      better predictive performance, while a negative
      value indicates performance worse than this
      reference prediction."),
    
    tags$hr(),
    
    h3("Baseline and Interaction Model Comparison"),
    
    p("The original analysis compared two regression
      models using an 80 percent training and 20 percent
      testing split with a fixed random seed of 123.
      Both models included all six original predictors."),
    
    tags$table(
      class = "table table-striped table-bordered",
      
      tags$thead(
        tags$tr(
          tags$th("Metric"),
          tags$th("Baseline Model"),
          tags$th("Interaction Model"),
          tags$th("Improvement")
        )
      ),
      
      tags$tbody(
        
        tags$tr(
          tags$td("MAE"),
          tags$td("$3,884.80"),
          tags$td("$2,653.11"),
          tags$td("31.71% reduction")
        ),
        
        tags$tr(
          tags$td("RMSE"),
          tags$td("$5,567.71"),
          tags$td("$4,263.01"),
          tags$td("23.43% reduction")
        ),
        
        tags$tr(
          tags$td("Testing R-squared"),
          tags$td("0.7585"),
          tags$td("0.8584"),
          tags$td("9.99 percentage points")
        )
        
      )
    ),
    
    p("Incorporating the interaction between BMI and
      smoking status improved all three evaluation
      metrics. This supports the exploratory finding
      that the relationship between BMI and medical
      charges differs according to smoking status."),
    
    p("The comparison above documents the original
      experimental results and remains unchanged
      when the interactive model settings are modified."),
    
    tags$hr(),
    
    h3("Diagnostic Analysis"),
    
    h4("Actual vs. Predicted Charges"),
    
    p("Observations closer to the diagonal represent
      more accurate predictions. Observations above
      the diagonal represent overprediction, while
      observations below represent underprediction."),
    
    h4("Prediction Error Analysis"),
    
    p("Prediction errors are calculated as actual
      charges minus predicted charges."),
    
    p("$$e_i = y_i - \\hat{y}_i$$"),
    
    p("Positive errors indicate underprediction,
      while negative errors indicate overprediction."),
    
    p("Ideally, prediction errors should be distributed
      around zero without systematic patterns.
      Curvature or changes in the spread of errors
      may indicate limitations in the model
      specification."),
    
    h4("Remaining Model Limitations"),
    
    p("Although the interaction model substantially
      improves predictive performance, systematic
      patterns remain in the prediction errors."),
    
    tags$ul(
      
      tags$li("The relationship between age and medical
              charges appears to contain nonlinear
              components."),
      
      tags$li("The variance of prediction errors may
              not be constant across predicted charges."),
      
      tags$li("The interaction model does not explicitly
              account for the apparent discontinuity
              at a BMI of 30 among smokers."),
      
      tags$li("Some observations have substantially
              higher charges than the model predicts.")
      
    ),
    
    p("These findings suggest that additional feature
      engineering, nonlinear terms, or alternative
      model specifications could further improve
      predictive performance.")
    
  ),

  tabPanel(
    "Findings and Limitations",
    
    h2("Phase 5: Communicate Results"),
    
    h3("Summary of Findings"),
    
    p("This project investigated the effectiveness of
      multiple linear regression in predicting simulated
      medical charges using demographic and
      health-related characteristics."),
    
    tags$ul(
      tags$li("Age, BMI, and smoking status were
              important predictors of simulated
              medical charges."),
      
      tags$li("Three primary cost strata were identified
              through exploratory analysis."),
      
      tags$li("The relationship between BMI and medical
              charges differed substantially between
              smokers and nonsmokers."),
      
      tags$li("Incorporating a BMI-smoking interaction
              reduced MAE by 31.71 percent and RMSE
              by 23.43 percent."),
      
      tags$li("Testing R-squared increased from
              0.7585 to 0.8584.")
    ),
    
    h3("Research Question and Conclusion"),
    
    p("The results demonstrate that multiple linear
      regression can predict simulated medical charges
      with considerable accuracy and that incorporating
      interaction effects can substantially improve
      predictive performance."),
    
    p("The interaction model performed better than the
      baseline model across all three evaluation
      metrics, supporting the relationships identified
      during exploratory data analysis."),
    
    tags$hr(),
    
    h3("Dataset Provenance and Limitations"),
    
    p("The dataset was initially selected for its
  relevance to actuarial science and suitability
  for multiple linear regression. Although the
  Kaggle repository identified the textbook from
  which the dataset originated, its description
  did not explicitly identify the medical expenditure
  data as simulated. The original textbook was
  subsequently consulted to establish the nature
  of the dataset."),
    
    p("During exploratory analysis and model evaluation,
      unusually distinct cost strata, nonlinear
      relationships, and apparent threshold effects
      raised questions regarding the underlying
      data generation process."),
    
    p("Subsequent investigation identified the dataset
      as a simulated medical expenditure dataset
      originally created for Brett Lantz's textbook,
      Machine Learning with R, using demographic
      statistics from the United States Census Bureau."),
    
    p("Consequently, the regression models approximate
      simulated relationships rather than relationships
      directly observed in actual insurance claims.
      This substantially limits the external validity
      of the findings."),
    
    p("Although the exact data generation procedure
      remains unknown, the dataset may contain
      predetermined mathematical relationships that
      the regression models are attempting to
      approximate."),
    
    p("Nevertheless, the dataset remains suitable for
      demonstrating exploratory data analysis,
      regression modeling, interaction effects,
      predictive evaluation, and interactive
      application development."),
    
    tags$hr(),
    
    h3("Model and Methodological Limitations"),
    
    h4("Model Specification"),
    
    p("Multiple linear regression may not adequately
      capture nonlinear relationships, abrupt threshold
      effects, or more complex interactions between
      explanatory variables."),
    
    h4("Regression Assumptions"),
    
    p("Patterns observed in the prediction errors
      suggest potential violations of the assumptions
      concerning model specification and constant
      error variance."),
    
    h4("Evaluation Methodology"),
    
    p("The reported model comparison was evaluated
      using a single training and testing split.
      Results may vary depending on the observations
      assigned to each subset."),
    
    p("Additionally, examining testing performance
      during iterative model development may influence
      subsequent modeling decisions. An independent
      final testing dataset would provide a stronger
      assessment of generalization performance."),
    
    h4("Generalizability"),
    
    p("Because the dataset is simulated, the reported
      predictive performance cannot establish that
      the models would achieve comparable accuracy
      on actual medical expenditure data."),
    
    tags$hr(),
    
    h3("Future Improvements"),
    
    tags$ul(
      tags$li("Investigate dataset provenance and
              representativeness before beginning
              model development."),
      
      tags$li("Obtain empirically collected medical
              expenditure or insurance claims data."),
      
      tags$li("Introduce nonlinear age terms, such
              as a quadratic age term."),
      
      tags$li("Investigate a BMI threshold indicator
              and its interaction with smoking status."),
      
      tags$li("Use cross-validation and an independent
              final testing dataset."),
      
      tags$li("Compare multiple linear regression
              against alternative predictive models."),
      
      tags$li("Incorporate prediction intervals to
              communicate uncertainty in individual
              predictions.")
    ),
    
    tags$hr(),
    
    h3("Reflection on the Data Science Project Lifecycle"),
    
    p("The discovery of the dataset's synthetic nature
      during later stages of the project demonstrates
      the iterative nature of the Data Science
      Project Lifecycle."),
    
    p("Findings from exploratory analysis and model
      evaluation prompted a reconsideration of
      decisions made during the Discovery phase."),
    
    p("In future projects, greater emphasis would
      be placed on establishing dataset provenance,
      evaluating representativeness, and defining
      evaluation procedures before model development."),
    
    tags$hr(),
    
    h3("References"),
    
    p("Lantz, B. (2013). Machine Learning with R.
      Packt Publishing. Chapter 6.")
    
  ),
  
  tabPanel(
    "Cost Prediction",
    
    h2("Phase 6: Operationalize"),
    
    p("The regression model is operationalized through
  an interactive Shiny application that allows users
  to generate predictions without directly interacting
  with the underlying R code."),
    
    h3("Predict Medical Charges"),
    
    p("Enter an individual's characteristics to estimate
  simulated medical charges using the currently
  selected regression model."),
    
    sidebarLayout(
      
      sidebarPanel(
        
        sliderInput(
          "pred_age",
          "Age:",
          min = 18,
          max = 64,
          value = 35
        ),
        
        radioButtons(
          "pred_sex",
          "Sex:",
          choices = c(
            "Female" = "female",
            "Male" = "male"
          )
        ),
        
        sliderInput(
          "pred_bmi",
          "BMI:",
          min = 15,
          max = 54,
          value = 27.5,
          step = 0.1
        ),
        
        numericInput(
          "pred_children",
          "Number of Children:",
          value = 0,
          min = 0,
          max = 5,
          step = 1
        ),
        
        radioButtons(
          "pred_smoker",
          "Smoking Status:",
          choices = c(
            "No" = "no",
            "Yes" = "yes"
          )
        ),
        
        selectInput(
          "pred_region",
          "Region:",
          choices = c(
            "Northeast" = "northeast",
            "Northwest" = "northwest",
            "Southeast" = "southeast",
            "Southwest" = "southwest"
          )
        )
        
      ),
      
      mainPanel(
        
        h3("Estimated Medical Charges"),
        h1(textOutput("predicted_charge")),
        
        h3("Model Used"),
        verbatimTextOutput("prediction_formula"),
        
        h3("Individual Characteristics"),
        tableOutput("prediction_inputs"),
        
        textOutput("prediction_warning"),
        
        h3("Limitations"),
        
        p("Predictions are generated using a regression model
  trained on simulated medical expenditure data.
  They should not be interpreted as reliable
  estimates of actual medical expenses."),
        
        p("This application is an educational prototype
  and should not be used to determine insurance
  premiums or make healthcare financing decisions."),
        
        p("Individual predictions are point estimates
  and do not currently include prediction intervals.")
        
      )
    ),
    
    tags$hr(),
    
    h3("Application Implementation"),
    
    p("The application was developed using R, Shiny,
      and ggplot2. Shiny's reactive programming
      framework automatically updates the fitted
      regression model, evaluation metrics, and
      individual predictions when users modify
      the model configuration."),
    
    h3("Intended Users"),
    
    p("The application is intended for students,
      educators, and individuals interested in
      understanding regression modeling and
      predictive analytics in an actuarial context."),
    
    h3("Maintenance and Future Deployment"),
    
    p("A production implementation would require
      empirically collected data, independent model
      validation, ongoing performance monitoring,
      and periodic model retraining."),
    
    p("The current implementation demonstrates
      operationalization through an interactive
      educational prototype rather than a
      production-ready insurance pricing system.")
    
  )
)
# Server logic
server <- function(input, output, session) {
  
  # Three-strata exploratory visualization
  output$risk_group_plot <- renderPlot({
    
    ggplot(
      insurance,
      aes(x = age, y = charges, color = risk_group)
    ) +
      geom_point(alpha = 0.6) +
      labs(
        title = "Age vs. Medical Charges by Risk Group",
        x = "Age",
        y = "Medical Charges ($)",
        color = "Risk Group"
      )
    
  })
  
  # Display dataset preview
  output$data_preview <- renderTable({
    head(
      insurance[, names(insurance) != "risk_group"],
      10
    )
  })
  
  # Display variable descriptions
  output$variable_description <- renderTable({
    
    data.frame(
      Variable = c(
        "Age",
        "Sex",
        "BMI",
        "Children",
        "Smoker",
        "Region",
        "Charges"
      ),
      
      Type = c(
        "Numerical",
        "Categorical",
        "Numerical",
        "Numerical",
        "Categorical",
        "Categorical",
        "Numerical"
      ),
      
      Description = c(
        "Age in years",
        "Recorded sex of the individual",
        "Body mass index",
        "Number of dependent children",
        "Smoking status",
        "Geographic region of residence",
        "Simulated medical charges in dollars"
      ),
      
      Role = c(
        rep("Predictor", 6),
        "Response"
      )
    )
    
  })
  
  # Update available X-axis variables
  observeEvent(input$plot_type, {
    
    if (input$plot_type == "Boxplot") {
      
      updateSelectInput(
        session,
        "x_var",
        choices = categorical_vars
      )
      
    } else {
      
      updateSelectInput(
        session,
        "x_var",
        choices = numeric_vars
      )
      
    }
    
  }, ignoreInit = TRUE)
  
  # Generate exploratory data visualization
  output$eda_plot <- renderPlot({
    
    req(input$x_var)
    
    # Verify that the selected variable matches the plot type
    if (input$plot_type == "Boxplot") {
      req(input$x_var %in% categorical_vars)
    } else {
      req(input$x_var %in% numeric_vars)
    }
    
    # Initialize plot
    if (input$plot_type == "Histogram") {
      
      p <- ggplot(
        insurance,
        aes(x = .data[[input$x_var]])
      )
      
    } else {
      
      req(input$y_var)
      
      p <- ggplot(
        insurance,
        aes(
          x = .data[[input$x_var]],
          y = .data[[input$y_var]]
        )
      )
      
    }
    

    
    # Apply color grouping
    if (input$color_var != "none") {
      
      if (input$plot_type == "Scatterplot") {
        
        p <- p + aes(color = .data[[input$color_var]])
        
      } else {
        
        p <- p + aes(fill = .data[[input$color_var]])
        
      }
      
    }
    
    # Add selected plot type
    if (input$plot_type == "Histogram") {
      
      p <- p + geom_histogram(bins = 30, alpha = 0.7)
      
    } else if (input$plot_type == "Scatterplot") {
      
      p <- p + geom_point(alpha = 0.5)
      
    } else {
      
      p <- p + geom_boxplot()
      
    }
    
    # Apply formatting
    p <- p + labs(
      title = input$plot_type,
      x = input$x_var,
      y = if (input$plot_type == "Histogram") {
        "Frequency"
      } else {
        input$y_var
      }
    )
    
    if (input$color_var != "none") {
      if (input$plot_type == "Scatterplot") {
        p <- p + labs(color = input$color_var)
      } else {
        p <- p + labs(fill = input$color_var)
      }
    }
    
    p
    
  })


  
  # Create training and testing datasets
  data_split <- reactive({
    
    set.seed(123)
    
    train_size <- floor(
      nrow(insurance) * input$train_percent / 100
    )
    
    train_index <- sample(
      seq_len(nrow(insurance)),
      size = train_size
    )
    
    list(
      training = insurance[train_index, ],
      testing = insurance[-train_index, ]
    )
    
  })
  
  
  # Construct regression formula
  regression_formula <- reactive({
    
    predictors <- input$predictors
    
    if (length(predictors) == 0) {
      return(as.formula("charges ~ 1"))
    }
    
    if (
      isTRUE(input$interaction) &&
      all(c("bmi", "smoker") %in% predictors)
    ) {
      predictors <- c(predictors, "bmi:smoker")
    }
    
    reformulate(
      termlabels = predictors,
      response = "charges"
    )
    
  })
  
  
  # Fit regression model
  fitted_model <- reactive({
    
    lm(
      formula = regression_formula(),
      data = data_split()$training
    )
    
  })
  
  
  # Display regression formula
  output$model_formula <- renderPrint({
    
    regression_formula()
    
  })
  
  
  # Display training and testing dataset sizes
  output$split_info <- renderText({
    
    paste(
      "Training observations:",
      nrow(data_split()$training),
      "| Testing observations:",
      nrow(data_split()$testing)
    )
    
  })
  
  
  # Display regression summary
  output$model_summary <- renderPrint({
    
    summary(fitted_model())
    
  })
  # Generate predictions on testing data
  evaluation_data <- reactive({
    
    actual <- data_split()$testing$charges
    
    predicted <- predict(
      fitted_model(),
      newdata = data_split()$testing
    )
    
    data.frame(
      Actual = actual,
      Predicted = predicted,
      Residual = actual - predicted
    )
    
  })
  
  
  # Calculate evaluation metrics
  output$evaluation_metrics <- renderTable({
    
    data <- evaluation_data()
    
    mae <- mean(abs(data$Residual))
    
    rmse <- sqrt(mean(data$Residual^2))
    
    sst <- sum(
      (data$Actual - mean(data$Actual))^2
    )
    
    r_squared <- 1 - sum(data$Residual^2) / sst
    
    data.frame(
      Metric = c("MAE", "RMSE", "R-squared"),
      Value = c(
        sprintf("$%.2f", mae),
        sprintf("$%.2f", rmse),
        sprintf("%.4f", r_squared)
      )
    )
    
  })
  
  
  # Actual vs. predicted medical charges
  output$prediction_plot <- renderPlot({
    
    data <- evaluation_data()
    
    limits <- range(c(data$Actual, data$Predicted))
    
    ggplot(
      data,
      aes(x = Actual, y = Predicted)
    ) +
      geom_point(alpha = 0.5) +
      geom_abline(
        intercept = 0,
        slope = 1,
        color = "red",
        linetype = "dashed"
      ) +
      labs(
        x = "Actual Charges ($)",
        y = "Predicted Charges ($)"
      ) +
      coord_equal(
        xlim = limits,
        ylim = limits
      ) 
    
  })
  
  # Prediction error analysis
  output$residual_plot <- renderPlot({
    
    ggplot(
      evaluation_data(),
      aes(x = Predicted, y = Residual)
    ) +
      geom_point(alpha = 0.5) +
      geom_hline(
        yintercept = 0,
        color = "red",
        linetype = "dashed"
      ) +
      labs(
        x = "Predicted Charges ($)",
        y = "Prediction Error ($)"
      )
    
  })
  # Construct individual observation
  individual_data <- reactive({
    
    data.frame(
      age = input$pred_age,
      
      sex = factor(
        input$pred_sex,
        levels = levels(insurance$sex)
      ),
      
      bmi = input$pred_bmi,
      
      children = input$pred_children,
      
      smoker = factor(
        input$pred_smoker,
        levels = levels(insurance$smoker)
      ),
      
      region = factor(
        input$pred_region,
        levels = levels(insurance$region)
      )
    )
    
  })
  
  
  # Calculate predicted medical charges
  individual_prediction <- reactive({
    
    req(input$pred_children)
    
    validate(
      need(
        input$pred_children >= 0 &&
          input$pred_children <= 5 &&
          input$pred_children == floor(input$pred_children),
        "Enter a whole number of children between 0 and 5."
      )
    )
    
    predict(
      fitted_model(),
      newdata = individual_data()
    )
    
  })
  
  
  # Display predicted medical charges
  output$predicted_charge <- renderText({
    
    paste0(
      "$",
      formatC(
        individual_prediction(),
        format = "f",
        digits = 2,
        big.mark = ","
      )
    )
    
  })
  
  
  # Display selected model formula
  output$prediction_formula <- renderPrint({
    
    regression_formula()
    
  })
  
  
  # Display individual characteristics
  output$prediction_inputs <- renderTable({
    
    individual_data()
    
  })
  
  
  # Warn about unrealistic negative predictions
  output$prediction_warning <- renderText({
    
    if (individual_prediction() < 0) {
      
      "Warning: The selected model produced a negative
      prediction. This is a limitation of linear
      regression when modeling medical charges."
      
    } else {
      
      ""
      
    }
    
  })
}

# Launch application
shinyApp(ui = ui, server = server)