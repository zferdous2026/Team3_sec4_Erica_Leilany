
# ==========================================================
# SCREEN TIME AND MENTAL HEALTH - SHINY APP
# ==========================================================
# Files needed in your Posit Workbench project:
#   shinyapp.R
#   screentimementalhealth.csv
#   www/IMG_0490.jpg
#   www/IMG_4356.JPG
# ==========================================================
          
library(shiny)
library(readr)
library(dplyr)
library(ggplot2)

DATASET_NAME <- "Screentime v Mental Health Dataset"
DATASET_SOURCE <- " Harvard Dataset (NSCH 2020 Survey) – https://dataverse.harvard.edu/file.xhtml?fileId=7226014&version=1.1"

# ==========================================================
# TEAM
# ==========================================================


team <- data.frame(
  name = c("Leilany Calderon", "Ericka Aliaga"),
  role = c("Junior Neuroscience Major at Washington and Lee University ", "Junior Neuroscience Major at Washington and Lee University"),
  skills = c(
    "R basics, data cleaning, statistics, Shiny design, GitHub, Posit Workbench, Research, writing, presentation",
    "R basics, data cleaning, statistics, Shiny design, GitHub, Posit Workbench, Research, writing, presentation"
  ),
  photo = c("member1.jpg", "member2.jpg"),
  stringsAsFactors = FALSE
) 



ACKNOWLEDGMENTS <- c(
  "Our instructor Dr.Ferdous, for the Shiny App Project Toolkit and feedback.",
  "The researchers and agency that collected and published the screen time and mental health data. (Harvard Dataverse)",
  "Posit Workbench and GitHub, which hosted our code and teamwork.",
  "The R community: shiny, readr, dplyr, and ggplot2 package authors.",
  "An AI assistant (Claude Free(Anthropics Sonnet model- Sonnet 5.5), ChatGPT Free(GPT-5.6 Luna)) helped us come up with a template code and text; our team wrote the text, reviewed and added to the template, and edited it."
)

# ==========================================================
# DATA
# ==========================================================

data <- read_csv("screentimementalhealth.csv", show_col_types = FALSE)

data <- data %>%
  mutate(across(where(is.character), ~ trimws(.x))) %>%
  filter(!if_all(everything(), is.na)) %>%
  mutate(
    `Age (Years)` = parse_number(as.character(`Age (Years)`)),
    Screentime = factor(
      Screentime,
      levels = c(
        "Less than 1 hour",
        "1 hour",
        "2 hours",
        "3 hours",
        "4 or more hours"
      )
    )
  )

hours_map <- c(
  "Less than 1 hour" = 0.5,
  "1 hour" = 1,
  "2 hours" = 2,
  "3 hours" = 3,
  "4 or more hours" = 4
)
age_group_of <- function(age) {
  case_when(
    is.na(age) ~ NA_character_,
    age >= 0 & age <= 5 ~ "Preschool",
    age >= 6 & age <= 10 ~ "Young Children",
    age >= 11 & age <= 13 ~ "Older Children",
    age >= 14 & age <= 17 ~ "Adolescents",
    TRUE ~ NA_character_
  )
}
age_levels <- c(
  "Preschool",
  "Young Children",
  "Older Children",
  "Adolescents"
)

data <- data %>%
  mutate(
    Age_Group = factor(
      age_group_of(`Age (Years)`),
      levels = age_levels
    ),
    Hours_Num = unname(hours_map[as.character(Screentime)]),
    Over_2_Hours = factor(
      ifelse(Hours_Num > 2, "More than 2 hours", "2 hours or less"),
      levels = c("2 hours or less", "More than 2 hours")
    ),
    Needs_Tx = as.integer(
      `Mental Health Treatment` == "Needs Treatment"
    )
  )

# ==========================================================
# STATISTICAL ANALYSIS
# ==========================================================

tab_scr <- table(
  data$Screentime,
  data$`Mental Health Treatment`
)

# Chi-square test
chisq <- suppressWarnings(
  tryCatch(
    chisq.test(tab_scr),
    error = function(e) NULL
  )
)

# Cramer's V
n_tab <- sum(tab_scr)

cramers_v <- if (
  !is.null(chisq) &&
  n_tab > 0 &&
  min(dim(tab_scr)) > 1
) {
  sqrt(
    as.numeric(chisq$statistic) /
      (n_tab * (min(dim(tab_scr)) - 1))
  )
} else {
  NA_real_
}

# Trend test
trend <- NULL

if (
  "Needs Treatment" %in% colnames(tab_scr) &&
  nrow(tab_scr) > 1
) {
  trend <- tryCatch(
    prop.trend.test(
      x = tab_scr[, "Needs Treatment"],
      n = rowSums(tab_scr)
    ),
    error = function(e) NULL
  )
}

model_df <- data %>%
  filter(
    !is.na(Hours_Num),
    !is.na(Needs_Tx),
    !is.na(Age_Group),
    !is.na(Sex)
  ) %>%
  mutate(
    Age_Group = droplevels(Age_Group),
    Sex = droplevels(factor(Sex))
  )

# Logistic regression
fit <- NULL

if (
  nrow(model_df) > 0 &&
  length(unique(model_df$Needs_Tx)) == 2 &&
  nlevels(model_df$Age_Group) > 1 &&
  nlevels(model_df$Sex) > 1
) {
  fit <- tryCatch(
    glm(
      Needs_Tx ~ Hours_Num + Age_Group + Sex,
      data = model_df,
      family = binomial
    ),
    error = function(e) NULL
  )
}

# Odds ratio table
or_table <- if (!is.null(fit)) {
  
  local({
    co <- summary(fit)$coefficients
    ci <- suppressMessages(exp(confint.default(fit)))
    
    result <- data.frame(
      Term = rownames(co),
      `Odds Ratio` = sprintf("%.2f", exp(co[, "Estimate"])),
      `95% CI` = sprintf("%.2f to %.2f", ci[, 1], ci[, 2]),
      `p-value` = ifelse(
        co[, "Pr(>|z|)"] < 0.001,
        "< 0.001",
        sprintf("%.3f", co[, "Pr(>|z|)"])
      ),
      check.names = FALSE
    )
    
    result$Term <- gsub(
      "Hours_Num",
      "Screen time (per extra hour)",
      result$Term
    )
    
    result$Term <- gsub(
      "Age_Group",
      "Age group: ",
      result$Term
    )
    
    result$Term <- gsub(
      "Sex",
      "Sex: ",
      result$Term
    )
    
    result[result$Term != "(Intercept)", ]
  })
  
} else {
  data.frame(
    Term = "Model unavailable",
    `Odds Ratio` = "N/A",
    `95% CI` = "N/A",
    `p-value` = "N/A",
    check.names = FALSE
  )
}

fmt_p <- function(p) {
  ifelse(p < 0.001, "< 0.001", sprintf("%.3f", p))
}

pct <- function(x) {
  paste0(round(100 * x, 1), "%")
}

# ==========================================================
# HELPERS
# ==========================================================

visit_file <- "visit_counter.txt"

bump_visits <- function() {
  n <- suppressWarnings(
    tryCatch(
      as.integer(readLines(visit_file, warn = FALSE)[1]),
      error = function(e) 0L
    )
  )
  
  if (length(n) == 0 || is.na(n)) {
    n <- 0L
  }
  
  n <- n + 1L
  
  tryCatch(
    writeLines(as.character(n), visit_file),
    error = function(e) NULL
  )
  
  n
}

tile <- function(title, value, sub = NULL) {
  div(
    class = "tile",
    div(class = "tile-title", title),
    div(class = "tile-value", value),
    if (!is.null(sub)) {
      div(class = "tile-sub", sub)
    }
  )
}

tile_row <- function(...) {
  tiles <- list(...)
  
  fluidRow(
    lapply(
      tiles,
      function(t) column(12 / length(tiles), t)
    )
  )
}

rate_by <- function(df, grp) {
  df %>%
    filter(
      !is.na(.data[[grp]]),
      !is.na(Needs_Tx)
    ) %>%
    group_by(.data[[grp]]) %>%
    summarise(
      rate = mean(Needs_Tx),
      n = n(),
      .groups = "drop"
    ) %>%
    rename(group = 1)
}

team_card <- function(i) {
  m <- team[i, ]
  
  photo = c("member1.jpg", "member2.jpg")
  
  role = c("Neuroscience Major", "Neuroscience Major")
  
  skills <- trimws(strsplit(as.character(m$skills), ",")[[1]])
  
  div(
    class = "member",
    
    tags$img(
      src = as.character(m$photo),
      class = "member-photo",
      alt = as.character(m$name)
    ),
    
    div(class = "member-name", as.character(m$name)),
    div(class = "member-role", as.character(m$role)),
    
    div(
      lapply(
        skills,
        function(s) span(class = "skill", s)
      )
    )
  )
}


graph_description <- function(...) {
  div(
    class = "desc",
    p(paste(..., sep = " "))
  )
}

stacked_plot <- function(df, xvar, fillvar, title, xlab, filllab) {
  df %>%
    filter(
      !is.na(.data[[xvar]]),
      !is.na(.data[[fillvar]])
    ) %>%
    ggplot(
      aes(
        x = .data[[xvar]],
        fill = .data[[fillvar]]
      )
    ) +
    geom_bar(position = "fill") +
    scale_y_continuous(labels = scales::percent) +
    scale_fill_brewer(palette = "Set2") +
    labs(
      title = title,
      x = xlab,
      y = "Percentage of Children",
      fill = filllab
    ) +
    app_theme()
}

# ==========================================================
# GRAPH THEME
# ==========================================================

app_theme <- function() {
  theme_minimal(base_size = 14) +
    theme(
      plot.title = element_text(
        face = "bold",
        size = 17,
        color = "#403653"
      ),
      plot.subtitle = element_text(
        color = "#77717F",
        size = 11
      ),
      axis.title = element_text(
        face = "bold",
        color = "#514A5C"
      ),
      axis.text = element_text(color = "#625C6B"),
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(color = "#EAE6EF"),
      legend.title = element_text(face = "bold"),
      legend.position = "bottom",
      plot.margin = margin(15, 15, 15, 15)
    )
}

# ==========================================================
# KEY STATISTICS TEXT
# ==========================================================

keystats_text <- sprintf(
  "N = %s | Needs treatment: %s | Chi-square p %s | Cramer's V = %.2f",
  format(nrow(data), big.mark = ","),
  pct(mean(data$Needs_Tx, na.rm = TRUE)),
  if (!is.null(chisq)) {
    ifelse(
      chisq$p.value < 0.001,
      "< 0.001",
      sprintf("= %.3f", chisq$p.value)
    )
  } else {
    "N/A"
  },
  cramers_v
)

# ==========================================================
# USER INTERFACE
# ==========================================================

ui <- navbarPage(
  title = "Screen Time & Mental Health",
  id = "main_nav",
  
  header = tagList(
    tags$head(
      tags$style(
        HTML("
          body {
            background-color: #F8F7FA;
            font-family: Arial, sans-serif;
          }

          .navbar {
            background-color: white;
            border-bottom: 1px solid #E8E3ED;
          }

          .navbar-default .navbar-brand {
            color: #514466;
            font-weight: bold;
          }

          .navbar-default .navbar-nav > li > a {
            color: #625C6B;
          }

          .navbar-default .navbar-nav > .active > a {
            background-color: #EAE4F2;
            color: #514466;
          }

          .tab-content {
            padding: 25px;
          }

          h2, h3, h4 {
            color: #514466;
            font-weight: bold;
          }

          p, li {
            color: #625C6B;
            line-height: 1.6;
          }

          .panel-box {
            background: white;
            border: 1px solid #EAE6EF;
            border-radius: 12px;
            padding: 20px;
            box-shadow: 0 2px 8px rgba(0,0,0,0.04);
            margin-bottom: 20px;
          }

          .hero {
            background: linear-gradient(120deg, #EAE4F2, #E4F1EC);
            padding: 30px;
            border-radius: 14px;
            margin-bottom: 25px;
          }

          .hero-meta {
            margin-top: 12px;
            color: #514466;
          }

          .badge-pill {
            display: inline-block;
            background: white;
            border: 1px solid #D9D2E3;
            border-radius: 20px;
            padding: 4px 14px;
            margin: 4px 6px 0 0;
            font-size: 13px;
            color: #514466;
          }

          .keystats {
            position: fixed;
            top: 10px;
            right: 18px;
            z-index: 1100;
            background: #514466;
            color: white;
            border-radius: 8px;
            padding: 6px 12px;
            font-size: 12px;
            max-width: 46vw;
          }

          @media (max-width: 1250px) {
            .keystats {
              display: none;
            }
          }

          .tile {
            background: white;
            border: 1px solid #EAE6EF;
            border-radius: 12px;
            padding: 14px 16px;
            margin-bottom: 15px;
            border-left: 5px solid #B9A4D6;
          }

          .tile-title {
            font-size: 12px;
            text-transform: uppercase;
            letter-spacing: .5px;
            color: #77717F;
          }

          .tile-value {
            font-size: 26px;
            font-weight: bold;
            color: #403653;
          }

          .tile-sub {
            font-size: 12px;
            color: #77717F;
          }

          .desc {
            background: #F1EEF6;
            border-radius: 10px;
            padding: 8px 16px;
            margin: 10px 0 15px 0;
          }

          .member {
            display: inline-block;
            width: 220px;
            text-align: center;
            vertical-align: top;
            margin: 10px 14px;
          }

          .member-photo {
            width: 110px;
            height: 110px;
            border-radius: 50%;
            object-fit: cover;
            border: 3px solid #B9A4D6;
          }

          .member-initials {
            display: flex;
            align-items: center;
            justify-content: center;
            background: #EAE4F2;
            color: #514466;
            font-size: 34px;
            font-weight: bold;
            margin: 0 auto;
          }

          img.member-photo {
            display: block;
            margin: 0 auto;
          }

          .member-name {
            font-weight: bold;
            color: #403653;
            margin-top: 8px;
          }

          .member-role {
            color: #77717F;
            font-size: 13px;
            margin-bottom: 4px;
          }

          .skill {
            display: inline-block;
            background: #E4F1EC;
            color: #3F6B5C;
            border-radius: 12px;
            padding: 2px 10px;
            margin: 2px;
            font-size: 12px;
          }

          .risk-number {
            font-size: 64px;
            font-weight: bold;
            text-align: center;
          }

          .risk-bar-bg {
            background: #EAE6EF;
            border-radius: 12px;
            height: 26px;
            overflow: hidden;
          }

          .risk-bar {
            height: 26px;
            border-radius: 12px;
          }

          .warn-box {
            background: #FDECEC;
            border: 2px solid #D9534F;
            border-radius: 12px;
            padding: 16px;
            margin-top: 15px;
          }

          .warn-box h4 {
            color: #B52B27;
            margin-top: 0;
          }

          .ok-box {
            background: #E8F5EE;
            border: 2px solid #5CB88A;
            border-radius: 12px;
            padding: 16px;
            margin-top: 15px;
          }

          table {
            background-color: white;
          }

          .ref li {
            margin-bottom: 8px;
          }
        ")
      )
    ),
    div(class = "keystats", keystats_text)
  ),
  
  
  # ========================================================
  # HOME PAGE
  # ========================================================
  
  tabPanel(
    "Home",
    
    div(
      class = "hero",
      
      h2("Screen Time and Mental Health in Children"),
      
      p(
        "This project examines the relationship between children's daily screen time and mental health treatment."
      ),
      
      div(
        class = "hero-meta",
        
        strong("Dataset: "),
        DATASET_NAME,
        br(),
        
        strong("Source: "),
        DATASET_SOURCE,
        br(),
        
        strong("Records: "),
        format(nrow(data), big.mark = ","),
        " children, ages 0 to 17",
        br(),
        
        span(
          class = "badge-pill",
          "Times this app has been opened: ",
          strong(textOutput("visits", inline = TRUE))
        )
      )
    ),
    
    uiOutput("home_tiles"),
    
    # RISK CALCULATOR ON HOME PAGE
    
    div(
      class = "panel-box",
      
      h3("Screen Time Risk Calculator"),
      
      p(
        "Enter a child's screen time, age, and sex to see an estimate based on the logistic regression model in this dataset."
      ),
      
      fluidRow(
        
        column(
          5,
          
          sliderInput(
            "hours",
            "Hours per day in front of screens",
            min = 0,
            max = 12,
            value = 2,
            step = 0.5
          ),
          
          numericInput(
            "hours_num",
            "Or type the hours here",
            value = 2,
            min = 0,
            max = 24,
            step = 0.5
          ),
          
          sliderInput(
            "age",
            "Age (years)",
            min = 0,
            max = 17,
            value = 10,
            step = 1
          ),
          
          radioButtons(
            "sex",
            "Sex",
            choices = c("Female", "Male"),
            inline = TRUE
          ),
          
          p(
            style = "font-size:12px;",
            "Our data records screen time up to '4 or more hours', so any value above 4 hours is treated as the 4+ category."
          )
        ),
        
        column(
          7,
          uiOutput("risk_display")
        )
      )
    ),
    
    div(
      class = "panel-box",
      
      h3("Meet the Team"),
      
      lapply(seq_len(nrow(team)), team_card)
    ),
    
    div(
      class = "panel-box",
      
      h3("Project Question"),
      
      p(
        "Is the amount of daily screen time related to whether a child needs mental health treatment?"
      ),
      
      h3("What Opportunity Are We Looking For?"),
      
      p(
        "We are looking for opportunities in data analysis, public health research, and health-technology roles where we can turn real survey data into clear, honest visuals that help families, schools, and clinicians make informed decisions. This project shows that we can clean data, run statistical tests, build interactive tools, and explain results responsibly."
      ),
      
      h3("What Does Screen Time Mean?"),
      
      p(
        "Screen time is the amount of time a child spends using screens such as televisions, phones, tablets, computers, and video games. In this dataset it is recorded in five daily categories: less than 1 hour, 1 hour, 2 hours, 3 hours, and 4 or more hours."
      ),
      
      h3("What Does Mental Health Treatment Mean?"),
      
      p(
        "In this dataset, 'Mental Health Treatment' records whether a child is classified as needing treatment or not needing treatment for a mental health condition. It is a classification in the data, not a diagnosis. Treatment can include counseling, therapy, or medication provided by a qualified professional."
      ),
      
      h3("Important Note"),
      
      p(
        strong("This data shows associations, not causes. "),
        "A pattern between screen time and treatment does not prove that screens cause mental health problems. Age, family circumstances, and other factors can also play a role."
      )
    )
  ),
  
  # ========================================================
  # SCREEN TIME
  # ========================================================
  
  tabPanel(
    "Screen Time",
    
    h3("How Much Screen Time Do Children Get?"),
    
    graph_description(
      "This bar chart counts how many children fall into each daily screen time category.",
      "The largest group is children with 4 or more hours, closely followed by 2 hours.",
      "These counts describe who is in this dataset, so they should not be read as national totals."
    ),
    
    uiOutput("tiles1"),
    
    div(
      class = "panel-box",
      plotOutput("graph1")
    )
  ),
  
  # ========================================================
  # TREATMENT BY SCREEN TIME
  # ========================================================
  tabPanel(
    "Treatment by Screen Time",
    h3("Mental Health Treatment by Screen Time"),
    graph_description(
      "This graph compares the percentage of children in each screen time category.",
      "Children are separated into two groups: those who need mental health treatment and those who do not need treatment.",
      "The percentages allow us to compare screen time patterns between the two groups."
    ),
    uiOutput("tiles2"),
    div(
      class = "panel-box",
      plotOutput("graph2", height = "500px")
    )
  ),
  # ========================================================
  # TREATMENT NOT RECEIVED
  # ========================================================
  tabPanel(
    "Treatment Not Received",
    h3("Treatment Received vs. Not Received by Screen Time"),
    graph_description(
      "This graph compares screen time among children who received mental health treatment and those who did not receive treatment.",
      "The percentages are calculated separately within each treatment-receipt group.",
      "This allows us to compare screen time patterns between the two groups."
    ),
    uiOutput("tiles3"),
    div(
      class = "panel-box",
      plotOutput("graph3", height = "500px")
    )
  ),
  
  # ========================================================
  # AGE DISTRIBUTION
  # ========================================================
  
  tabPanel(
    "Age Distribution",
    
    h3("Children by Age Group"),
    
    graph_description(
      "This bar graph shows the number of children in each age group.",
      "Children are divided into four developmental stages: Preschool (ages 0-5), Young Children (ages 6-10), Older Children (ages 11-13), and Adolescents (ages 14-17).",
      "The different colors make it easier to compare the number of children in each age category."
    ),
    
    uiOutput("tiles4"),
    
    div(
      class = "panel-box",
      plotOutput("graph4", height = "450px")
    )
  ),
  # ========================================================
  # SCREEN TIME BY SEX
  # ========================================================
  tabPanel(
    "Screen Time by Sex",
    
    h3("Screen Time Patterns by Sex"),
    
    graph_description(
      "This chart compares the share of boys and girls within each screen time category."
    ),
    
    uiOutput("tiles5"),
    
    div(
      class = "panel-box",
      plotOutput("graph5")
    )
  ),
  
  # ========================================================
  # TREATMENT BY AGE GROUP
  # ========================================================
  
  tabPanel(
    "Treatment by Age Group",
    
    h3("Mental Health Treatment Across Age Groups"),
    
    graph_description(
      "This chart shows the share of children needing treatment in each age group: Preschool (0-5), Young Children (6-10), Older Children (11-13), and Adolescents (14-17).",
      "Because screen time also rises with age, this chart helps explain part of the screen time pattern."
    ),
    
    uiOutput("tiles6"),
    
    div(
      class = "panel-box",
      plotOutput("graph6")
    )
  ),
  
  # ========================================================
  # OVER 2 HOURS
  # ========================================================
  
  tabPanel(
    "Over 2 Hours",
    
    h3("Screen Time Above 2 Hours per Day"),
    
    graph_description(
      "We created a new column, Over_2_Hours, that marks whether a child's daily screen time is more than 2 hours.",
      "This is an association in survey data and does not show that extra screen time caused the difference."
    ),
    
    uiOutput("tiles7"),
    
    div(
      class = "panel-box",
      plotOutput("graph7")
    )
  ),
  
  # ========================================================
  # STATISTICAL ANALYSIS
  # ========================================================
  
  tabPanel(
    "Statistical Analysis",
    
    h3("Statistical Analysis"),
    
    p(
      "These tests ask whether the pattern between screen time and treatment is larger than we would expect by chance."
    ),
    
    uiOutput("stat_tiles"),
    
    div(
      class = "panel-box",
      
      h4("Treatment rate by screen time"),
      
      tableOutput("rate_table")
    ),
    
    div(
      class = "panel-box",
      
      h4("Tests of association"),
      
      tableOutput("test_table"),
      
      p(
        "Chi-square tests whether screen time and treatment are independent. The trend test asks whether the treatment rate rises steadily as screen time increases. Cramer's V measures strength from 0 (none) to 1 (perfect). With very large samples, tiny effects can still be statistically significant, so effect size matters too."
      )
    ),
    
    div(
      class = "panel-box",
      
      h4("Logistic regression (adjusted for age group and sex)"),
      
      tableOutput("or_table"),
      
      p(
        "An odds ratio above 1 means higher odds of being classified as needing treatment. The screen time row shows the change for each extra hour of daily screen time while holding age group and sex constant. Hours use 0.5, 1, 2, 3, and 4 for the five categories (4 means '4 or more')."
      )
    )
  ),
  
  # ========================================================
  # MENTAL HEALTH IMPACT
  # ========================================================
  
  tabPanel(
    "Mental Health Impact",
    
    h3("What Is the Impact of Screen Time on Mental Health?"),
    
    div(
      class = "panel-box",
      
      h4("What recent research says"),
      
      tags$ul(
        
        tags$li(
          "A 2025 meta-analysis of 132 longitudinal studies (over 290,000 children) found a two-way relationship: more screen use predicted later emotional and behavior problems, and children with such problems also tended to use screens more over time [1]."
        ),
        
        tags$li(
          "A meta-analysis of studies during the COVID-19 pandemic found small positive correlations of about 0.16 to 0.18 between screen time and anxiety or depression in children and adolescents [2]."
        ),
        
        tags$li(
          "A 2023 critical review concluded that screen media activity is linked to anxiety and depression, with small average effects, mixed findings, and some evidence that girls show stronger associations [3]."
        ),
        
        tags$li(
          "A 2025 UK/Scotland rapid evidence review of 141 sources reported associations between screen exposure and emotional symptoms, attention difficulties, and physical health outcomes, though the mechanisms are not well understood [4]."
        ),
        
        tags$li(
          "Screens can also cut into sleep, and poor sleep is itself linked to worse mood and attention [5]."
        ),
        
        tags$li(
          "Not all screen use is equal: social media and gaming tend to show stronger links than educational or social video-calling use [1, 3]."
        )
      ),
      
      h4("What this means for our data"),
      
      p(
        "In our dataset, the share of children classified as needing treatment rises across screen time categories. Part of this pattern may be explained by age, since older children both use screens more and are more often classified as needing treatment. The relationship remains after adjusting for age and sex in the logistic regression, but the data cannot tell us which way the cause runs."
      )
    ),
    
    div(
      class = "warn-box",
      
      h4("Check with your physician if needed"),
      
      p(
        "If a child has ongoing sadness, worry, trouble sleeping, loss of interest, or changes in behavior, talk with a pediatrician or mental health professional. This app is for education only and cannot diagnose anyone. If you or someone you know is in crisis in the U.S., call or text 988 (Suicide & Crisis Lifeline)."
      )
    )
  ),
  
  # ========================================================
  # DATA
  # ========================================================
  
  tabPanel(
    "Data",
    
    h3("Dataset Preview"),
    
    p(
      "The first 20 rows of the cleaned dataset, including our new Over_2_Hours column."
    ),
    
    div(
      class = "panel-box",
      tableOutput("data_table")
    )
  ),
  
  # ========================================================
  # ACKNOWLEDGMENTS AND REFERENCES
  # ========================================================
  
  tabPanel(
    "Acknowledgments & References",
    
    h3("Acknowledgments"),
    
    div(
      class = "panel-box",
      tags$ul(lapply(ACKNOWLEDGMENTS, tags$li))
    ),
    
    h3("References"),
    
    div(
      class = "panel-box ref",
      
      tags$ol(
        
        tags$li(
          "Vasconcellos, D., et al. (2025). Electronic screen use and children's socioemotional problems: A systematic review and meta-analysis of longitudinal studies. Psychological Bulletin, 151(5), 513-543. https://doi.org/10.1037/bul0000468"
        ),
        
        tags$li(
          "Screen time, child depression, and anxiety during the COVID-19 pandemic: Systematic review and meta-analysis. JMIR Pediatrics and Parenting. https://doi.org/10.2196/83228"
        ),
        
        tags$li(
          "Paulus, M. P., Zhao, Y., Potenza, M. N., Aupperle, R. L., Bagot, K. S., & Tapert, S. F. (2023). Screen media activity in youth: A critical review of mental health and neuroscience findings. Journal of Mood & Anxiety Disorders. (PMC10624397)"
        ),
        
        tags$li(
          "Scottish Government. Impacts of digital media use on children and young people's mental health and wellbeing: Evidence review. https://www.gov.scot/publications/impacts-digital-media-use-children-young-peoples-mental-health-wellbeing-evidence-review/"
        ),
        
        tags$li(
          "Hale, L., & Guan, S. (2015). Screen time and sleep among school-aged children and adolescents: A systematic review. Sleep Medicine Reviews, 21, 50-58."
        ),
        
        tags$li(
          "Twenge, J. M., & Campbell, W. K. (2018). Associations between screen time and lower psychological well-being among children and adolescents. Preventive Medicine Reports, 12, 271-283."
        ),
        
        tags$li(
          "Orben, A., & Przybylski, A. K. (2019). The association between adolescent well-being and digital technology use. Nature Human Behaviour, 3, 173-182."
        ),
        
        tags$li(
          "Tang, S., Werner-Seidler, A., Torok, M., Mackinnon, A. J., & Christensen, H. (2021). The relationship between screen time and mental health in young people: A systematic review of longitudinal studies. Clinical Psychology Review, 86, 102021."
        ),
        
        tags$li(
          "Council on Communications and Media (2016). Media and young minds. Pediatrics, 138(5), e20162591."
        ),
        
        tags$li(   
          "Agresti, A. (2013). Categorical Data Analysis (3rd ed.). Wiley."
        ),
        
        tags$li(
          "Chang, W., et al. shiny: Web Application Framework for R. https://shiny.posit.co/"
        )
      )
    )    
  )
)


tabPanel(
  "Contact Us",
  
  fluidPage(
    br(),
    
    h2(
      "Contact Us",
      align = "center",
      style = "color: #81739B; font-weight: bold;"
    ),
    
    p(
      "We would love to hear from you!",
      align = "center",
      style = "font-size: 18px;"
    ),
    
    p(
      "If you have questions about our Screen Time and Mental Health project, please feel free to contact us using the emails below.",
      align = "center"
    ),
    
    br(),
    
    fluidRow(
      column(
        width = 6,
        wellPanel(
          h3("Leilany Calderon", align = "center"),
          p("Neuroscience Major", align = "center"),
          p(
            tags$a(
              href = "mailto:lcalderon@mail.wlu.edu",
              "lcalderon@mail.wlu.edu"
            ),
            align = "center"
          )
        )
      ),
      
      column(
        width = 6,
        wellPanel(
          h3("Ericka Aliaga", align = "center"),
          p("Neuroscience Major", align = "center"),
          p(
            tags$a(
              href = "mailto:ealiaga@mail.wlu.edu",
              "ealiaga@mail.wlu.edu"
            ),
            align = "center"
          )
        )
      )
    ),
    
    br(),
    
    p(
      "Thank you for visiting our project!",
      align = "center",
      style = "color: #81739B; font-style: italic; font-size: 16px;"
      
    )
  )
)

# ========================================================
# CONTACT US
# ========================================================

tabPanel(
  "Contact Us",
  
  fluidPage(
    br(),
    
    h2(
      "Contact Us",
      align = "center",
      style = "color: #81739B; font-weight: bold;"
    ),
    
    p(
      "We would love to hear from you!",
      align = "center"
    ),
    
    p(
      "Have questions about our Screen Time and Mental Health project? Contact our team!",
      align = "center"
    ),
    
    br(),
    
    fluidRow(
      column(
        width = 6,
        wellPanel(
          h3("Leilany Calderon", align = "center"),
          p("Neuroscience Major", align = "center"),
          p(
            tags$a(
              href = "mailto:lcalderon@mail.wlu.edu",
              "lcalderon@mail.wlu.edu"
            ),
            align = "center"
          )
        )
      ),
      
      column(
        width = 6,
        wellPanel(
          h3("Ericka Aliaga", align = "center"),
          p("Neuroscience Major", align = "center"),
          p(
            tags$a(
              href = "mailto:ealiaga@mail.wlu.edu",
              "ealiaga@mail.wlu.edu"
            ),
            align = "center"
          )
        )
      )
    ),
    
    br(),
    
    p(
      "Thank you for visiting our project!",
      align = "center",
      style = "color: #81739B; font-style: italic;"
    )
  )
)


# ==========================================================
# SERVER


# ==========================================================
# SERVER
# ==========================================================

server <- function(input, output, session) {
  
  # --------------------------------------------------------
  # VISIT COUNTER
  # --------------------------------------------------------
  
  visits <- bump_visits()
  
  output$visits <- renderText({
    format(visits, big.mark = ",")
  })
  
  # --------------------------------------------------------
  # HOME TILES
  # --------------------------------------------------------
  
  output$home_tiles <- renderUI({
    
    tile_row(
      
      tile(
        "Children in dataset",
        format(nrow(data), big.mark = ","),
        "Ages 0 to 17"
      ),
      
      tile(
        "Needing treatment",
        pct(mean(data$Needs_Tx, na.rm = TRUE)),
        paste(
          format(
            sum(data$Needs_Tx, na.rm = TRUE),
            big.mark = ","
          ),
          "children"
        )
      ),
      
      tile(
        "4+ hours of screens",
        pct(mean(data$Screentime == "4 or more hours", na.rm = TRUE)),
        "Largest screen time group"
      ),
      
      tile(
        "Average age",
        paste(
          round(mean(data$`Age (Years)`, na.rm = TRUE), 1),
          "years"
        ),
        "Median age calculated from dataset"
      )
    )
  })
  

  
  # --------------------------------------------------------
  # GRAPH 1: SCREEN TIME COUNTS
  # --------------------------------------------------------
  
  output$graph1 <- renderPlot({
    
    data %>%
      filter(!is.na(Screentime)) %>%
      count(Screentime) %>%
      ggplot(
        aes(
          x = Screentime,
          y = n
        )
      ) +
      geom_col(
        fill = "#B9A4D6",
        width = 0.7
      ) +
      geom_text(
        aes(label = format(n, big.mark = ",")),
        vjust = -0.4,
        color = "#514A5C"
      ) +
      labs(
        title = "Children's Weekday Screen Time",
        x = "Daily Screen Time",
        y = "Number of Children"
      ) +
      app_theme()
  })
  
  # --------------------------------------------------------
  # GRAPH 2: TREATMENT BY SCREEN TIME
  # --------------------------------------------------------
  
  output$graph2 <- renderPlot({
    
    screen_time_data <- data %>%
      filter(
        !is.na(Screentime),
        !is.na(`Mental Health Treatment`)
      ) %>%
      count(
        `Mental Health Treatment`,
        Screentime
      ) %>%
      group_by(`Mental Health Treatment`) %>%
      mutate(
        Percentage = n / sum(n) * 100
      ) %>%
      ungroup()
    
    ggplot(
      screen_time_data,
      aes(
        x = Percentage,
        y = Screentime,
        fill = `Mental Health Treatment`
      )
    ) +
      geom_col(
        position = "dodge",
        width = 0.7
      ) +
      geom_text(
        aes(label = paste0(round(Percentage, 1), "%")),
        position = position_dodge(width = 0.7),
        hjust = -0.15,
        size = 3.5,
        color = "#514A5C"
      ) +
      scale_fill_manual(
        values = c(
          "Does Not Need Treatment" = "#B8C9B0",
          "Needs Treatment" = "#B9A7D0"
        )
      ) +
      scale_x_continuous(
        labels = function(x) paste0(x, "%"),
        expand = expansion(mult = c(0, 0.2))
      ) +
      labs(
        title = "Screen Time Distribution by Treatment Need",
        subtitle = "Percentage of children within each treatment group",
        x = "Percentage of Children (%)",
        y = "Daily Screen Time",
        fill = "Mental Health Treatment"
      ) +
      app_theme()
    
  })
  
  # --------------------------------------------------------
  # GRAPH 3: TREATMENT NOT RECEIVED
  # --------------------------------------------------------
  output$graph3 <- renderPlot({
    
    treatment_data <- data %>%
      filter(
        !is.na(Screentime),
        !is.na(`Treatment Not Received`),
        `Treatment Not Received` != ""
      ) %>%
      mutate(
        Treatment_Status = case_when(
          `Treatment Not Received` == "Needs Treatment" ~
            "Did Not Receive Treatment",
          
          `Treatment Not Received` == "Does Not Need Treatment" ~
            "Received Treatment",
          
          TRUE ~ NA_character_
        )
      ) %>%
      filter(!is.na(Treatment_Status)) %>%
      count(
        Treatment_Status,
        Screentime
      ) %>%
      group_by(Treatment_Status) %>%
      mutate(
        Percentage = n / sum(n) * 100
      ) %>%
      ungroup()
    
    ggplot(
      treatment_data,
      aes(
        x = Percentage,
        y = Screentime,
        fill = Treatment_Status
      )
    ) +
      geom_col(
        position = "dodge",
        width = 0.7
      ) +
      geom_text(
        aes(label = paste0(round(Percentage, 1), "%")),
        position = position_dodge(width = 0.7),
        hjust = -0.15,
        size = 3.5,
        color = "#514A5C"
      ) +
      scale_fill_manual(
        values = c(
          "Received Treatment" = "#F2B6A0", 
          "Did Not Receive Treatment" = "#A9C7E8"
        )
      ) +
      scale_x_continuous(
        labels = function(x) paste0(x, "%"),
        expand = expansion(mult = c(0, 0.2))
      ) +
      labs(
        title = "Screen Time by Treatment Status",
        subtitle = "Percentage of children within each group",
        x = "Percentage of Children (%)",
        y = "Daily Screen Time",
        fill = "Treatment Status"
      ) +
      app_theme()
    
  })
  
  # --------------------------------------------------------
  # GRAPH 4: AGE DISTRIBUTION BAR GRAPH
  # --------------------------------------------------------
  
  output$graph4 <- renderPlot({
    
    age_counts <- data %>%
      filter(!is.na(Age_Group)) %>%
      count(Age_Group, .drop = FALSE)
    
    ggplot(
      age_counts,
      aes(
        x = Age_Group,
        y = n,
        fill = Age_Group
      )
    ) +
      
      geom_col(
        width = 0.65,
        show.legend = FALSE
      ) +
      
      geom_text(
        aes(label = format(n, big.mark = ",")),
        vjust = -0.5,
        size = 5,
        color = "#514A5C",
        fontface = "bold"
      ) +
      
      scale_fill_brewer(
        palette = "Set2"
      ) +
      
      scale_x_discrete(
        labels = c(
          "Preschool\n(0-5)",
          "Young Children\n(6-10)",
          "Older Children\n(11-13)",
          "Adolescents\n(14-17)"
        )
      ) +
      
      scale_y_continuous(
        expand = expansion(mult = c(0, 0.15))
      ) +
      
      labs(
        title = "Number of Children in Each Age Group",
        subtitle = "Participants grouped by developmental stage",
        x = "Age Group",
        y = "Number of Children"
      ) +
      
      app_theme()
  })
  
  # --------------------------------------------------------
  # GRAPH 5: SCREEN TIME BY SEX
  # --------------------------------------------------------
  
  output$graph5 <- renderPlot({
    
    sex_data <- data %>%
      filter(
        !is.na(Screentime),
        !is.na(Sex),
        Sex != ""
      ) %>%
      count(Sex, Screentime) %>%
      group_by(Sex) %>%
      mutate(
        Percentage = n / sum(n) * 100
      ) %>%
      ungroup()
    
    ggplot(
      sex_data,
      aes(
        x = Percentage,
        y = Screentime,
        fill = Sex
      )
    ) +
      geom_col(
        position = position_dodge(width = 0.8),
        width = 0.7
      ) +
      geom_text(
        aes(label = paste0(round(Percentage, 1), "%")),
        position = position_dodge(width = 0.8),
        hjust = -0.15,
        size = 3.5,
        color = "#514A5C"
      ) +
      scale_fill_manual(
        values = c(
          "Female" = "#A9C7E8",
          "Male" = "#B9A7D0"
        )
      ) +
      scale_x_continuous(
        labels = function(x) paste0(x, "%"),
        expand = expansion(mult = c(0, 0.2))
      ) +
      labs(
        title = "Screen Time Patterns by Sex",
        subtitle = "Percentage of children within each sex group",
        x = "Percentage of Children (%)",
        y = "Daily Screen Time",
        fill = "Sex"
      ) +
      app_theme()
    
  })
  
  # --------------------------------------------------------
  # GRAPH 6: TREATMENT BY AGE GROUP
  # --------------------------------------------------------
  
  output$graph6 <- renderPlot({
    
    age_treatment <- data %>%
      filter(
        !is.na(Age_Group),
        !is.na(`Mental Health Treatment`),
        `Mental Health Treatment` != ""
      ) %>%
      count(
        Age_Group,
        `Mental Health Treatment`
      ) %>%
      group_by(Age_Group) %>%
      mutate(
        Percentage = n / sum(n) * 100
      ) %>%
      ungroup()
    
    ggplot(
      age_treatment,
      aes(
        x = Percentage,
        y = Age_Group,
        fill = `Mental Health Treatment`
      )
    ) +
      
      geom_col(
        position = position_dodge(width = 0.8),
        width = 0.7
      ) +
      
      geom_text(
        aes(label = paste0(round(Percentage, 1), "%")),
        position = position_dodge(width = 0.8),
        hjust = -0.15,
        size = 3.5,
        color = "#514A5C"
      ) +
      
      scale_fill_manual(
        values = c(
          "Does Not Need Treatment" = "#A9C7E8",
          "Needs Treatment" = "#F2B6A0"
        )
      ) +
      
      scale_x_continuous(
        labels = function(x) paste0(x, "%"),
        expand = expansion(mult = c(0, 0.2))
      ) +
      
      labs(
        title = "Mental Health Treatment Across Age Groups",
        subtitle = "Percentage of children within each age group",
        x = "Percentage of Children (%)",
        y = "Age Group",
        fill = "Mental Health Treatment"
      ) +
      
      app_theme()
    
  })
  # --------------------------------------------------------
  # GRAPH 7: OVER 2 HOURS
  # --------------------------------------------------------
  
  output$graph7 <- renderPlot({
    
    rate_by(data, "Over_2_Hours") %>%
      ggplot(
        aes(
          x = group,
          y = rate,
          fill = group
        )
      ) +
      geom_col(
        width = 0.55,
        show.legend = FALSE
      ) +
      geom_text(
        aes(label = pct(rate)),
        vjust = -0.4,
        size = 5,
        color = "#403653"
      ) +
      scale_y_continuous(
        labels = scales::percent,
        expand = expansion(mult = c(0, 0.15))
      ) +
      scale_fill_manual(
        values = c("#A8D8C8", "#E8A5A5")
      ) +
      labs(
        title = "Children Needing Treatment: Above vs. At/Below 2 Hours",
        x = "Daily Screen Time",
        y = "Percentage Needing Treatment"
      ) +
      app_theme()
  })
  
  # --------------------------------------------------------
  # STATISTICAL ANALYSIS
  # --------------------------------------------------------
  
  output$stat_tiles <- renderUI({
    
    or_hr <- if (!is.null(fit)) {
      exp(coef(fit)["Hours_Num"])
    } else {
      NA_real_
    }
    
    tile_row(
      
      tile(
        "Chi-square p-value",
        if (!is.null(chisq)) fmt_p(chisq$p.value) else "N/A",
        "Screen time vs. treatment"
      ),
      
      tile(
        "Cramer's V",
        if (!is.na(cramers_v)) sprintf("%.2f", cramers_v) else "N/A",
        "Strength of association"
      ),
      
      tile(
        "Odds ratio per hour",
        if (!is.na(or_hr)) sprintf("%.2f", or_hr) else "N/A",
        "Adjusted for age and sex"
      ),
      
      tile(
        "Trend test p-value",
        if (!is.null(trend)) fmt_p(trend$p.value) else "N/A",
        "Trend across screen time levels"
      )
    )
  })
  
  output$rate_table <- renderTable({
    
    data %>%
      filter(
        !is.na(Screentime),
        !is.na(Needs_Tx)
      ) %>%
      group_by(Screentime) %>%
      summarise(
        Children = n(),
        `Need treatment` = sum(Needs_Tx),
        Rate = pct(mean(Needs_Tx)),
        .groups = "drop"
      ) %>%
      mutate(
        Screentime = as.character(Screentime)
      )
  })
  
  output$test_table <- renderTable({
    
    data.frame(
      Test = c(
        "Chi-square (screen time x treatment)",
        "Trend test across screen time levels"
      ),
      
      Statistic = c(
        if (!is.null(chisq)) {
          sprintf(
            "X-squared = %.1f (df = %d)",
            chisq$statistic,
            chisq$parameter
          )
        } else {
          "Not available"
        },
        
        if (!is.null(trend)) {
          sprintf(
            "X-squared = %.1f (df = %d)",
            trend$statistic,
            trend$parameter
          )
        } else {
          "Not available"
        }
      ),
      
      `p-value` = c(
        if (!is.null(chisq)) fmt_p(chisq$p.value) else "N/A",
        if (!is.null(trend)) fmt_p(trend$p.value) else "N/A"
      ),
      
      check.names = FALSE
    )
  })
  
  output$or_table <- renderTable({
    or_table
  })
  
  # --------------------------------------------------------
  # DATA PREVIEW
  # --------------------------------------------------------
  
  output$data_table <- renderTable({
    
    head(
      data %>%
        select(
          Screentime,
          Over_2_Hours,
          `Mental Health Treatment`,
          `Treatment Not Received`,
          `Age (Years)`,
          Sex
        ) %>%
        mutate(
          Screentime = as.character(Screentime),
          Over_2_Hours = as.character(Over_2_Hours)
        ),
      20
    )
  })
  
  # --------------------------------------------------------
  # RISK CALCULATOR: KEEP INPUTS IN SYNC
  # --------------------------------------------------------
  
  observeEvent(input$hours, {
    
    if (!isTRUE(all.equal(input$hours, input$hours_num))) {
      
      updateNumericInput(
        session,
        "hours_num",
        value = input$hours
      )
    }
    
  }, ignoreInit = TRUE)
  
  observeEvent(input$hours_num, {
    
    h <- input$hours_num
    
    if (!is.null(h) && !is.na(h)) {
      
      h <- max(0, min(24, h))
      
      if (!isTRUE(all.equal(h, input$hours))) {
        
        updateSliderInput(
          session,
          "hours",
          value = min(h, 12)
        )
      }
    }
    
  }, ignoreInit = TRUE)
  
  risk_hours <- reactive({
    
    h <- input$hours_num
    
    if (is.null(h) || is.na(h)) {
      h <- input$hours
    }
    
    max(0, min(24, h))
  })
  
  # --------------------------------------------------------
  # RISK CALCULATOR: PREDICTION
  # --------------------------------------------------------
  
  risk_prob <- reactive({
    
    req(!is.null(fit))
    
    selected_age <- age_group_of(input$age)
    
    nd <- data.frame(
      
      Hours_Num = pmin(risk_hours(), 4),
      
      Age_Group = factor(
        selected_age,
        levels = fit$xlevels$Age_Group
      ),
      
      Sex = factor(
        input$sex,
        levels = fit$xlevels$Sex
      )
    )
    
    req(!is.na(nd$Age_Group))
    req(!is.na(nd$Sex))
    
    as.numeric(
      predict(
        fit,
        newdata = nd,
        type = "response"
      )
    )
  })
  
  # --------------------------------------------------------
  # RISK CALCULATOR: DISPLAY
  # --------------------------------------------------------
  
  output$risk_display <- renderUI({
    
    req(!is.null(fit))
    
    p <- risk_prob()
    h <- risk_hours()
    
    base <- mean(model_df$Needs_Tx)
    
    col <- if (p < 0.10) {
      "#5CB88A"
    } else if (p < 0.20) {
      "#E6A23C"
    } else {
      "#D9534F"
    }
    
    level <- if (p < 0.10) {
      "Lower"
    } else if (p < 0.20) {
      "Moderate"
    } else {
      "Higher"
    }
    
    tagList(
      
      h4(
        "Estimated chance of being classified as needing mental health treatment"
      ),
      
      div(
        class = "risk-number",
        style = paste0("color:", col, ";"),
        pct(p)
      ),
      
      div(
        class = "risk-bar-bg",
        
        div(
          class = "risk-bar",
          style = sprintf(
            "width:%s%%; background:%s;",
            min(100, round(p * 100)),
            col
          )
        )
      ),
      
      p(
        style = "text-align:center; margin-top:8px;",
        
        strong(level),
        
        " compared with the dataset average of ",
        
        pct(base),
        
        "."
      ),
      
      if (h > 2) {
        
        div(
          class = "warn-box",
          
          h4("Higher screen time category"),
          
          p(
            "In this dataset, children above 2 hours a day were classified as needing mental health treatment more often than children at 2 hours or less. Consider setting screen-free times, protecting sleep, and keeping active."
          ),
          
          p(
            strong("Check with your physician if needed. "),
            
            "Talk to a pediatrician or mental health professional if you notice ongoing sadness, worry, sleep problems, or changes in behavior."
          )
        )
        
      } else {
        
        div(
          class = "ok-box",
          
          p(
            strong("At or below 2 hours in this calculator. "),
            
            "Keep balancing screens with sleep, play, activity, and time with family and friends. Check with your physician if you have concerns."
          )
        )
      },
      
      if (h > 4) {
        
        p(
          style = "font-size:12px; margin-top:10px;",
          
          "Note: our data stops at '4 or more hours', so this estimate is for the 4+ category and may understate risk at higher amounts."
        )
      },
      
      p(
        style = "font-size:12px; margin-top:10px;",
        
        "This estimate comes from a logistic regression on our dataset, adjusted for age group and sex. It shows an association, not a cause, and is not a diagnosis or medical advice."
      )
    )
  })
}

# ==========================================================
# RUN THE APP
# ==========================================================

shinyApp(ui = ui, server = server)

