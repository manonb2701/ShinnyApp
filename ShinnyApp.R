library(shiny)
library(wooldridge)
library(ggplot2)
library(dplyr)
library(randomForest)
library(rpart)

data(wage2)

build_avatar_url <- function(input, overrides = list()) { 
  seed <- "Oliver"
  gender <- "male"
  clothes <- "overall"
  hairColor <- "000000"
  accessory <- "blank"
  bgColor <- "bae1ff"
  skin <- "ffdbac"
  facialHair <- ""
  facialHairProbability <- 0
  facialHairColor <- "000000"
  accessoriesProbability <- 0
  accessories <- "eyepatch"
  accessoriesColor <- "257C41"
  top <- "shortFlat"
  hatColor <- "257C41"
  clothesColor <- "25557c"
  eyes <- "surprised"
  eyebrows <- "upDownNatural"
  mouth <- "default"
  
  #In general test: If (Is box checked ?(TRUE/FALSE/NULL) AND (Is slider/box value checked ?)
  
  
  #In function of nb o f hours works => face expression change => variable store for url
  if (isTRUE(input$pred_hours) && !is.null(input$val_hours)) {
    val <- input$val_hours
    eyes <- if (val < 30) "surprised" else if (val < 40) "default" else if (val < 50) "closed" else if (val < 60) "eyeRoll" else if (val < 70) "cry" else "xDizzy"
    eyebrows <- if (val < 40) "upDownNatural" else "sadConcernedNatural"
    mouth <- if (val < 30) "default" else if (val < 40) "twinkle" else if (val < 50) "serious" else if (val < 60) "disbelief" else if (val < 70) "concerned" else "screamOpen"
  }
  
  
  #In function of education level => collar change => variable store for url
  if (isTRUE(input$pred_educ) && !is.null(input$val_educ)) {
    val <- input$val_educ
    clothes <- if (val < 5) "overall" else if (val < 10) "hoodie" else if (val < 15) "shirtCrewNeck" else "collarAndSweater"
  }
  
  #In function of QI level => glasses => variable store for url
  if (isTRUE(input$pred_IQ) && !is.null(input$val_IQ)) {
    val <- input$val_IQ
    accessories <- if (val < 64) "eyepatch" else if (val < 77) "kurt" else if (val < 91) "sunglasses" else if (val < 104) "wayfarers" else if (val < 118) "prescription01" else if (val < 131) "prescription02" else "round"
    accessoriesProbability <- 100
  }
  
  #In function of age level => colorhair change => variable store for url
  if (isTRUE(input$pred_age) && !is.null(input$val_age)) {
    val <- input$val_age
    col_young <- col2rgb("#000000") #extreme value young
    col_old  <- col2rgb("#FFFFFF") #extreme value old
    t <- max((val - 20)/ 100, 0) #old rate
    col_interp <- col_young * (1 - t) + col_old * t #linear interpolation
    hairColor <- toupper(paste0( #heexadecimal conveersion: toupper => majuscule , paste0 => concaten , width => force at 2 caracters add zero if not
      format(as.hexmode(round(col_interp[1,])), width=2),
      format(as.hexmode(round(col_interp[2,])), width=2),
      format(as.hexmode(round(col_interp[3,])), width=2)
    ))
    facialHairColor <- hairColor
  }
  
  #In function of experience in current job level => colorclothe change => variable store for url
  if (isTRUE(input$pred_tenure) && !is.null(input$val_tenure)) {
    val <- input$val_tenure
    col_low <- col2rgb("#25557c")
    col_high  <- col2rgb("#FFFFFF")
    t <- max((val)/ 100, 0)
    col_interp <- col_low * (1 - t) + col_high * t
    clothesColor <- toupper(paste0(
      format(as.hexmode(round(col_interp[1,])), width=2),
      format(as.hexmode(round(col_interp[2,])), width=2),
      format(as.hexmode(round(col_interp[3,])), width=2)
    ))
    col_low2 <- col2rgb("#257C41")
    col_high2  <- col2rgb("#FFFFFF")
    t <- max((val)/ 100, 0)
    col_interp <- col_low2 * (1 - t) + col_high2 * t
    accessoriesColor <- toupper(paste0(
      format(as.hexmode(round(col_interp[1,])), width=2),
      format(as.hexmode(round(col_interp[2,])), width=2),
      format(as.hexmode(round(col_interp[3,])), width=2)
    ))
    hatColor <- accessoriesColor
  }
  
  #In function of experience => bear size change => variable store for url
  if (isTRUE(input$pred_exper) && !is.null(input$val_exper)) {
    val <- input$val_exper
    facialHair <- if (val < 13) "" else if (val < 25) "beardLight" else if (val < 38) "beardMedium" else "beardMajestic"
    facialHairProbability <- if (val >= 13) 100 else 0
    
    top <- if (val < 13) "shortFlat" else if (val < 25) "shortRound" else if (val < 38) "theCaesar" else "sides"
  }
  
  #In function of colorskin => colorskin change => variable store for url
  if (isTRUE(input$pred_black) && !is.null(input$val_black)) {
    val <- input$val_black
    if (val == 1) skin <- "8B4513"
  }
  
  #In function of south living => background color change => variable store for url
  if (isTRUE(input$pred_south) && !is.null(input$val_south)) {
    val <- input$val_south
    if (val == 1) bgColor <- "ffb3ba"
  }
  
  
 if (isTRUE(input$pred_urban) && !is.null(input$val_urban)) {
    val <- input$val_urban
    top <- if (val == 0) "hat" else "winterHat03"
  }
  
  
  for (nm in names(overrides)) {
    assign(nm, overrides[[nm]])
  }
  
  paste0(
    "https://api.dicebear.com/9.x/avataaars/svg?seed=", seed,
    "&gender=", gender,
    "&hairColor=", hairColor,
    "&clothing=", clothes,
    "&backgroundColor=", bgColor,
    "&skinColor=", skin,
    "&facialHair=", facialHair,
    "&facialHairProbability=", facialHairProbability,
    "&facialHairColor=", facialHairColor,
    "&accessoriesProbability=", accessoriesProbability,
    "&accessories=", accessories,
    "&accessoriesColor=", accessoriesColor,
    "&top=", top,
    "&hatColor=", hatColor,
    "&clothesColor=", clothesColor,
    "&eyes=", eyes,
    "&eyebrows=", eyebrows,
    "&mouth=", mouth
  )
}

ui <- fluidPage(
  titlePanel("What would have been your American salary in 1980?"),
  
  sidebarLayout(
    sidebarPanel(
      selectInput(
        "model_type",
        "Choose model type:",
        choices = c(
          "Linear Regression" = "lm",
          "Decision Tree" = "dt",
          "Random Forest" = "rf"
        ),
        selected = "lm"
      ),
      h4("Choose variables:"),

      checkboxInput("pred_hours", "Hours worked per week", value = FALSE),
      uiOutput("input_hours"),

      checkboxInput("pred_IQ", "IQ score", value = FALSE),
      uiOutput("input_IQ"),

      checkboxInput("pred_educ", "Years of Education", value = FALSE),
      uiOutput("input_educ"),

      checkboxInput("pred_exper", "Years of Experience", value = FALSE),
      uiOutput("input_exper"),

      checkboxInput("pred_tenure", "Years with current employer", value = FALSE),
      uiOutput("input_tenure"),

      checkboxInput("pred_age", "Age (years)", value = FALSE),
      uiOutput("input_age"),

      checkboxInput("pred_married", "Married", value = FALSE),
      uiOutput("input_married"),

      checkboxInput("pred_black", "Black", value = FALSE),
      uiOutput("input_black"),

      checkboxInput("pred_south", "Lives in the south", value = FALSE),
      uiOutput("input_south"),

      checkboxInput("pred_urban", "Lives in urban area", value = FALSE),
      uiOutput("input_urban"),

      checkboxInput("pred_sibs", "Number of siblings", value = FALSE),
      uiOutput("input_sibs"),

      checkboxInput("pred_meduc", "Mother's education (years)", value = FALSE),
      uiOutput("input_meduc"),

      checkboxInput("pred_feduc", "Father's education (years)", value = FALSE),
      uiOutput("input_feduc")
    ),
    
    mainPanel(
      h3("Predicted Wage"),
      verbatimTextOutput("predictedWage"),
      h3("Your Avatar"),
      uiOutput("avatar")
    )
  )
)

server <- function(input, output, session) {

  selected_predictors <- reactive({
    all_vars <- c("hours", "IQ", "educ", "exper", "tenure", "age",
                  "married", "black", "south", "urban", "sibs", "meduc", "feduc")
    selected <- c()
    for (var in all_vars) {
      if (isTRUE(input[[paste0("pred_", var)]])) {
        selected <- c(selected, var)
      }
    }
    selected
  })

  model_fit <- reactive({
    req(length(selected_predictors()) > 0)
    formula <- as.formula(paste("lwage ~", paste(selected_predictors(), collapse = " + ")))

    if (input$model_type == "lm") {
      lm(formula, data = wage2)
    } else if (input$model_type == "rf") {
      randomForest(formula, data = wage2, ntree = 500, na.action = na.roughfix)
    } else if (input$model_type == "dt") {
      rpart(formula, data = wage2, method = "anova")
    }
  })

  create_input_ui <- function(var, label_text, prev_val) {
    if (var %in% c("married", "black", "south", "urban")) {
      radioButtons(
        inputId = paste0("val_", var),
        label = label_text,
        choices = c("No" = 0, "Yes" = 1),
        selected = ifelse(is.null(prev_val), 0, prev_val),
        inline = TRUE
      )
    } else {
      min_val <- min(wage2[[var]], na.rm = TRUE)
      max_val <- max(wage2[[var]], na.rm = TRUE)
      if (var == "age") { min_val <- 20; max_val <- 70 }
      if (var %in% c("educ", "meduc", "feduc")) { min_val <- 0; max_val <- 20 }
      if (var %in% c("exper", "tenure")) { min_val <- 0; max_val <- 50 }

      sliderInput(
        inputId = paste0("val_", var),
        label = label_text,
        min = min_val,
        max = max_val,
        value = ifelse(is.null(prev_val), mean(c(min_val, max_val)), prev_val),
        step = 1
      )
    }
  }

  output$input_hours <- renderUI({
    if (isTRUE(input$pred_hours)) {
      create_input_ui("hours", "Value:", isolate(input$val_hours))
    }
  })

  output$input_IQ <- renderUI({
    if (isTRUE(input$pred_IQ)) {
      create_input_ui("IQ", "Value:", isolate(input$val_IQ))
    }
  })

  output$input_educ <- renderUI({
    if (isTRUE(input$pred_educ)) {
      create_input_ui("educ", "Value:", isolate(input$val_educ))
    }
  })

  output$input_exper <- renderUI({
    if (isTRUE(input$pred_exper)) {
      create_input_ui("exper", "Value:", isolate(input$val_exper))
    }
  })

  output$input_tenure <- renderUI({
    if (isTRUE(input$pred_tenure)) {
      create_input_ui("tenure", "Value:", isolate(input$val_tenure))
    }
  })

  output$input_age <- renderUI({
    if (isTRUE(input$pred_age)) {
      create_input_ui("age", "Value:", isolate(input$val_age))
    }
  })

  output$input_married <- renderUI({
    if (isTRUE(input$pred_married)) {
      create_input_ui("married", "Value:", isolate(input$val_married))
    }
  })

  output$input_black <- renderUI({
    if (isTRUE(input$pred_black)) {
      create_input_ui("black", "Value:", isolate(input$val_black))
    }
  })

  output$input_south <- renderUI({
    if (isTRUE(input$pred_south)) {
      create_input_ui("south", "Value:", isolate(input$val_south))
    }
  })

  output$input_urban <- renderUI({
    if (isTRUE(input$pred_urban)) {
      create_input_ui("urban", "Value:", isolate(input$val_urban))
    }
  })

  output$input_sibs <- renderUI({
    if (isTRUE(input$pred_sibs)) {
      create_input_ui("sibs", "Value:", isolate(input$val_sibs))
    }
  })

  output$input_meduc <- renderUI({
    if (isTRUE(input$pred_meduc)) {
      create_input_ui("meduc", "Value:", isolate(input$val_meduc))
    }
  })

  output$input_feduc <- renderUI({
    if (isTRUE(input$pred_feduc)) {
      create_input_ui("feduc", "Value:", isolate(input$val_feduc))
    }
  })
  
  output$predictedWage <- renderText({
    req(length(selected_predictors()) > 0)

    all_values_exist <- all(sapply(selected_predictors(), function(var) {
      !is.null(input[[paste0("val_", var)]])
    }))
    req(all_values_exist)

    newdata <- as.data.frame(lapply(selected_predictors(), function(var) {
      as.numeric(input[[paste0("val_", var)]])
    }))
    names(newdata) <- selected_predictors()
    pred <- exp(predict(model_fit(), newdata = newdata))
    paste0("Monthly wage: $", round(pred, 2))
  })

  output$avatar <- renderUI({
    req(length(selected_predictors()) > 0)
    
    avatars <- list()
    avatars[[1]] <- tags$img(src = build_avatar_url(input), width = "200px")
    
    if (isTRUE(input$pred_married) && !is.null(input$val_married) && input$val_married == 1) {
      avatars[[2]] <- tags$img(
        src = build_avatar_url(input, overrides = list(
          seed = 2,
          gender = "female",
          mouth = "smile",
          clothes = "shirtVNeck",
          hair = "short01",
          accessory = "blank",
          facialHairProbability = 0,
          accessoriesProbability = 0,
          top = "",
          hatColor = "257C41",
          clothesColor = "25557c",
          eyes = "surprised",
          eyebrows = "upDownNatural"
        )),
        width = "200px"
      )
    }

    if (isTRUE(input$pred_sibs) && !is.null(input$val_sibs) && input$val_sibs > 0) {
      for (i in 1:input$val_sibs) {
        avatars[[length(avatars) + 1]] <- tags$img(
          src = build_avatar_url(input, overrides = list(
            seed = paste0("sibling", i),
            clothes = "hoodie",
            mouth = "smile",
            accessory = "blank",
            facialHairProbability = 0,
            accessoriesProbability = 0,
            top = "",
            hatColor = "257C41",
            clothesColor = "25557c",
            eyes = "surprised",
            eyebrows = "upDownNatural"
          )),
          width = "50"
        )
      }
    }

    if (isTRUE(input$pred_meduc) && !is.null(input$val_meduc) && input$val_meduc > 0) {
      avatars[[length(avatars) + 1]] <- tags$img(
        src = build_avatar_url(input, overrides = list(
          seed = 3,
          gender = "female",
          hairColor = "808080",
          clothesColor = "ffdfba",
          accessoriesProbability = 0,
          facialHairProbability = 0,
          top = "",
          clothes = if (input$val_meduc < 5) "overall" else if (input$val_meduc < 10) "hoodie" else if (input$val_meduc < 15) "shirtCrewNeck" else "collarAndSweater"
        )),
        width = "100px"
      )
    }

    if (isTRUE(input$pred_feduc) && !is.null(input$val_feduc) && input$val_feduc > 0) {
      avatars[[length(avatars) + 1]] <- tags$img(
        src = build_avatar_url(input, overrides = list(
          seed = 6,
          gender = "male",
          clothesColor = "ffdfba",
          hairColor = "808080",
          top = "sides",
          accessoriesProbability = 0,
          facialHairProbability = 0,
          clothes = if (input$val_feduc < 5) "overall" else if (input$val_feduc < 10) "hoodie" else if (input$val_feduc < 15) "shirtCrewNeck" else "collarAndSweater"
        )),
        width = "100px"
      )
    }
    
    do.call(tagList, avatars)
  })
}

shinyApp(ui = ui, server = server)
