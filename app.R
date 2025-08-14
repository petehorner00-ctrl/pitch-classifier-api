
# R Shiny App using handedness-aware pitch classifier

library(shiny)
library(ggplot2)
library(dplyr)
library(readr)
library(reticulate)
library(scales)

# Load Python model and encoder
model <- py_load_object("pitch_classifier_ultralight_with_hand.joblib")
label_encoder <- readRDS("pitch_label_encoder_ultralight_with_hand.joblib")

normalize <- function(x) {
  return((x - mean(x, na.rm = TRUE)) / sd(x, na.rm = TRUE))
}

ui <- fluidPage(
  titlePanel("TrackMan Pitch Classifier (Handedness Aware)"),
  fileInput("file", "Upload TrackMan CSV", accept = ".csv"),
  plotOutput("movementPlot")
)

server <- function(input, output) {
  output$movementPlot <- renderPlot({
    req(input$file)

    df <- read_csv(input$file$datapath)

    # Filter + prepare
    df <- df %>%
      filter(!is.na(hb), !is.na(ivb), !is.na(start_speed), !is.na(pitcher_hand), !is.na(spin_rate), !is.na(extension)) %>%
      mutate(
        HorzBreakNorm = ifelse(pitcher_hand == "L", -hb, hb),
        NormStartSpeed = normalize(start_speed),
        NormSpinRate = normalize(spin_rate),
        NormIVB = normalize(ivb),
        NormHB = normalize(HorzBreakNorm),
        NormExt = normalize(extension)
      )

    prediction_input <- data.frame(
      start_speed = df$NormStartSpeed,
      spin_rate = df$NormSpinRate,
      ivb = df$NormIVB,
      hb_norm = df$NormHB,
      extension = df$NormExt
    )

    df$PitchType <- model$predict(prediction_input)
    df$PitchType <- factor(df$PitchType, levels = 0:(length(label_encoder) - 1), labels = label_encoder)

    angle_summary <- df %>%
      group_by(PitchType) %>%
      summarise(AngleRad = atan2(mean(ivb), mean(HorzBreakNorm)), .groups = 'drop')

    colors <- c(
      "FF" = "red", "SI" = "brown", "SV" = "purple", "FC" = "orange",
      "SL" = "blue", "CH" = "green", "CU" = "cyan", "FS" = "pink",
      "ST" = "black", "Other" = "gray"
    )

    ggplot(df, aes(x = HorzBreakNorm, y = ivb, color = PitchType)) +
      geom_point(size = 3, alpha = 0.8) +
      geom_hline(yintercept = 0, linetype = "dashed", color = "gray") +
      geom_vline(xintercept = 0, linetype = "dashed", color = "gray") +
      scale_color_manual(values = colors) +
      geom_segment(data = angle_summary,
                   aes(x = 0, y = 0, xend = cos(AngleRad) * 20, yend = sin(AngleRad) * 20,
                       color = PitchType),
                   linetype = "dotted", linewidth = 1.2, inherit.aes = FALSE) +
      xlim(-30, 30) + ylim(-30, 30) +
      theme_minimal() +
      labs(title = "Pitch Movement with Arm Angle Vectors (Handedness-Aware)",
           x = "Horizontal Break (normalized, inches)", y = "Induced Vertical Break (inches)")
  })
}

shinyApp(ui = ui, server = server)
