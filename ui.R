library(gbm)
library(glmnet)
library(caret)
library(ggplot2)
library(pROC)
library(ggforce)
library(shiny)
library(gridExtra)


#define UI
ui <- fluidPage(
  titlePanel("Predictive modeling of CRC META"),     #Big title
  sidebarLayout(             #Border Layout
    sidebarPanel(
      #######################################################
      fluidRow(
        column(8,
               selectInput("Gender",h5("Gender(Female/Male)"),
                           choices = list("Female" = 0,
                                          "Male" = 1),
                           selected = 1))),
      #####################################################
      fluidRow(
        column(8,
               selectInput("Sequence",h5("Sequence(0/1/2)"),
                           choices = list("One" = 0,
                                          "Two" = 1,
                                          "More" = 2),
                           selected = 1))),
      #######################################################
      fluidRow(
        column(8,
               selectInput("M_stage",h5("M_stage(M0/M1)"),
                           choices = list("M0" = 0,
                                          "M1" = 1),
                           selected = 1))),
      #######################################################
      
      fluidRow(
        column(8,
               sliderInput("Age",h5("Age(year)"),
                           min = 0,max = 95,
                           value = 42))),
      ####################################################
      fluidRow(
        column(8,
               numericInput("Size",h5("Size(mm)"),
                            min = 0,max = 150,value = 70))),
      ##########################################################
      actionButton("goButton", "Predict")
    ),
    
    mainPanel(
      print(""),
      plotOutput("piediagram")
    )
    
  ))