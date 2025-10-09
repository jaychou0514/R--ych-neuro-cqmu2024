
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
  titlePanel("Predictive modeling of SAH"),     #Big title
  sidebarLayout(             #Border Layout
    sidebarPanel(
      #######################################################
      fluidRow(
        column(8,
               selectInput("GCS", h5("GCS"),
                           choices = list("13-15" = 1,
                                          "8-12" = 2,
                                          "3-7" = 3),
                           selected = 1))),
      
      #####################################################
      fluidRow(
        column(8,
               selectInput("Modifiedfisher", h5("Modified Fisher Scale"),
                           choices = list("I, II" = 1,
                                          "III, IV" = 2),
                           selected = 1))),
      #######################################################
      fluidRow(
        column(8,
               selectInput("Wfns", h5("WFNS Grade"),
                           choices = list("I, II, III" = 1,
                                          "IV, V" = 2),
                           selected = 1))),
      #######################################################
      
      fluidRow(
        column(8,
               selectInput("PNI", h5("PNI"),
                           choices = list("<40.7" = 1,
                                          "40.7-45.0" = 2,
                                          "45.0-48.8" = 3,
                                          ">48.8" = 4),
                           selected = 1))),
      ####################################################
      fluidRow(
        column(8,
               selectInput("NAR", h5("NAR"),
                           choices = list("<0.17" = 1,
                                          "0.17-0.24" = 2,
                                          "0.24-0.31" = 3,
                                          ">0.31" = 4),
                           selected = 1))),
      ##########################################################
      fluidRow(
        column(8,
               selectInput("CLR", h5("CLR"),
                           choices = list("<1.59" = 1,
                                          "1.59-4.81" = 2,
                                          "4.81-18.4" = 3,
                                          ">18.4" = 4),
                           selected = 1))),
      ##########################################################
      fluidRow(
        column(8,
               selectInput("SII", h5("SII"),
                           choices = list("<1084.4" = 1,
                                          "1084.4-1860.8" = 2,
                                          "1860.8-3037.3" = 3,
                                          ">3037.3" = 4),
                           selected = 1))),
      ##########################################################
      fluidRow(
        column(8,
               selectInput("Procalcitonin", h5("Procalcitonin"),
                           choices = list("<0.04" = 1,
                                          "0.04-0.12" = 2,
                                          "0.12-0.43" = 3,
                                          ">0.43" = 4),
                           selected = 1))),
      ##########################################################
      fluidRow(
        column(8,
               selectInput("PLR", h5("PLR"),
                           choices = list("<133.7" = 1,
                                          "133.7-208" = 2,
                                          "208-295" = 3,
                                          ">295" = 4),
                           selected = 1))),
      ##########################################################
      actionButton("goButton", "Predict")
    ),
    
    mainPanel(
      print(""),
      plotOutput("piediagram")
      )
   
))

#define server
server <- function(input,output){observeEvent(input$goButton, {
  output$piediagram<-renderPlot({
    
    var=c("Result","Modifiedfisher","GCS","PNI","NAR","CLR","SII","Procalcitonin","Wfns","PLR")
    
    data=read.csv("data.csv",header = T,encoding = "GBK")
    colnames(data)
    
    data$Result = factor(data$Result,levels = c(0,1),labels = c('No','Yes'))
    
    set.seed(52)
    inTrain = createDataPartition(y=data[,"Result"], p=0.7, list=F)
    traindata = data[inTrain,]
    testdata = data[-inTrain,]
    
    
    dev = traindata[,var]
    
    
    set.seed(520)
    train.control <- trainControl(method = 'repeatedcv',
                                  number = 10, 
                                  repeats = 5, 
                                  classProbs = TRUE, 
                                  summaryFunction = twoClassSummary)
    
   
    gbm.tune.grid = expand.grid(n.trees = 100, interaction.depth = 3,shrinkage = 0.1, n.minobsinnode = 5)
    
    
    
    load("model.RData")
    
    ###############################################################
    vaddata=data.frame(Modifiedfisher=input$Modifiedfisher,GCS=input$GCS,
                       PNI=input$PNI,NAR=input$NAR,CLR =input$CLR,SII=input$SII,Procalcitonin=input$Procalcitonin,Wfns=input$Wfns,PLR=input$PLR)  
    
    vaddata <- as.data.frame(lapply(vaddata, function(x) {
      if (is.character(x)) {
        return(as.numeric(x))
      }
      return(x)
    }))
    #######################################################
    
   
    
    test_pro = predict(model, newdata = vaddata, type = 'prob')[2]
    test_pro = as.numeric(test_pro[,1])
    
    
    ratio = c(test_pro*100,(1-test_pro)*100)
    prognosis = c("Favorable", "Unfavorable")
    
    A = data.frame(ratio, prognosis)
    A$ratio=round(A$ratio)
    ggplot(A)+
      geom_arc_bar(data=A,
                   stat = "pie",
                   aes(x0=0,y0=0,r0=1,r=2,
                       amount=ratio,fill=prognosis
                   ))+
      theme_bw()+
      theme(
        axis.text = element_blank(),
        axis.title.x = element_blank(),
        axis.title.y = element_blank(),
        panel.background = element_blank(),
        panel.grid.minor.y = element_blank(),
        panel.grid.minor.x = element_blank(),
        panel.grid.major = element_blank(),
        plot.background = element_blank(),
        panel.border = element_blank(),
        legend.position = "top",
        legend.text = element_text(size = 25),
        legend.spacing.x = unit(1,"cm"),
        legend.key.width = unit(1, "cm"),
        plot.title = element_text(hjust=0.5,face = "bold",size = 8),
        legend.title = element_blank()
      )+
      #labs(title = "Male individuals")+
      scale_x_continuous(breaks = NULL)+
      scale_y_continuous(breaks = NULL)+
      scale_fill_manual(values=c("#0099B4FF", "#ED0000FF"),
                        breaks=c("Favorable","Unfavorable"))+
      geom_text(x=0.1, y=0.3, label ="Favorable", fontface=2,size=9)+
      geom_text(x=0.1, y=-0.3, label =scales::percent(test_pro, 0.01),
                fontface=2,size=9)
    })
   })
  
}

#run APP
shinyApp(ui = ui,server = server)



