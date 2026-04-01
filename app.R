#
# This is a Shiny web application. You can run the application by clicking
# the 'Run App' button above.
#
# Find out more about building applications with Shiny here:
#
#    https://shiny.posit.co/
#

library(shiny)
library(bslib)
ui <- navbarPage(
  title = "Teoría de Decisiones",
  
  theme = bs_theme(
    version = 5,
    bootswatch = "flatly",
    primary = "#2C7BE5"
  ),
  
  #--------------------------
  # FUNDAMENTOS
  #--------------------------
  
  tabPanel("Fundamentos",
           
           fluidRow(
             column(12,
                    div(
                      style="background:#e8f1ff; padding:40px; border-radius:15px; text-align:center;",
                      
                      h1("Teoría de Decisiones"),
                      
                      p("La teoría de decisiones permite elegir la mejor alternativa cuando existen distintos escenarios."),
                      
                      br(),
                      
                      span(class="badge bg-primary","Maximax"),
                      span(class="badge bg-success","Maximin"),
                      span(class="badge bg-warning text-dark","Laplace"),
                      span(class="badge bg-info text-dark","Valor Esperado"),
                      span(class="badge bg-danger","Bayes")
                    )
             )
           )
  ),
  
  #--------------------------
  # MATRIZ
  #--------------------------
  
  tabPanel("Matriz",
           
           br(),
           
           card(
             card_header("Matriz de decisiones"),
             card_body(
               tableOutput("tabla")
             )
           )
  ),
  
  #--------------------------
  # CRITERIOS HORIZONTALES
  #--------------------------
  
  tabPanel("Análisis de decisión",
           
           br(),
           
           fluidRow(
             
             # CRITERIOS
             column(3,
                    card(
                      style="background:#e3f2fd",
                      card_header("Criterios"),
                      
                      card_body(
                        
                        h4("Maximax"),
                        verbatimTextOutput("maximax"),
                        
                        h4("Maximin"),
                        verbatimTextOutput("maximin"),
                        
                        h4("Laplace"),
                        verbatimTextOutput("laplace")
                        
                      )
                    )
             ),
             
             # VALOR ESPERADO
             column(3,
                    card(
                      style="background:#e8f5e9",
                      card_header("Valor Esperado"),
                      
                      card_body(
                        verbatimTextOutput("valor")
                      )
                    )
             ),
             
             # VEIP
             column(3,
                    card(
                      style="background:#fff3cd",
                      card_header("VEIP"),
                      
                      card_body(
                        verbatimTextOutput("veip")
                      )
                    )
             ),
             
             # BAYES
             column(3,
                    card(
                      style="background:#fde2e2",
                      card_header("Bayes"),
                      
                      card_body(
                        verbatimTextOutput("bayes")
                      )
                    )
             )
             
           )
           
  ),
  
  #--------------------------
  # GRAFICO
  #--------------------------
  
  tabPanel("Gráfico",
           
           br(),
           
           card(
             card_header("Comparación de Alternativas"),
             card_body(
               plotOutput("grafico", height="400px")
             )
           )
           
  )
  
)

#--------------------------
# SERVER
#--------------------------

server <- function(input, output) {
  
  decisiones <- matrix(c(80,50,30,
                         60,40,20,
                         100,20,-10),
                       nrow=3, byrow=TRUE)
  
  rownames(decisiones) <- c("Alternativa A","Alternativa B","Alternativa C")
  colnames(decisiones) <- c("Alta","Media","Baja")
  
  prob <- c(0.4,0.4,0.2)
  
  output$tabla <- renderTable({
    decisiones
  }, rownames = TRUE)
  
  output$maximax <- renderPrint({
    apply(decisiones,1,max)
  })
  
  output$maximin <- renderPrint({
    apply(decisiones,1,min)
  })
  
  output$laplace <- renderPrint({
    rowMeans(decisiones)
  })
  
  output$valor <- renderPrint({
    decisiones %*% prob
  })
  
  output$veip <- renderPrint({
    
    valor_con_info <- max(decisiones)
    
    valor_sin_info <- max(decisiones %*% prob)
    
    valor_con_info - valor_sin_info
    
  })
  
  output$bayes <- renderPrint({
    
    bayes <- decisiones %*% prob
    
    bayes
    
  })
  
  output$grafico <- renderPlot({
    
    barplot(apply(decisiones,1,max),
            
            col=c("#2C7BE5","#00A65A","#F39C12"),
            
            main="Comparación de decisiones",
            
            ylab="Beneficio")
    
  })
  
}