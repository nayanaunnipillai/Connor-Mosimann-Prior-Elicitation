server <- function(input, output, session) {
  
  observeEvent(input$start_button, {
    updateTabsetPanel(session, "navbar", selected = "Distributions")
  })
  
  output$category_inputs <- renderUI({
    k <- as.numeric(input$k)
    category_inputs <- list()
    
    category_inputs[[1]] <- tagList(
      h4(tags$strong("Category 1", style = "font-family: Candara, Calibri, sans-serif; font-weight: bold; color:#8B6508")),
      fluidRow(
        column(4, numericInput("q1", "Q1:", value = 0.1, min = 0.1, max = 0.9, step = 0.1)),
        column(4, numericInput("q2", "Q2:", value = 0.5, min = 0.1, max = 0.9, step = 0.1)),  
        column(4, numericInput("q3", "Q3:", value = 0.9, min = 0.1, max = 0.9, step = 0.1))  
      )
    )
    
    tagList(category_inputs)
  })
  
  value <- reactiveVal(FALSE) # reactive value to show conditionals
  
  observeEvent(input$next_button, {
    value(TRUE)
  })
  
  output$conditional_inputs <- renderUI({
    req(value())
    k <- as.numeric(input$k)
    if (as.numeric(input$q1) <= as.numeric(input$q2)) {
      Q1 <<- as.numeric(input$q1)
      Q2 <<- as.numeric(input$q2)
      Q3 <<- as.numeric(input$q3)
    }
    
    conditional_inputs <- list()
    Q1_star <<- rep(0, k-1)
    Q2_star <<- rep(0, k-1)
    Q3_star <<- rep(0, k-1)
    Q1N <<- rep(0, k)
    Q2N <<- rep(0, k)
    Q3N <<- rep(0, k)
    cond <<- numeric(k-1)
    q2p <<- rep(0, k-1)
    q2 <<- rep(0, k)
    
    
    cond[1]<<- 1 - Q2
    
    for (i in 2:(k - 1)) {
      if (i == 2) {
        Q1_star[i-1] <<- Q1 * cond[i-1]
        Q2_star[i-1] <<- Q2 * cond[i-1]
        Q3_star[i-1] <<- Q3 * cond[i-1]
      } else {
        cond[i-1] <<- cond[i-2] - Q2_star[i-2]
        Q1_star[i-1] <<- Q1 * cond[i-1]
        Q2_star[i-1] <<- Q2 * cond[i-1]
        Q3_star[i-1] <<- Q3 * cond[i-1]
      }
      
      
      
      # Conditional heading
      
      conditional_value <- paste("p", i, "|")
      for (j in 1:(i - 1)) {
        q2p[j] <<- Q2_star[i-1] 
        conditional_value <- paste("p", i, "|", paste(paste("p", 1:(i - 1), "=", ifelse(1:(i - 1) == 1, input[["q2"]], Q2_star[(i - 1)]), sep = ""), collapse = ", "))
      }
      
      
      conditional_inputs[[i - 1]] <- tagList(
        h4(tags$strong(paste("Category ", i), style = "font-family: Candara, Calibri, sans-serif; font-weight: bold;color:#8B6508")),
        h4(paste("Quartile values for", conditional_value)),
        fluidRow(
          column(4, numericInput(paste("q1p", i), "Q1*:", value = Q1_star[i-1], step=0.1, min=0, max=cond[i-1])),
          column(4, numericInput(paste("q2p", i), "Q2*:", value = Q2_star[i-1], step=0.1, min=0, max=cond[i-1])),
          column(4, numericInput(paste("q3p", i), "Q3*:", value = Q3_star[i-1], step=0.1, min=0, max=cond[i-1]))
        )
      )
    }
    
    tagList(conditional_inputs)
  })
  
  
  
  output$category_outputs <- renderUI({
    k <<- as.numeric(input$k)
    category_outputs <- lapply(1:(k-1), function(i) {
      local({
        fluidRow(
          column(width = 2, verbatimTextOutput(paste0("category_output", i))),
          column(width = 3, verbatimTextOutput(paste0("aB_output", i))),
          column(width = 3, verbatimTextOutput(paste0("bB_output", i))),
          column(width = 10, align = "center", plotOutput(paste0("plotB", i), width = "100%", height = "300px", click = "plot_click")),
          br()
        )
      })
    })
    do.call(tagList, category_outputs)
    
  })
  
  # Calculations
  
  observeEvent(input$calculate_button, {
    req(input$k)
    k <- as.numeric(input$k)
    aB <<- rep(0, k-1)
    bB <<- rep(0, k-1)
    #  aStarD <- numeric(k-1)
    N <- numeric(k-1)
    mu <- numeric(k)
    N1 <- 0
    a<- numeric(k)
    b<- numeric(k)
    pi_meanD <- numeric(k-1)
    pi_varianceD <- numeric(k)
    pi_covarianceD <- matrix(0, nrow = (k), ncol = (k))
    pi_correlationD <- matrix(0, nrow = (k), ncol = (k))
    
    
    Q1_star <<- rep(0, k-1) 
    Q2_star <<- rep(0, k-1) 
    Q3_star <<- rep(0, k-1) 
    
    if (as.numeric(input$q1) <= as.numeric(input$q2)) {
      Q1 <<- as.numeric(input$q1)
      Q2 <<- as.numeric(input$q2)
      Q3 <<- as.numeric(input$q3)
      for (i in 2:(k - 1)) {
        Q1_star[i - 1] <<- as.numeric(input[[paste("q1p", i)]])
        Q2_star[i - 1] <<- as.numeric(input[[paste("q2p", i)]])
        Q3_star[i - 1] <<- as.numeric(input[[paste("q3p", i)]])
        
      }
    }
    
    # Marginal quartiles
    
    Q1N[1] <<- Q1
    Q2N[1] <<- Q2
    Q3N[1] <<- Q3
    
    # Conditioned quartiles
    
    cond <<- 1 - Q2N[1]
    
    for (i in 2:(k - 1)) {
      if (i > 2) {
        cond <<- cond - Q2_star[i - 2]
      }
      Q1N[i] <<- Q1_star[i - 1] / cond
      Q2N[i] <<- Q2_star[i - 1] / cond
      Q3N[i] <<- Q3_star[i - 1] / cond
      
    }
    
    
    # Beta Optimization
    
    for (i in 1:(k-1)) {
      local({
        cat<- i
        #   c <- (1.34896^2 / 4) * ((Q2N[cat] * (1 - Q1N[cat]))^0.5 - (Q1N[cat] * (1 - Q2N[cat]))^0.5 + (Q3N[cat] * (1 - Q2N[cat]))^0.5 - (Q2N[cat] * (1 - Q3N[cat]))^0.5)^-2
        #    parsB <- c()
        #    parsB[1] <- c * Q2N[cat] + 1.0 / 4.0
        #    parsB[2] <- c * (1-Q2N[cat]) + 1.0 / 4.0
        
        parsB <- c(0.5, 0.5)
        
        LB <- c(0, 0)
        
        # Optimization function of Beta distribution
        
        funB <- function(x) {
          (Q1N[cat] - qbeta(0.25, x[1], x[2]))^2 +
            (Q2N[cat] - qbeta(0.5, x[1], x[2]))^2 +
            (Q3N[cat] - qbeta(0.75, x[1], x[2]))^2
        }
        
        solB <- solnp(pars = parsB, fun = funB, LB = LB, control = list(tol = 1e-10))
        
        aB[cat] <<- solB$pars[1]
        bB[cat] <<- solB$pars[2]
        
        output[[paste0("category_output", cat)]] <- renderPrint({
          cat("Category", cat)
        })
        
        output[[paste0("aB_output", cat)]] <- renderPrint({
          cat("alpha", cat, ":", aB[cat])
        })
        
        output[[paste0("bB_output", cat)]] <- renderPrint({
          cat("beta", cat, ":", bB[cat])
        })
        
        output[[paste0("plotB", cat)]] <- renderPlot({
          xB <- seq(0, 1, 0.001)
          yB <- dbeta(xB, aB[cat], bB[cat])
          plot(xB, yB, type = "l", col = "purple", lwd = 3, xlab = "p", ylab = "Prior density", main = paste("PDF of Beta distribution - Category", cat))
          Q1B <- qbeta(0.25, aB[cat], bB[cat], ncp = 0, log = FALSE)
          Q2B <- qbeta(0.5, aB[cat], bB[cat], ncp = 0, log = FALSE)
          Q3B <- qbeta(0.75, aB[cat], bB[cat], ncp = 0, log = FALSE)
          segments(Q1N[cat], 0, Q1N[cat], dbeta(Q1N[cat], aB[cat], bB[cat]), col = "green", lwd = 3)
          segments(Q2N[cat], 0, Q2N[cat], dbeta(Q2N[cat], aB[cat], bB[cat]), col = "green", lwd = 3)
          segments(Q3N[cat], 0, Q3N[cat], dbeta(Q3N[cat], aB[cat], bB[cat]), col = "green", lwd = 3)
          segments(Q1B, 0, Q1B, dbeta(Q1B, aB[cat], bB[cat]), col = "orange4", lwd = 3, lty = "dotted")
          segments(Q2B, 0, Q2B, dbeta(Q2B, aB[cat], bB[cat]), col = "orange4", lwd = 3, lty = "dotted")
          segments(Q3B, 0, Q3B, dbeta(Q3B, aB[cat], bB[cat]), col = "orange4", lwd = 3, lty = "dotted")
          legend("topright", legend = c("Assessed quartiles", "Calculated Quartiles"), col = c("green", "orange4"), lty = c("solid", "dotted"), lwd = 3)
        })
        
      })   # local
      
    }   # for loop
    
    # Hyperparameters of Dirichlet distribution
    sumalpha=0
    for(i in 1:(k-1)){
      # a[i] <- aB[i]
      b[i] <- bB[i]
      sumalpha=sumalpha+aB[i]
      N[i] <- sumalpha + bB[i]                                           # N
      mu[i] <- aB[i]/ (aB[i]+bB[i])                                          # Standard mean
    }
    
    N1 <- sum(N) / (k-1)                                                 # Normalized N
    a[1]=N1*mu[1]
    suma=0
    for(i in 2:(k-1)){
      suma=suma+a[i-1]
      a[i] <- (N1-suma )*mu[i]
      mu[i]<- a[i]/N1
    }
    a[k]=N1-suma-a[k-1]
    mu[k]=a[k]/N1
    pi_varianceD <- a * (N1 - a) / (N1^2 * (N1 + 1))
    
    
    
    for (i in 1:k) {
      for (j in 1:k) {
        if(i == j) {
          pi_covarianceD[i, j] <- pi_varianceD[i]
        } else {
          pi_covarianceD[i, j] <- (-a[i] * a[j]) / (N1^2 * (N1 + 1))
        }
      }
    }
    
    pi_correlationD <- cov2cor(pi_covarianceD)
    
    output$a_outputD <- renderPrint({
      cat("a:", a)
    })
    
    output$N_outputD <- renderPrint({
      cat(" N:", N1)
    })
    
    output$mean_outputD <- renderPrint({
      cat("Mean:", mu)
    })
    
    output$variance_outputD <- renderPrint({
      cat("Variance:", pi_varianceD)
    })
    
    output$covariance_outputD <- renderPrint({
      cat("Covariance Matrix:\n")
      print(pi_covarianceD)
    })
    
    output$correlation_outputD <- renderPrint({
      cat("Correlation Matrix:\n")
      print(pi_correlationD)
    })
    
    color_palette1 <- colorRampPalette(c("#17becf", "#ff7f0e", "#8c564b"))(8)
    output$correlation_plotD <- renderPlot({
      corrplot(pi_correlationD, 
               method = "circle", 
               addrect = 2, 
               type = "lower", 
               tl.col = "black",
               col = color_palette1)
    })
    
    
    # Hyperparamters of Connor-Mosimann
    
    for(i in 1:(k-1)){
      a[i] <- aB[i]
      b[i] <- bB[i]
    }
    
    output$a_outputC <- renderPrint({
      cat("a:", aB)
    })
    
    output$b_outputC <- renderPrint({
      cat("b:", bB)
    })
    
    
    set.seed(123)
    
    R <- 1000000
    
    samples <- matrix(0, nrow = R, ncol = k)
    CMsamples <- matrix(0, nrow = R, ncol = k)
    
    #    print(samples)
    
    for (i in 1:(k-1)) {
      samples[, i] <- rbeta(R,  aB[i], bB[i])
    }
    
    CMsamples[, 1] <- samples[, 1] 
    Zprod<-1
    for (i in 2:(k-1)) {
      Zprod= Zprod*(1-samples[, i-1])
      CMsamples[, i] <- samples[, i]*Zprod
    }
    CMsamples[, k] <- Zprod*(1-samples[, k-1])
    
    
    pi_meanCM <- colMeans(CMsamples)         # Mean
    
    pi_varianceCM <- apply(CMsamples, 2, var)  # Variance
    
    pi_covarianceCM <- cov(CMsamples)
    
    pi_correlationCM <- cor(CMsamples)
    
    
    
    output$mean_outputCM <- renderPrint({
      cat("Mean:", pi_meanCM)
    })
    
    output$variance_outputCM <- renderPrint({
      cat("Variance:", pi_varianceCM)
    })
    
    output$covariance_outputCM <- renderPrint({
      cat("Covariance Matrix:\n")
      print(pi_covarianceCM)
    })
    
    output$correlation_outputCM <- renderPrint({
      cat("Correlation Matrix:\n")
      print(pi_correlationCM)
    })
    
    color_palette4 <- brewer.pal(9, "YlGnBu")
    
    
    output$correlation_plotCM <- renderPlot({
      corrplot(pi_correlationCM, 
               method = "circle", 
               addrect = 2, 
               type = "lower", 
               tl.col = "black",
               col = color_palette4)
    })
    
    
    
  })
}