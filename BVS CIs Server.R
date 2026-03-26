library(shiny)

shinyServer(
  function(input, output) {
    
  #  output$text1 <- renderText({ 
   #   paste("You have selected data type", input$choice)
   # })
    
    
  #  output$text2 <- renderText({ 
  #    paste("You have selected the sample size to change as", input$var)
   # })
    
  #  output$typeplot <- renderText({input$choice})
   # output$typeplot2<-renderText({input$choice2})
    

    output$plot1 <- renderPlot({
      ####################################################################
      ####################################################################
      ###############################INPUTS###############################
      ####################################################################
      #Inputs
      n1 <-switch(input$var, 
                  "Number of participants" = as.numeric(seq(from=input$rangen1[1], to=input$rangen1[2], by=1)),
                  "Number of observations" = as.numeric(input$n1),
                  "Number of assessments" = as.numeric(input$n1)
      )
      n2 <-switch(input$var, 
                  "Number of participants" = as.numeric(input$n2),
                  "Number of observations" = as.numeric(seq(from=input$rangen2[1], to=input$rangen2[2], by=1)),
                  "Number of assessments" = as.numeric(input$n2)
      )
      n3 <-switch(input$var, 
                  "Number of participants" = as.numeric(input$n3),
                  "Number of observations" = as.numeric(input$n3),
                  "Number of assessments" = as.numeric(seq(from=input$rangen3[1], to=input$rangen3[2], by=1))
      )
      res_SD_A <-switch(input$var, 
                        "Number of participants" = as.numeric(sqrt(log(1+(input$sa/100)^2))),
                        "Number of observations" = as.numeric(sqrt(log(1+(input$sa/100)^2))),
                        "Number of assessments" = as.numeric(sqrt(log(1+(input$sa/100)^2)))
      )
      res_SD_I <-switch(input$var, 
                        "Number of participants" = as.numeric(sqrt(log(1+(input$si/100)^2))),
                        "Number of observations" = as.numeric(sqrt(log(1+(input$si/100)^2))),
                        "Number of assessments" = as.numeric(sqrt(log(1+(input$si/100)^2)))
      )
      res_SD_G <-switch(input$var, 
                        "Number of participants" = as.numeric(sqrt(log(1+(input$sg/100)^2))),
                        "Number of observations" = as.numeric(sqrt(log(1+(input$sg/100)^2))),
                        "Number of assessments" = as.numeric(sqrt(log(1+(input$sg/100)^2)))
      )
      loop <- switch(input$var, 
                     "Number of participants" = as.numeric(seq(from=input$rangen1[1], to=input$rangen1[2], by=1)),
                     "Number of observations" = as.numeric(seq(from=input$rangen2[1], to=input$rangen2[2], by=1)),
                     "Number of assessments" = as.numeric(seq(from=input$rangen3[1], to=input$rangen3[2], by=1))
      )
      xlab <- switch(input$var, 
                     "Number of participants" = "Number of participants",
                     "Number of observations" = "Number of observations",
                     "Number of assessments" = "Number of assessments"
      )
      
      mean<-switch(input$choice,
                   "Normal"=as.numeric(input$mean),
                   "Log-Normal"=as.numeric(10)
      )
      
      alpha<-as.numeric(input$alpha)
      loop1 <- switch(input$var, 
                     "Number of participants" = loop,
                     "Number of observations" = loop,
                     "Number of assessments" = loop
      )
      
      
      #####################################################################
      #####################################################################
      #####################CONFIDIENCE INTERVALS ##########################
      #####################################################################
      
      #degrees of freedom
      
      G<-n1-1
      I<-(n2-1)*n1
      A<-(n3-1)*n1*n2
      T<-n1*n2*n3-1
      
      #S
      
      S_G<-sqrt((res_SD_A^2)+(n3*(res_SD_I^2))+(n2*n3*(res_SD_G^2)))
      S_I<-sqrt(res_SD_A^2+(n3*res_SD_I^2))
      S_A<-sqrt(res_SD_A^2)
      
      
      #alpha
      
      alpha2<-alpha/200
      
      #G
      G_G<-1-(1/qf(alpha2, G, Inf, lower.tail=FALSE))
      G_I<-1-(1/qf(alpha2, I, Inf, lower.tail=FALSE))
      G_A<-1-(1/qf(alpha2, A, Inf, lower.tail=FALSE))
      
      #H
      H_G<-(1/qf(1-alpha2, G, Inf, lower.tail=FALSE))-1
      H_I<-(1/qf(1-alpha2, I, Inf, lower.tail=FALSE))-1
      H_A<-(1/qf(1-alpha2, A, Inf, lower.tail=FALSE))-1
      
      #G
      G_GI<-(((qf(alpha2, G, I, lower.tail=FALSE)-1)^2)- (G_G^2*qf(alpha2, G, I, lower.tail=FALSE)^2)-H_I^2)/ qf(alpha2, G, I, lower.tail=FALSE)
      G_IA<-(((qf(alpha2, I, A, lower.tail=FALSE)-1)^2)- (G_I^2*qf(alpha2, I, A, lower.tail=FALSE)^2)-H_A^2)/ qf(alpha2, I, A, lower.tail=FALSE)
      
      #H
      H_GI<-(((1-qf(1-alpha2, G, I, lower.tail=FALSE))^2)- (H_G^2*qf(1-alpha2, G, I, lower.tail=FALSE)^2)-G_I^2)/ qf(1-alpha2, G, I, lower.tail=FALSE)
      H_IA<-(((1-qf(1-alpha2, I, A, lower.tail=FALSE))^2)- (H_I^2*qf(1-alpha2, I, A, lower.tail=FALSE)^2)-G_A^2)/ qf(1-alpha2, I, A, lower.tail=FALSE)
      
      #V
      V_GL<-G_G^2*S_G^4+H_I^2*S_I^4+G_GI*S_G^2*S_I^2
      V_GU<-H_G^2*S_G^4+G_I^2*S_I^4+H_GI*S_G^2*S_I^2
      V_IL<-G_I^2*S_I^4+H_A^2*S_A^4+G_IA*S_I^2*S_A^2
      V_IU<-H_I^2*S_I^4+G_A^2*S_A^4+H_IA*S_I^2*S_A^2
      
      var_A_LB<-S_A^2/qf(alpha2, A, Inf, lower.tail=FALSE)
      var_A_UB<-S_A^2/qf(1-alpha2, A, Inf, lower.tail=FALSE)
      var_I_LB<-(S_I^2-S_A^2-sqrt(V_IL))/n3
      var_I_UB<-(S_I^2-S_A^2+sqrt(V_IU))/n3
      var_G_LB<-(S_G^2-S_I^2-sqrt(V_GL))/(n2*n3)
      var_G_UB<-(S_G^2-S_I^2+sqrt(V_GU))/(n2*n3)
      
      
      SD_A_CIL<-sqrt(var_A_LB)
      SD_A_CIU<-sqrt(var_A_UB)
      SD_I_CIL<-sqrt(var_I_LB)
      SD_I_CIU<-sqrt(var_I_UB)
      SD_G_CIL<-sqrt(var_G_LB)
      SD_G_CIU<-sqrt(var_G_UB)
      
      
      #####################################################################
      #####################################################################
      #####################UPPER AND LOWER CIS#############################
      #####################################################################
      
      ######SD_A
      #lower CI
      SD_A_CIL
      #upper CI
      SD_A_CIU
      
      #SD_I
      #lower CI
      SD_I_CIL
      #upper CI
      SD_I_CIU
      
      #SD_G
      #lower CI
      SD_G_CIL
      #upper CI
      SD_G_CIU
      
     yvals <- switch(input$var, 
                      "Number of participants" = rep(res_SD_A[1], length(loop)),
                      "Number of observations" = rep(res_SD_A[1], length(loop)),
                      "Number of assessments" = rep(res_SD_A[1], length(loop))
     )
      
     int <- switch(input$var, 
                     "Number of participants" =res_SD_A,
                     "Number of observations" = res_SD_A,
                     "Number of assessments" = res_SD_A
     )
     
     slo <- switch(input$var, 
                     "Number of participants" = 0,
                     "Number of observations" = 0,
                     "Number of assessments" = 0
     )
     a<-which(is.na(SD_I_CIL)==FALSE)
     b<-which(is.na(yvals)==FALSE)
     c<-which(is.na(SD_I_CIU)==FALSE)
     d<-Reduce(intersect, list(a,b,c))
      
      
      plot(loop1[d], yvals[d], lty=3, col="cadetblue", ylab="Analytical SD", xlab=xlab, ylim=c(min(SD_A_CIL[d]), max(SD_A_CIU[d])))
      abline(int, slo)
      lines(loop1[d], SD_A_CIU[d], lty=3, lwd=1,col="cadetblue4")
      lines(loop1[d], SD_A_CIL[d], lty=3, lwd=1,col="cadetblue4")
    })
    
    output$plot2 <- renderPlot({
      ####################################################################
      ####################################################################
      ###############################INPUTS###############################
      ####################################################################
      #Inputs
      n1 <-switch(input$var, 
                  "Number of participants" = as.numeric(seq(from=input$rangen1[1], to=input$rangen1[2], by=1)),
                  "Number of observations" = as.numeric(input$n1),
                  "Number of assessments" = as.numeric(input$n1),
                  "Analytical variability (CV %)" = as.numeric(input$n1),
                  "Within-individual variability (CV %)"= as.numeric(input$n1),
                  "Between-individual variability (CV %)"=as.numeric(input$n1)
      )
      n2 <-switch(input$var, 
                  "Number of participants" = as.numeric(input$n2),
                  "Number of observations" = as.numeric(seq(from=input$rangen2[1], to=input$rangen2[2], by=1)),
                  "Number of assessments" = as.numeric(input$n2),
                  "Analytical variability (CV %)" = as.numeric(input$n2),
                  "Within-individual variability (CV %)"= as.numeric(input$n2),
                  "Between-individual variability (CV %)"=as.numeric(input$n2)
      )
      n3 <-switch(input$var, 
                  "Number of participants" = as.numeric(input$n3),
                  "Number of observations" = as.numeric(input$n3),
                  "Number of assessments" = as.numeric(seq(from=input$rangen3[1], to=input$rangen3[2], by=1)),
                  "Analytical variability (CV %)" = as.numeric(input$n3),
                  "Within-individual variability (CV %)"= as.numeric(input$n3),
                  "Between-individual variability (CV %)"=as.numeric(input$n3)
      )
      res_SD_A <-switch(input$var, 
                        "Number of participants" = as.numeric(sqrt(log(1+(input$sa/100)^2))),
                        "Number of observations" = as.numeric(sqrt(log(1+(input$sa/100)^2))),
                        "Number of assessments" = as.numeric(sqrt(log(1+(input$sa/100)^2))),
                        "Analytical variability (CV %)" = as.numeric(seq(from=sqrt(log(1+(input$rangesa[1]/100)^2)), to=sqrt(log(1+(input$rangesa[2]/100)^2)), by=0.001)),
                        "Within-individual variability (CV %)"= as.numeric(sqrt(log(1+(input$sa/100)^2))),
                        "Between-individual variability (CV %)"=as.numeric(sqrt(log(1+(input$sa/100)^2)))
      )
      res_SD_I <-switch(input$var, 
                        "Number of participants" = as.numeric(sqrt(log(1+(input$si/100)^2))),
                        "Number of observations" = as.numeric(sqrt(log(1+(input$si/100)^2))),
                        "Number of assessments" = as.numeric(sqrt(log(1+(input$si/100)^2))),
                        "Analytical variability (CV %)" = as.numeric(sqrt(log(1+(input$si/100)^2))),
                        "Within-individual variability (CV %)"= as.numeric(seq(from=sqrt(log(1+(input$rangesi[1]/100)^2)), to=sqrt(log(1+(input$rangesi[2]/100)^2)), by=0.001)),
                        "Between-individual variability (CV %)"=as.numeric(sqrt(log(1+(input$si/100)^2)))
      )
      res_SD_G <-switch(input$var, 
                        "Number of participants" = as.numeric(sqrt(log(1+(input$sg/100)^2))),
                        "Number of observations" = as.numeric(sqrt(log(1+(input$sg/100)^2))),
                        "Number of assessments" = as.numeric(sqrt(log(1+(input$sg/100)^2))),
                        "Analytical variability (CV %)" = as.numeric(sqrt(log(1+(input$sg/100)^2))),
                        "Within-individual variability (CV %)"= as.numeric(sqrt(log(1+(input$sg/100)^2))),
                        "Between-individual variability (CV %)"=as.numeric(seq(from=sqrt(log(1+(input$rangesg[1]/100)^2)), to=sqrt(log(1+(input$rangesg[2]/100)^2)), by=0.001))
      )
      loop <- switch(input$var, 
                     "Number of participants" = as.numeric(seq(from=input$rangen1[1], to=input$rangen1[2], by=1)),
                     "Number of observations" = as.numeric(seq(from=input$rangen2[1], to=input$rangen2[2], by=1)),
                     "Number of assessments" = as.numeric(seq(from=input$rangen3[1], to=input$rangen3[2], by=1)),
                     "Analytical variability (CV %)" = as.numeric(seq(from=sqrt(log(1+(input$rangesa[1]/100)^2)), to=sqrt(log(1+(input$rangesa[2]/100)^2)), by=0.001)),
                     "Within-individual variability (CV %)"= as.numeric(seq(from=sqrt(log(1+(input$rangesi[1]/100)^2)), to=sqrt(log(1+(input$rangesi[2]/100)^2)), by=0.001)),
                     "Between-individual variability (CV %)"=as.numeric(seq(from=sqrt(log(1+(input$rangesg[1]/100)^2)), to=sqrt(log(1+(input$rangesg[2]/100)^2)), by=0.001))
      )
      xlab <- switch(input$var, 
                     "Number of participants" = "Number of participants",
                     "Number of observations" = "Number of observations",
                     "Number of assessments" = "Number of assessments",
                     "Analytical variability (CV %)" = "Analytical variability (CV %)",
                     "Within-individual variability (CV %)"= "Within-individual variability (CV %)",
                     "Between-individual variability (CV %)"= "Between-individual variability (CV %)"
      )
      
      mean<-switch(input$choice,
                   "Normal"=as.numeric(input$mean),
                   "Log-Normal"=as.numeric(10)
      )
      
      alpha<-as.numeric(input$alpha)
      loop1 <- switch(input$var, 
                      "Number of participants" = loop,
                      "Number of observations" = loop,
                      "Number of assessments" = loop,
                      "Analytical variability (CV %)" = loop*100,
                      "Within-individual variability (CV %)"= loop*100,
                      "Between-individual variability (CV %)"=loop*100
      )
      
      
      
      #####################################################################
      #####################################################################
      #####################CONFIDIENCE INTERVALS ##########################
      #####################################################################
      
      #degrees of freedom
      
      G<-n1-1
      I<-(n2-1)*n1
      A<-(n3-1)*n1*n2
      T<-n1*n2*n3-1
      
      #S
      
      S_G<-sqrt((res_SD_A^2)+(n3*(res_SD_I^2))+(n2*n3*(res_SD_G^2)))
      S_I<-sqrt(res_SD_A^2+(n3*res_SD_I^2))
      S_A<-sqrt(res_SD_A^2)
      
      
      #alpha
      
      alpha2<-alpha/200
      
      #G
      G_G<-1-(1/qf(alpha2, G, Inf, lower.tail=FALSE))
      G_I<-1-(1/qf(alpha2, I, Inf, lower.tail=FALSE))
      G_A<-1-(1/qf(alpha2, A, Inf, lower.tail=FALSE))
      
      #H
      H_G<-(1/qf(1-alpha2, G, Inf, lower.tail=FALSE))-1
      H_I<-(1/qf(1-alpha2, I, Inf, lower.tail=FALSE))-1
      H_A<-(1/qf(1-alpha2, A, Inf, lower.tail=FALSE))-1
      
      #G
      G_GI<-(((qf(alpha2, G, I, lower.tail=FALSE)-1)^2)- (G_G^2*qf(alpha2, G, I, lower.tail=FALSE)^2)-H_I^2)/ qf(alpha2, G, I, lower.tail=FALSE)
      G_IA<-(((qf(alpha2, I, A, lower.tail=FALSE)-1)^2)- (G_I^2*qf(alpha2, I, A, lower.tail=FALSE)^2)-H_A^2)/ qf(alpha2, I, A, lower.tail=FALSE)
      
      #H
      H_GI<-(((1-qf(1-alpha2, G, I, lower.tail=FALSE))^2)- (H_G^2*qf(1-alpha2, G, I, lower.tail=FALSE)^2)-G_I^2)/ qf(1-alpha2, G, I, lower.tail=FALSE)
      H_IA<-(((1-qf(1-alpha2, I, A, lower.tail=FALSE))^2)- (H_I^2*qf(1-alpha2, I, A, lower.tail=FALSE)^2)-G_A^2)/ qf(1-alpha2, I, A, lower.tail=FALSE)
      
      #V
      V_GL<-G_G^2*S_G^4+H_I^2*S_I^4+G_GI*S_G^2*S_I^2
      V_GU<-H_G^2*S_G^4+G_I^2*S_I^4+H_GI*S_G^2*S_I^2
      V_IL<-G_I^2*S_I^4+H_A^2*S_A^4+G_IA*S_I^2*S_A^2
      V_IU<-H_I^2*S_I^4+G_A^2*S_A^4+H_IA*S_I^2*S_A^2
      
      var_A_LB<-S_A^2/qf(alpha2, A, Inf, lower.tail=FALSE)
      var_A_UB<-S_A^2/qf(1-alpha2, A, Inf, lower.tail=FALSE)
      var_I_LB<-(S_I^2-S_A^2-sqrt(V_IL))/n3
      var_I_UB<-(S_I^2-S_A^2+sqrt(V_IU))/n3
      var_G_LB<-(S_G^2-S_I^2-sqrt(V_GL))/(n2*n3)
      var_G_UB<-(S_G^2-S_I^2+sqrt(V_GU))/(n2*n3)
      
      
      SD_A_CIL<-sqrt(var_A_LB)
      SD_A_CIU<-sqrt(var_A_UB)
      SD_I_CIL<-sqrt(var_I_LB)
      SD_I_CIU<-sqrt(var_I_UB)
      SD_G_CIL<-sqrt(var_G_LB)
      SD_G_CIU<-sqrt(var_G_UB)
      
      
      #####################################################################
      #####################################################################
      #####################UPPER AND LOWER CIS#############################
      #####################################################################
      
      ######SD_A
      #lower CI
      SD_A_CIL
      #upper CI
      SD_A_CIU
      
      #SD_I
      #lower CI
      SD_I_CIL
      #upper CI
      SD_I_CIU
      
      #SD_G
      #lower CI
      SD_G_CIL
      #upper CI
      SD_G_CIU
      
      yvals <- switch(input$var, 
                      "Number of participants" = rep(res_SD_I[1], length(loop)),
                      "Number of observations" = rep(res_SD_I[1], length(loop)),
                      "Number of assessments" = rep(res_SD_I[1], length(loop)),
                      "Analytical variability (CV %)" = rep(res_SD_I[1], length(loop)),
                      "Within-individual variability (CV %)"= res_SD_I ,
                      "Between-individual variability (CV %)"=rep(res_SD_I[1], length(loop))
      )
      
      int <- switch(input$var, 
                    "Number of participants" =res_SD_I,
                    "Number of observations" = res_SD_I,
                    "Number of assessments" = res_SD_I,
                    "Analytical variability (CV %)" = res_SD_I,
                    "Within-individual variability (CV %)"= 0,
                    "Between-individual variability (CV %)"=res_SD_I
      )
      
      slo <- switch(input$var, 
                    "Number of participants" = 0,
                    "Number of observations" = 0,
                    "Number of assessments" = 0,
                    "Analytical variability (CV %)" = 0,
                    "Within-individual variability (CV %)"= 1/100,
                    "Between-individual variability (CV %)"=0
      )
      
      a<-which(is.na(SD_I_CIL)==FALSE)
      b<-which(is.na(yvals)==FALSE)
      c<-which(is.na(SD_I_CIU)==FALSE)
      d<-Reduce(intersect, list(a,b,c))
      
      plot(loop1[d], yvals[d], lty=3, col="cadetblue", ylab="Within-indivudual SD", xlab=xlab, ylim=c(min(SD_I_CIL[d]),  max(SD_I_CIU[d])))
      abline(int, slo)
      lines(loop1[d], SD_I_CIU[d], lty=3, lwd=1,col="cadetblue4")
      lines(loop1[d], SD_I_CIL[d], lty=3, lwd=1,col="cadetblue4")
    })
    
    
    output$plot3 <- renderPlot({
      ####################################################################
      ####################################################################
      ###############################INPUTS###############################
      ####################################################################
      #Inputs
      n1 <-switch(input$var, 
                  "Number of participants" = as.numeric(seq(from=input$rangen1[1], to=input$rangen1[2], by=1)),
                  "Number of observations" = as.numeric(input$n1),
                  "Number of assessments" = as.numeric(input$n1),
                  "Analytical variability (CV %)" = as.numeric(input$n1),
                  "Within-individual variability (CV %)"= as.numeric(input$n1),
                  "Between-individual variability (CV %)"=as.numeric(input$n1)
      )
      n2 <-switch(input$var, 
                  "Number of participants" = as.numeric(input$n2),
                  "Number of observations" = as.numeric(seq(from=input$rangen2[1], to=input$rangen2[2], by=1)),
                  "Number of assessments" = as.numeric(input$n2),
                  "Analytical variability (CV %)" = as.numeric(input$n2),
                  "Within-individual variability (CV %)"= as.numeric(input$n2),
                  "Between-individual variability (CV %)"=as.numeric(input$n2)
      )
      n3 <-switch(input$var, 
                  "Number of participants" = as.numeric(input$n3),
                  "Number of observations" = as.numeric(input$n3),
                  "Number of assessments" = as.numeric(seq(from=input$rangen3[1], to=input$rangen3[2], by=1)),
                  "Analytical variability (CV %)" = as.numeric(input$n3),
                  "Within-individual variability (CV %)"= as.numeric(input$n3),
                  "Between-individual variability (CV %)"=as.numeric(input$n3)
      )
      res_SD_A <-switch(input$var, 
                        "Number of participants" = as.numeric(sqrt(log(1+(input$sa/100)^2))),
                        "Number of observations" = as.numeric(sqrt(log(1+(input$sa/100)^2))),
                        "Number of assessments" = as.numeric(sqrt(log(1+(input$sa/100)^2))),
                        "Analytical variability (CV %)" = as.numeric(seq(from=sqrt(log(1+(input$rangesa[1]/100)^2)), to=sqrt(log(1+(input$rangesa[2]/100)^2)), by=0.001)),
                        "Within-individual variability (CV %)"= as.numeric(sqrt(log(1+(input$sa/100)^2))),
                        "Between-individual variability (CV %)"=as.numeric(sqrt(log(1+(input$sa/100)^2)))
      )
      res_SD_I <-switch(input$var, 
                        "Number of participants" = as.numeric(sqrt(log(1+(input$si/100)^2))),
                        "Number of observations" = as.numeric(sqrt(log(1+(input$si/100)^2))),
                        "Number of assessments" = as.numeric(sqrt(log(1+(input$si/100)^2))),
                        "Analytical variability (CV %)" = as.numeric(sqrt(log(1+(input$si/100)^2))),
                        "Within-individual variability (CV %)"= as.numeric(seq(from=sqrt(log(1+(input$rangesi[1]/100)^2)), to=sqrt(log(1+(input$rangesi[2]/100)^2)), by=0.001)),
                        "Between-individual variability (CV %)"=as.numeric(sqrt(log(1+(input$si/100)^2)))
      )
      res_SD_G <-switch(input$var, 
                        "Number of participants" = as.numeric(sqrt(log(1+(input$sg/100)^2))),
                        "Number of observations" = as.numeric(sqrt(log(1+(input$sg/100)^2))),
                        "Number of assessments" = as.numeric(sqrt(log(1+(input$sg/100)^2))),
                        "Analytical variability (CV %)" = as.numeric(sqrt(log(1+(input$sg/100)^2))),
                        "Within-individual variability (CV %)"= as.numeric(sqrt(log(1+(input$sg/100)^2))),
                        "Between-individual variability (CV %)"=as.numeric(seq(from=sqrt(log(1+(input$rangesg[1]/100)^2)), to=sqrt(log(1+(input$rangesg[2]/100)^2)), by=0.001))
      )
      loop <- switch(input$var, 
                     "Number of participants" = as.numeric(seq(from=input$rangen1[1], to=input$rangen1[2], by=1)),
                     "Number of observations" = as.numeric(seq(from=input$rangen2[1], to=input$rangen2[2], by=1)),
                     "Number of assessments" = as.numeric(seq(from=input$rangen3[1], to=input$rangen3[2], by=1)),
                     "Analytical variability (CV %)" = as.numeric(seq(from=sqrt(log(1+(input$rangesa[1]/100)^2)), to=sqrt(log(1+(input$rangesa[2]/100)^2)), by=0.001)),
                     "Within-individual variability (CV %)"= as.numeric(seq(from=sqrt(log(1+(input$rangesi[1]/100)^2)), to=sqrt(log(1+(input$rangesi[2]/100)^2)), by=0.001)),
                     "Between-individual variability (CV %)"=as.numeric(seq(from=sqrt(log(1+(input$rangesg[1]/100)^2)), to=sqrt(log(1+(input$rangesg[2]/100)^2)), by=0.001))
      )
      xlab <- switch(input$var, 
                     "Number of participants" = "Number of participants",
                     "Number of observations" = "Number of observations",
                     "Number of assessments" = "Number of assessments",
                     "Analytical variability (CV %)" = "Analytical variability (CV %)",
                     "Within-individual variability (CV %)"= "Within-individual variability (CV %)",
                     "Between-individual variability (CV %)"= "Between-individual variability (CV %)"
      )
      
      mean<-switch(input$choice,
                   "Normal"=as.numeric(input$mean),
                   "Log-Normal"=as.numeric(10)
      )
      
      alpha<-as.numeric(input$alpha)
      loop1 <- switch(input$var, 
                      "Number of participants" = loop,
                      "Number of observations" = loop,
                      "Number of assessments" = loop,
                      "Analytical variability (CV %)" = loop*100,
                      "Within-individual variability (CV %)"= loop*100,
                      "Between-individual variability (CV %)"=loop*100
      )
      
      
      
      #####################################################################
      #####################################################################
      #####################CONFIDIENCE INTERVALS ##########################
      #####################################################################
      
      #degrees of freedom
      
      G<-n1-1
      I<-(n2-1)*n1
      A<-(n3-1)*n1*n2
      T<-n1*n2*n3-1
      
      #S
      
      S_G<-sqrt((res_SD_A^2)+(n3*(res_SD_I^2))+(n2*n3*(res_SD_G^2)))
      S_I<-sqrt(res_SD_A^2+(n3*res_SD_I^2))
      S_A<-sqrt(res_SD_A^2)
      
      
      #alpha
      
      alpha2<-alpha/200
      
      #G
      G_G<-1-(1/qf(alpha2, G, Inf, lower.tail=FALSE))
      G_I<-1-(1/qf(alpha2, I, Inf, lower.tail=FALSE))
      G_A<-1-(1/qf(alpha2, A, Inf, lower.tail=FALSE))
      
      #H
      H_G<-(1/qf(1-alpha2, G, Inf, lower.tail=FALSE))-1
      H_I<-(1/qf(1-alpha2, I, Inf, lower.tail=FALSE))-1
      H_A<-(1/qf(1-alpha2, A, Inf, lower.tail=FALSE))-1
      
      #G
      G_GI<-(((qf(alpha2, G, I, lower.tail=FALSE)-1)^2)- (G_G^2*qf(alpha2, G, I, lower.tail=FALSE)^2)-H_I^2)/ qf(alpha2, G, I, lower.tail=FALSE)
      G_IA<-(((qf(alpha2, I, A, lower.tail=FALSE)-1)^2)- (G_I^2*qf(alpha2, I, A, lower.tail=FALSE)^2)-H_A^2)/ qf(alpha2, I, A, lower.tail=FALSE)
      
      #H
      H_GI<-(((1-qf(1-alpha2, G, I, lower.tail=FALSE))^2)- (H_G^2*qf(1-alpha2, G, I, lower.tail=FALSE)^2)-G_I^2)/ qf(1-alpha2, G, I, lower.tail=FALSE)
      H_IA<-(((1-qf(1-alpha2, I, A, lower.tail=FALSE))^2)- (H_I^2*qf(1-alpha2, I, A, lower.tail=FALSE)^2)-G_A^2)/ qf(1-alpha2, I, A, lower.tail=FALSE)
      
      #V
      V_GL<-G_G^2*S_G^4+H_I^2*S_I^4+G_GI*S_G^2*S_I^2
      V_GU<-H_G^2*S_G^4+G_I^2*S_I^4+H_GI*S_G^2*S_I^2
      V_IL<-G_I^2*S_I^4+H_A^2*S_A^4+G_IA*S_I^2*S_A^2
      V_IU<-H_I^2*S_I^4+G_A^2*S_A^4+H_IA*S_I^2*S_A^2
      
      var_A_LB<-S_A^2/qf(alpha2, A, Inf, lower.tail=FALSE)
      var_A_UB<-S_A^2/qf(1-alpha2, A, Inf, lower.tail=FALSE)
      var_I_LB<-(S_I^2-S_A^2-sqrt(V_IL))/n3
      var_I_UB<-(S_I^2-S_A^2+sqrt(V_IU))/n3
      var_G_LB<-(S_G^2-S_I^2-sqrt(V_GL))/(n2*n3)
      var_G_UB<-(S_G^2-S_I^2+sqrt(V_GU))/(n2*n3)
      
      
      SD_A_CIL<-sqrt(var_A_LB)
      SD_A_CIU<-sqrt(var_A_UB)
      SD_I_CIL<-sqrt(var_I_LB)
      SD_I_CIU<-sqrt(var_I_UB)
      SD_G_CIL<-sqrt(var_G_LB)
      SD_G_CIU<-sqrt(var_G_UB)
      
      
      #####################################################################
      #####################################################################
      #####################UPPER AND LOWER CIS#############################
      #####################################################################
      
      ######SD_A
      #lower CI
      SD_A_CIL
      #upper CI
      SD_A_CIU
      
      #SD_I
      #lower CI
      SD_I_CIL
      #upper CI
      SD_I_CIU
      
      #SD_G
      #lower CI
      SD_G_CIL
      #upper CI
      SD_G_CIU
      
      yvals <- switch(input$var, 
                      "Number of participants" = rep(res_SD_G[1], length(loop)),
                      "Number of observations" = rep(res_SD_G[1], length(loop)),
                      "Number of assessments" = rep(res_SD_G[1], length(loop)),
                      "Analytical variability (CV %)" = rep(res_SD_G[1], length(loop)),
                      "Within-individual variability (CV %)"= rep(res_SD_G[1], length(loop)) ,
                      "Between-individual variability (CV %)"=res_SD_G[1]
      )
      
      int <- switch(input$var, 
                    "Number of participants" =res_SD_G,
                    "Number of observations" = res_SD_G,
                    "Number of assessments" = res_SD_G,
                    "Analytical variability (CV %)" = res_SD_G,
                    "Within-individual variability (CV %)"= res_SD_G,
                    "Between-individual variability (CV %)"=0
      )
      
      slo <- switch(input$var, 
                    "Number of participants" = 0,
                    "Number of observations" = 0,
                    "Number of assessments" = 0,
                    "Analytical variability (CV %)" = 0,
                    "Within-individual variability (CV %)"= 0,
                    "Between-individual variability (CV %)"=1/100
      )
      
      a<-which(is.na(SD_I_CIL)==FALSE)
      b<-which(is.na(yvals)==FALSE)
      c<-which(is.na(SD_I_CIU)==FALSE)
      d<-Reduce(intersect, list(a,b,c))
      
      
      plot(loop1[d], yvals[d], lty=3, col="cadetblue", ylab="Between-individual SD", xlab=xlab, ylim=c(min(SD_G_CIL[d]),  max(SD_G_CIU[d])))
      abline(int, slo)
      lines(loop1[d], SD_G_CIU[d], lty=3, lwd=1,col="cadetblue4")
      lines(loop1[d], SD_G_CIL[d], lty=3, lwd=1,col="cadetblue4")
    })
    
    
    output$plot4 <- renderPlot({
      ####################################################################
      ####################################################################
      ###############################INPUTS###############################
      ####################################################################
      #Inputs
      
      mean<-switch(input$choice,
                   "Normal"=as.numeric(input$mean),
                   "Log-Normal"=as.numeric(10)
      )
      n1 <-switch(input$var, 
                  "Number of participants" = as.numeric(seq(from=input$rangen1[1], to=input$rangen1[2], by=1)),
                  "Number of observations" = as.numeric(input$n1),
                  "Number of assessments" = as.numeric(input$n1),
                  "Analytical variability (CV %)" = as.numeric(input$n1),
                  "Within-individual variability (CV %)"= as.numeric(input$n1),
                  "Between-individual variability (CV %)"=as.numeric(input$n1)
      )
      n2 <-switch(input$var, 
                  "Number of participants" = as.numeric(input$n2),
                  "Number of observations" = as.numeric(seq(from=input$rangen2[1], to=input$rangen2[2], by=1)),
                  "Number of assessments" = as.numeric(input$n2),
                  "Analytical variability (CV %)" = as.numeric(input$n2),
                  "Within-individual variability (CV %)"= as.numeric(input$n2),
                  "Between-individual variability (CV %)"=as.numeric(input$n2)
      )
      n3 <-switch(input$var, 
                  "Number of participants" = as.numeric(input$n3),
                  "Number of observations" = as.numeric(input$n3),
                  "Number of assessments" = as.numeric(seq(from=input$rangen3[1], to=input$rangen3[2], by=1)),
                  "Analytical variability (CV %)" = as.numeric(input$n3),
                  "Within-individual variability (CV %)"= as.numeric(input$n3),
                  "Between-individual variability (CV %)"=as.numeric(input$n3)
      )
      res_SD_A <-switch(input$var, 
                        "Number of participants" = as.numeric(input$sa*mean/100),
                        "Number of observations" = as.numeric(input$sa*mean/100),
                        "Number of assessments" = as.numeric(input$sa*mean/100),
                        "Analytical variability (CV %)" = as.numeric(seq(from=(input$rangesa[1]*mean/100), to=(input$rangesa[2]*mean/100), by=0.001)),
                        "Within-individual variability (CV %)"= as.numeric(input$sa*mean/100),
                        "Between-individual variability (CV %)"=as.numeric(input$sa*mean/100)
      )
      res_SD_I <-switch(input$var, 
                        "Number of participants" = as.numeric(input$si*mean/100),
                        "Number of observations" = as.numeric(input$si*mean/100),
                        "Number of assessments" = as.numeric(input$si*mean/100),
                        "Analytical variability (CV %)" = as.numeric(input$si*mean/100),
                        "Within-individual variability (CV %)"= as.numeric(seq(from=(input$rangesi[1]*mean/100), to=(input$rangesi[1]*mean/100), by=0.001)),
                        "Between-individual variability (CV %)"=as.numeric(input$si*mean/100)
      )
      res_SD_G <-switch(input$var, 
                        "Number of participants" = as.numeric(input$sg*mean/100),
                        "Number of observations" = as.numeric(input$sg*mean/100),
                        "Number of assessments" = as.numeric(input$sg*mean/100),
                        "Analytical variability (CV %)" = as.numeric(sqrt(log(1+input$sg^2))),
                        "Within-individual variability (CV %)"= as.numeric(input$sg*mean/100),
                        "Between-individual variability (CV %)"=as.numeric(seq(from=(input$rangesg[1]*mean/100), to=(input$rangesg[1]*mean/100), by=0.001))
      )
      loop <- switch(input$var, 
                     "Number of participants" = as.numeric(seq(from=input$rangen1[1], to=input$rangen1[2], by=1)),
                     "Number of observations" = as.numeric(seq(from=input$rangen2[1], to=input$rangen2[2], by=1)),
                     "Number of assessments" = as.numeric(seq(from=input$rangen3[1], to=input$rangen3[2], by=1)),
                     "Analytical variability (CV %)" = as.numeric(seq(from=(input$rangesa[1]*mean/100), to=(input$rangesa[2]*mean/100), by=0.001)),
                     "Within-individual variability (CV %)"= as.numeric(seq(from=(input$rangesi[1]*mean/100), to=(input$rangesi[1]*mean/100), by=0.001)),
                     "Between-individual variability (CV %)"=as.numeric(seq(from=(input$rangesg[1]*mean/100), to=(input$rangesg[1]*mean/100), by=0.001))
      )
      xlab <- switch(input$var, 
                     "Number of participants" = "Number of participants",
                     "Number of observations" = "Number of observations",
                     "Number of assessments" = "Number of assessments",
                     "Analytical variability (CV %)" = "Analytical variability (CV %)",
                     "Within-individual variability (CV %)"= "Within-individual variability (CV %)",
                     "Between-individual variability (CV %)"= "Between-individual variability (CV %)"
      )
      
      
      
      alpha<-as.numeric(input$alpha)
      
      loop1 <- switch(input$var, 
                      "Number of participants" = loop,
                      "Number of observations" = loop,
                      "Number of assessments" = loop,
                      "Analytical variability (CV %)" = loop*100/mean,
                      "Within-individual variability (CV %)"= loop*100/mean,
                      "Between-individual variability (CV %)"=loop*100/mean
      )
      
      
      
      #####################################################################
      #####################################################################
      #####################CONFIDIENCE INTERVALS ##########################
      #####################################################################
      
      #degrees of freedom
      
      G<-n1-1
      I<-(n2-1)*n1
      A<-(n3-1)*n1*n2
      T<-n1*n2*n3-1
      
      #S
      
      S_G<-sqrt((res_SD_A^2)+(n3*(res_SD_I^2))+(n2*n3*(res_SD_G^2)))
      S_I<-sqrt(res_SD_A^2+(n3*res_SD_I^2))
      S_A<-sqrt(res_SD_A^2)
      
      
      #alpha
      
      alpha2<-alpha/200
      
      #G
      G_G<-1-(1/qf(alpha2, G, Inf, lower.tail=FALSE))
      G_I<-1-(1/qf(alpha2, I, Inf, lower.tail=FALSE))
      G_A<-1-(1/qf(alpha2, A, Inf, lower.tail=FALSE))
      
      #H
      H_G<-(1/qf(1-alpha2, G, Inf, lower.tail=FALSE))-1
      H_I<-(1/qf(1-alpha2, I, Inf, lower.tail=FALSE))-1
      H_A<-(1/qf(1-alpha2, A, Inf, lower.tail=FALSE))-1
      
      #G
      G_GI<-(((qf(alpha2, G, I, lower.tail=FALSE)-1)^2)- (G_G^2*qf(alpha2, G, I, lower.tail=FALSE)^2)-H_I^2)/ qf(alpha2, G, I, lower.tail=FALSE)
      G_IA<-(((qf(alpha2, I, A, lower.tail=FALSE)-1)^2)- (G_I^2*qf(alpha2, I, A, lower.tail=FALSE)^2)-H_A^2)/ qf(alpha2, I, A, lower.tail=FALSE)
      
      #H
      H_GI<-(((1-qf(1-alpha2, G, I, lower.tail=FALSE))^2)- (H_G^2*qf(1-alpha2, G, I, lower.tail=FALSE)^2)-G_I^2)/ qf(1-alpha2, G, I, lower.tail=FALSE)
      H_IA<-(((1-qf(1-alpha2, I, A, lower.tail=FALSE))^2)- (H_I^2*qf(1-alpha2, I, A, lower.tail=FALSE)^2)-G_A^2)/ qf(1-alpha2, I, A, lower.tail=FALSE)
      
      #V
      V_GL<-G_G^2*S_G^4+H_I^2*S_I^4+G_GI*S_G^2*S_I^2
      V_GU<-H_G^2*S_G^4+G_I^2*S_I^4+H_GI*S_G^2*S_I^2
      V_IL<-G_I^2*S_I^4+H_A^2*S_A^4+G_IA*S_I^2*S_A^2
      V_IU<-H_I^2*S_I^4+G_A^2*S_A^4+H_IA*S_I^2*S_A^2
      
      var_A_LB<-S_A^2/qf(alpha2, A, Inf, lower.tail=FALSE)
      var_A_UB<-S_A^2/qf(1-alpha2, A, Inf, lower.tail=FALSE)
      var_I_LB<-(S_I^2-S_A^2-sqrt(V_IL))/n3
      var_I_UB<-(S_I^2-S_A^2+sqrt(V_IU))/n3
      var_G_LB<-(S_G^2-S_I^2-sqrt(V_GL))/(n2*n3)
      var_G_UB<-(S_G^2-S_I^2+sqrt(V_GU))/(n2*n3)
      
      
      SD_A_CIL<-sqrt(var_A_LB)
      SD_A_CIU<-sqrt(var_A_UB)
      SD_I_CIL<-sqrt(var_I_LB)
      SD_I_CIU<-sqrt(var_I_UB)
      SD_G_CIL<-sqrt(var_G_LB)
      SD_G_CIU<-sqrt(var_G_UB)
      
      
      #####################################################################
      #####################################################################
      #####################UPPER AND LOWER CIS#############################
      #####################################################################
      
      ######SD_A
      #lower CI
      SD_A_CIL
      #upper CI
      SD_A_CIU
      
      #SD_I
      #lower CI
      SD_I_CIL
      #upper CI
      SD_I_CIU
      
      #SD_G
      #lower CI
      SD_G_CIL
      #upper CI
      SD_G_CIU
      
      yvals <- switch(input$var, 
                      "Number of participants" = rep(res_SD_A[1], length(loop)),
                      "Number of observations" = rep(res_SD_A[1], length(loop)),
                      "Number of assessments" = rep(res_SD_A[1], length(loop)),
                      "Analytical variability (CV %)" = res_SD_A,
                      "Within-individual variability (CV %)"= rep(res_SD_A[1], length(loop)),
                      "Between-individual variability (CV %)"=rep(res_SD_A[1], length(loop))
      )
      
      int <- switch(input$var, 
                    "Number of participants" =res_SD_A,
                    "Number of observations" = res_SD_A,
                    "Number of assessments" = res_SD_A,
                    "Analytical variability (CV %)" = 0,
                    "Within-individual variability (CV %)"= res_SD_A,
                    "Between-individual variability (CV %)"=res_SD_A
      )
      
      slo <- switch(input$var, 
                    "Number of participants" = 0,
                    "Number of observations" = 0,
                    "Number of assessments" = 0,
                    "Analytical variability (CV %)" = 1/100*mean,
                    "Within-individual variability (CV %)"= 0,
                    "Between-individual variability (CV %)"=0
      )
      
      a<-which(is.na(SD_I_CIL)==FALSE)
      b<-which(is.na(yvals)==FALSE)
      c<-which(is.na(SD_I_CIU)==FALSE)
      d<-Reduce(intersect, list(a,b,c))
      
      plot(loop1[d], yvals, lty=3, col="cadetblue", ylab="Analytical SD", xlab=xlab, ylim=c(min(SD_A_CIL[d]), max(SD_A_CIU[d])))
      abline(int, slo)
      lines(loop1[d], SD_A_CIU[d], lty=3, lwd=1,col="cadetblue4")
      lines(loop1[d], SD_A_CIL[d], lty=3, lwd=1,col="cadetblue4")
    })
    
    output$plot5 <- renderPlot({
      ####################################################################
      ####################################################################
      ###############################INPUTS###############################
      ####################################################################
      #Inputs
      
      mean<-switch(input$choice,
                   "Normal"=as.numeric(input$mean),
                   "Log-Normal"=as.numeric(10)
      )
      n1 <-switch(input$var, 
                  "Number of participants" = as.numeric(seq(from=input$rangen1[1], to=input$rangen1[2], by=1)),
                  "Number of observations" = as.numeric(input$n1),
                  "Number of assessments" = as.numeric(input$n1),
                  "Analytical variability (CV %)" = as.numeric(input$n1),
                  "Within-individual variability (CV %)"= as.numeric(input$n1),
                  "Between-individual variability (CV %)"=as.numeric(input$n1)
      )
      n2 <-switch(input$var, 
                  "Number of participants" = as.numeric(input$n2),
                  "Number of observations" = as.numeric(seq(from=input$rangen2[1], to=input$rangen2[2], by=1)),
                  "Number of assessments" = as.numeric(input$n2),
                  "Analytical variability (CV %)" = as.numeric(input$n2),
                  "Within-individual variability (CV %)"= as.numeric(input$n2),
                  "Between-individual variability (CV %)"=as.numeric(input$n2)
      )
      n3 <-switch(input$var, 
                  "Number of participants" = as.numeric(input$n3),
                  "Number of observations" = as.numeric(input$n3),
                  "Number of assessments" = as.numeric(seq(from=input$rangen3[1], to=input$rangen3[2], by=1)),
                  "Analytical variability (CV %)" = as.numeric(input$n3),
                  "Within-individual variability (CV %)"= as.numeric(input$n3),
                  "Between-individual variability (CV %)"=as.numeric(input$n3)
      )
      res_SD_A <-switch(input$var, 
                        "Number of participants" = as.numeric(input$sa*mean/100),
                        "Number of observations" = as.numeric(input$sa*mean/100),
                        "Number of assessments" = as.numeric(input$sa*mean/100),
                        "Analytical variability (CV %)" = as.numeric(seq(from=(input$rangesa[1]*mean/100), to=(input$rangesa[2]*mean/100), by=0.001)),
                        "Within-individual variability (CV %)"= as.numeric(input$sa*mean/100),
                        "Between-individual variability (CV %)"=as.numeric(input$sa*mean/100)
      )
      res_SD_I <-switch(input$var, 
                        "Number of participants" = as.numeric(input$si*mean/100),
                        "Number of observations" = as.numeric(input$si*mean/100),
                        "Number of assessments" = as.numeric(input$si*mean/100),
                        "Analytical variability (CV %)" = as.numeric(input$si*mean/100),
                        "Within-individual variability (CV %)"= as.numeric(seq(from=(input$rangesi[1]*mean/100), to=(input$rangesi[1]*mean/100), by=0.001)),
                        "Between-individual variability (CV %)"=as.numeric(input$si*mean/100)
      )
      res_SD_G <-switch(input$var, 
                        "Number of participants" = as.numeric(input$sg*mean/100),
                        "Number of observations" = as.numeric(input$sg*mean/100),
                        "Number of assessments" = as.numeric(input$sg*mean/100),
                        "Analytical variability (CV %)" = as.numeric(sqrt(log(1+input$sg^2))),
                        "Within-individual variability (CV %)"= as.numeric(input$sg*mean/100),
                        "Between-individual variability (CV %)"=as.numeric(seq(from=(input$rangesg[1]*mean/100), to=(input$rangesg[1]*mean/100), by=0.001))
      )
      loop <- switch(input$var, 
                     "Number of participants" = as.numeric(seq(from=input$rangen1[1], to=input$rangen1[2], by=1)),
                     "Number of observations" = as.numeric(seq(from=input$rangen2[1], to=input$rangen2[2], by=1)),
                     "Number of assessments" = as.numeric(seq(from=input$rangen3[1], to=input$rangen3[2], by=1)),
                     "Analytical variability (CV %)" = as.numeric(seq(from=(input$rangesa[1]*mean/100), to=(input$rangesa[2]*mean/100), by=0.001)),
                     "Within-individual variability (CV %)"= as.numeric(seq(from=(input$rangesi[1]*mean/100), to=(input$rangesi[1]*mean/100), by=0.001)),
                     "Between-individual variability (CV %)"=as.numeric(seq(from=(input$rangesg[1]*mean/100), to=(input$rangesg[1]*mean/100), by=0.001))
      )
      xlab <- switch(input$var, 
                     "Number of participants" = "Number of participants",
                     "Number of observations" = "Number of observations",
                     "Number of assessments" = "Number of assessments",
                     "Analytical variability (CV %)" = "Analytical variability (CV %)",
                     "Within-individual variability (CV %)"= "Within-individual variability (CV %)",
                     "Between-individual variability (CV %)"= "Between-individual variability (CV %)"
      )
      
      
      
      alpha<-as.numeric(input$alpha)
      loop1 <- switch(input$var, 
                      "Number of participants" = loop,
                      "Number of observations" = loop,
                      "Number of assessments" = loop,
                      "Analytical variability (CV %)" = loop*100/mean,
                      "Within-individual variability (CV %)"= loop*100/mean,
                      "Between-individual variability (CV %)"=loop*100/mean
      )
      
      
      
      #####################################################################
      #####################################################################
      #####################CONFIDIENCE INTERVALS ##########################
      #####################################################################
      
      #degrees of freedom
      
      G<-n1-1
      I<-(n2-1)*n1
      A<-(n3-1)*n1*n2
      T<-n1*n2*n3-1
      
      #S
      
      S_G<-sqrt((res_SD_A^2)+(n3*(res_SD_I^2))+(n2*n3*(res_SD_G^2)))
      S_I<-sqrt(res_SD_A^2+(n3*res_SD_I^2))
      S_A<-sqrt(res_SD_A^2)
      
      
      #alpha
      
      alpha2<-alpha/200
      
      #G
      G_G<-1-(1/qf(alpha2, G, Inf, lower.tail=FALSE))
      G_I<-1-(1/qf(alpha2, I, Inf, lower.tail=FALSE))
      G_A<-1-(1/qf(alpha2, A, Inf, lower.tail=FALSE))
      
      #H
      H_G<-(1/qf(1-alpha2, G, Inf, lower.tail=FALSE))-1
      H_I<-(1/qf(1-alpha2, I, Inf, lower.tail=FALSE))-1
      H_A<-(1/qf(1-alpha2, A, Inf, lower.tail=FALSE))-1
      
      #G
      G_GI<-(((qf(alpha2, G, I, lower.tail=FALSE)-1)^2)- (G_G^2*qf(alpha2, G, I, lower.tail=FALSE)^2)-H_I^2)/ qf(alpha2, G, I, lower.tail=FALSE)
      G_IA<-(((qf(alpha2, I, A, lower.tail=FALSE)-1)^2)- (G_I^2*qf(alpha2, I, A, lower.tail=FALSE)^2)-H_A^2)/ qf(alpha2, I, A, lower.tail=FALSE)
      
      #H
      H_GI<-(((1-qf(1-alpha2, G, I, lower.tail=FALSE))^2)- (H_G^2*qf(1-alpha2, G, I, lower.tail=FALSE)^2)-G_I^2)/ qf(1-alpha2, G, I, lower.tail=FALSE)
      H_IA<-(((1-qf(1-alpha2, I, A, lower.tail=FALSE))^2)- (H_I^2*qf(1-alpha2, I, A, lower.tail=FALSE)^2)-G_A^2)/ qf(1-alpha2, I, A, lower.tail=FALSE)
      
      #V
      V_GL<-G_G^2*S_G^4+H_I^2*S_I^4+G_GI*S_G^2*S_I^2
      V_GU<-H_G^2*S_G^4+G_I^2*S_I^4+H_GI*S_G^2*S_I^2
      V_IL<-G_I^2*S_I^4+H_A^2*S_A^4+G_IA*S_I^2*S_A^2
      V_IU<-H_I^2*S_I^4+G_A^2*S_A^4+H_IA*S_I^2*S_A^2
      
      var_A_LB<-S_A^2/qf(alpha2, A, Inf, lower.tail=FALSE)
      var_A_UB<-S_A^2/qf(1-alpha2, A, Inf, lower.tail=FALSE)
      var_I_LB<-(S_I^2-S_A^2-sqrt(V_IL))/n3
      var_I_UB<-(S_I^2-S_A^2+sqrt(V_IU))/n3
      var_G_LB<-(S_G^2-S_I^2-sqrt(V_GL))/(n2*n3)
      var_G_UB<-(S_G^2-S_I^2+sqrt(V_GU))/(n2*n3)
      
      
      SD_A_CIL<-sqrt(var_A_LB)
      SD_A_CIU<-sqrt(var_A_UB)
      SD_I_CIL<-sqrt(var_I_LB)
      SD_I_CIU<-sqrt(var_I_UB)
      SD_G_CIL<-sqrt(var_G_LB)
      SD_G_CIU<-sqrt(var_G_UB)
      
      
      #####################################################################
      #####################################################################
      #####################UPPER AND LOWER CIS#############################
      #####################################################################
      
      ######SD_A
      #lower CI
      SD_A_CIL
      #upper CI
      SD_A_CIU
      
      #SD_I
      #lower CI
      SD_I_CIL
      #upper CI
      SD_I_CIU
      
      #SD_G
      #lower CI
      SD_G_CIL
      #upper CI
      SD_G_CIU
      
      yvals <- switch(input$var, 
                      "Number of participants" = rep(res_SD_I[1], length(loop)),
                      "Number of observations" = rep(res_SD_I[1], length(loop)),
                      "Number of assessments" = rep(res_SD_I[1], length(loop)),
                      "Analytical variability (CV %)" = rep(res_SD_I[1], length(loop)),
                      "Within-individual variability (CV %)"= res_SD_I ,
                      "Between-individual variability (CV %)"=rep(res_SD_I[1], length(loop))
      )
      
      int <- switch(input$var, 
                    "Number of participants" =res_SD_I,
                    "Number of observations" = res_SD_I,
                    "Number of assessments" = res_SD_I,
                    "Analytical variability (CV %)" = res_SD_I,
                    "Within-individual variability (CV %)"= 0,
                    "Between-individual variability (CV %)"=res_SD_I
      )
      
      slo <- switch(input$var, 
                    "Number of participants" = 0,
                    "Number of observations" = 0,
                    "Number of assessments" = 0,
                    "Analytical variability (CV %)" = 0,
                    "Within-individual variability (CV %)"= 1/100*mean,
                    "Between-individual variability (CV %)"=0
      )
      
      a<-which(is.na(SD_I_CIL)==FALSE)
      b<-which(is.na(yvals)==FALSE)
      c<-which(is.na(SD_I_CIU)==FALSE)
      d<-Reduce(intersect, list(a,b,c))
      
      
      plot(loop1[d], yvals[d], lty=3, col="cadetblue", ylab="Within-indivudual SD", xlab=xlab, ylim=c(min(SD_I_CIL[d]), max(SD_I_CIU[d])))
      abline(int, slo)
      lines(loop1[d], SD_I_CIU[d], lty=3, lwd=1,col="cadetblue4")
      lines(loop1[d], SD_I_CIL[d], lty=3, lwd=1,col="cadetblue4")
    })

    
    output$plot6 <- renderPlot({
      ####################################################################
      ####################################################################
      ###############################INPUTS###############################
      ####################################################################
      #Inputs
      
      mean<-switch(input$choice,
                   "Normal"=as.numeric(input$mean),
                   "Log-Normal"=as.numeric(10)
      )
      n1 <-switch(input$var, 
                  "Number of participants" = as.numeric(seq(from=input$rangen1[1], to=input$rangen1[2], by=1)),
                  "Number of observations" = as.numeric(input$n1),
                  "Number of assessments" = as.numeric(input$n1),
                  "Analytical variability (CV %)" = as.numeric(input$n1),
                  "Within-individual variability (CV %)"= as.numeric(input$n1),
                  "Between-individual variability (CV %)"=as.numeric(input$n1)
      )
      n2 <-switch(input$var, 
                  "Number of participants" = as.numeric(input$n2),
                  "Number of observations" = as.numeric(seq(from=input$rangen2[1], to=input$rangen2[2], by=1)),
                  "Number of assessments" = as.numeric(input$n2),
                  "Analytical variability (CV %)" = as.numeric(input$n2),
                  "Within-individual variability (CV %)"= as.numeric(input$n2),
                  "Between-individual variability (CV %)"=as.numeric(input$n2)
      )
      n3 <-switch(input$var, 
                  "Number of participants" = as.numeric(input$n3),
                  "Number of observations" = as.numeric(input$n3),
                  "Number of assessments" = as.numeric(seq(from=input$rangen3[1], to=input$rangen3[2], by=1)),
                  "Analytical variability (CV %)" = as.numeric(input$n3),
                  "Within-individual variability (CV %)"= as.numeric(input$n3),
                  "Between-individual variability (CV %)"=as.numeric(input$n3)
      )
      res_SD_A <-switch(input$var, 
                        "Number of participants" = as.numeric(input$sa*mean/100),
                        "Number of observations" = as.numeric(input$sa*mean/100),
                        "Number of assessments" = as.numeric(input$sa*mean/100),
                        "Analytical variability (CV %)" = as.numeric(seq(from=(input$rangesa[1]*mean/100), to=(input$rangesa[2]*mean/100), by=0.01)),
                        "Within-individual variability (CV %)"= as.numeric(input$sa*mean/100),
                        "Between-individual variability (CV %)"=as.numeric(input$sa*mean/100)
      )
      res_SD_I <-switch(input$var, 
                        "Number of participants" = as.numeric(input$si*mean/100),
                        "Number of observations" = as.numeric(input$si*mean/100),
                        "Number of assessments" = as.numeric(input$si*mean/100),
                        "Analytical variability (CV %)" = as.numeric(input$si*mean/100),
                        "Within-individual variability (CV %)"= as.numeric(seq(from=(input$rangesi[1]*mean/100), to=(input$rangesi[1]*mean/100), by=0.01)),
                        "Between-individual variability (CV %)"=as.numeric(input$si*mean/100)
      )
      res_SD_G <-switch(input$var, 
                        "Number of participants" = as.numeric(input$sg*mean/100),
                        "Number of observations" = as.numeric(input$sg*mean/100),
                        "Number of assessments" = as.numeric(input$sg*mean/100),
                        "Analytical variability (CV %)" = as.numeric(sqrt(log(1+input$sg^2))),
                        "Within-individual variability (CV %)"= as.numeric(input$sg*mean/100),
                        "Between-individual variability (CV %)"=as.numeric(seq(from=(input$rangesg[1]*mean/100), to=(input$rangesg[1]*mean/100), by=0.01))
      )
      loop <- switch(input$var, 
                     "Number of participants" = as.numeric(seq(from=input$rangen1[1], to=input$rangen1[2], by=1)),
                     "Number of observations" = as.numeric(seq(from=input$rangen2[1], to=input$rangen2[2], by=1)),
                     "Number of assessments" = as.numeric(seq(from=input$rangen3[1], to=input$rangen3[2], by=1)),
                     "Analytical variability (CV %)" = as.numeric(seq(from=(input$rangesa[1]*mean/100), to=(input$rangesa[2]*mean/100), by=0.01)),
                     "Within-individual variability (CV %)"= as.numeric(seq(from=(input$rangesi[1]*mean/100), to=(input$rangesi[1]*mean/100), by=0.01)),
                     "Between-individual variability (CV %)"=as.numeric(seq(from=(input$rangesg[1]*mean/100), to=(input$rangesg[1]*mean/100), by=0.01))
      )
      xlab <- switch(input$var, 
                     "Number of participants" = "Number of participants",
                     "Number of observations" = "Number of observations",
                     "Number of assessments" = "Number of assessments",
                     "Analytical variability (CV %)" = "Analytical variability (CV %)",
                     "Within-individual variability (CV %)"= "Within-individual variability (CV %)",
                     "Between-individual variability (CV %)"= "Between-individual variability (CV %)"
      )
      
      
      
      alpha<-as.numeric(input$alpha)
      
      loop1 <- switch(input$var, 
                      "Number of participants" = loop,
                      "Number of observations" = loop,
                      "Number of assessments" = loop,
                      "Analytical variability (CV %)" = loop*100/mean,
                      "Within-individual variability (CV %)"= loop*100/mean,
                      "Between-individual variability (CV %)"=loop*100/mean
      )
      
      
      
      #####################################################################
      #####################################################################
      #####################CONFIDIENCE INTERVALS ##########################
      #####################################################################
      
      #degrees of freedom
      
      G<-n1-1
      I<-(n2-1)*n1
      A<-(n3-1)*n1*n2
      T<-n1*n2*n3-1
      
      #S
      
      S_G<-sqrt((res_SD_A^2)+(n3*(res_SD_I^2))+(n2*n3*(res_SD_G^2)))
      S_I<-sqrt(res_SD_A^2+(n3*res_SD_I^2))
      S_A<-sqrt(res_SD_A^2)
      
      
      #alpha
      
      alpha2<-alpha/200
      
      #G
      G_G<-1-(1/qf(alpha2, G, Inf, lower.tail=FALSE))
      G_I<-1-(1/qf(alpha2, I, Inf, lower.tail=FALSE))
      G_A<-1-(1/qf(alpha2, A, Inf, lower.tail=FALSE))
      
      #H
      H_G<-(1/qf(1-alpha2, G, Inf, lower.tail=FALSE))-1
      H_I<-(1/qf(1-alpha2, I, Inf, lower.tail=FALSE))-1
      H_A<-(1/qf(1-alpha2, A, Inf, lower.tail=FALSE))-1
      
      #G
      G_GI<-(((qf(alpha2, G, I, lower.tail=FALSE)-1)^2)- (G_G^2*qf(alpha2, G, I, lower.tail=FALSE)^2)-H_I^2)/ qf(alpha2, G, I, lower.tail=FALSE)
      G_IA<-(((qf(alpha2, I, A, lower.tail=FALSE)-1)^2)- (G_I^2*qf(alpha2, I, A, lower.tail=FALSE)^2)-H_A^2)/ qf(alpha2, I, A, lower.tail=FALSE)
      
      #H
      H_GI<-(((1-qf(1-alpha2, G, I, lower.tail=FALSE))^2)- (H_G^2*qf(1-alpha2, G, I, lower.tail=FALSE)^2)-G_I^2)/ qf(1-alpha2, G, I, lower.tail=FALSE)
      H_IA<-(((1-qf(1-alpha2, I, A, lower.tail=FALSE))^2)- (H_I^2*qf(1-alpha2, I, A, lower.tail=FALSE)^2)-G_A^2)/ qf(1-alpha2, I, A, lower.tail=FALSE)
      
      #V
      V_GL<-G_G^2*S_G^4+H_I^2*S_I^4+G_GI*S_G^2*S_I^2
      V_GU<-H_G^2*S_G^4+G_I^2*S_I^4+H_GI*S_G^2*S_I^2
      V_IL<-G_I^2*S_I^4+H_A^2*S_A^4+G_IA*S_I^2*S_A^2
      V_IU<-H_I^2*S_I^4+G_A^2*S_A^4+H_IA*S_I^2*S_A^2
      
      var_A_LB<-S_A^2/qf(alpha2, A, Inf, lower.tail=FALSE)
      var_A_UB<-S_A^2/qf(1-alpha2, A, Inf, lower.tail=FALSE)
      var_I_LB<-(S_I^2-S_A^2-sqrt(V_IL))/n3
      var_I_UB<-(S_I^2-S_A^2+sqrt(V_IU))/n3
      var_G_LB<-(S_G^2-S_I^2-sqrt(V_GL))/(n2*n3)
      var_G_UB<-(S_G^2-S_I^2+sqrt(V_GU))/(n2*n3)
      
      
      SD_A_CIL<-sqrt(var_A_LB)
      SD_A_CIU<-sqrt(var_A_UB)
      SD_I_CIL<-sqrt(var_I_LB)
      SD_I_CIU<-sqrt(var_I_UB)
      SD_G_CIL<-sqrt(var_G_LB)
      SD_G_CIU<-sqrt(var_G_UB)
      
      
      #####################################################################
      #####################################################################
      #####################UPPER AND LOWER CIS#############################
      #####################################################################
      
      ######SD_A
      #lower CI
      SD_A_CIL
      #upper CI
      SD_A_CIU
      
      #SD_I
      #lower CI
      SD_I_CIL
      #upper CI
      SD_I_CIU
      
      #SD_G
      #lower CI
      SD_G_CIL
      #upper CI
      SD_G_CIU
      
      
      yvals <- switch(input$var, 
                      "Number of participants" = rep(res_SD_G[1], length(loop)),
                      "Number of observations" = rep(res_SD_G[1], length(loop)),
                      "Number of assessments" = rep(res_SD_G[1], length(loop)),
                      "Analytical variability (CV %)" = rep(res_SD_G[1], length(loop)),
                      "Within-individual variability (CV %)"= rep(res_SD_G[1], length(loop)) ,
                      "Between-individual variability (CV %)"=res_SD_G[1]
      )
      
      int <- switch(input$var, 
                    "Number of participants" =res_SD_G,
                    "Number of observations" = res_SD_G,
                    "Number of assessments" = res_SD_G,
                    "Analytical variability (CV %)" = res_SD_G,
                    "Within-individual variability (CV %)"= res_SD_G,
                    "Between-individual variability (CV %)"=0
      )
      
      slo <- switch(input$var, 
                    "Number of participants" = 0,
                    "Number of observations" = 0,
                    "Number of assessments" = 0,
                    "Analytical variability (CV %)" = 0,
                    "Within-individual variability (CV %)"= 0,
                    "Between-individual variability (CV %)"=1/100*mean
      )
      
      a<-which(is.na(SD_I_CIL)==FALSE)
      b<-which(is.na(yvals)==FALSE)
      c<-which(is.na(SD_I_CIU)==FALSE)
      a1<-which(is.infinite(SD_I_CIL)==FALSE)
      a2<-which(is.infinite(SD_I_CIU)==FALSE)
      d<-Reduce(intersect, list(a,b,c, a1, a2))
      
      plot(loop1[d], yvals[d], lty=3, col="cadetblue", ylab="Between-individual SD", xlab=xlab, ylim=c(min(SD_G_CIL[d]), max(SD_G_CIU[d])))
      abline(int, slo)
      lines(loop1[d], SD_G_CIU[d], lty=3, lwd=1,col="cadetblue4")
      lines(loop1[d], SD_G_CIL[d], lty=3, lwd=1,col="cadetblue4")
    })
    
    output$plot7 <- renderPlot({
      ####################################################################
      ####################################################################
      ###############################INPUTS###############################
      ####################################################################
      #Inputs
      n1 <-switch(input$var, 
                  "Number of participants" = as.numeric(seq(from=input$rangen1[1], to=input$rangen1[2], by=1)),
                  "Number of observations" = as.numeric(input$n1),
                  "Number of assessments" = as.numeric(input$n1)
      )
      n2 <-switch(input$var, 
                  "Number of participants" = as.numeric(input$n2),
                  "Number of observations" = as.numeric(seq(from=input$rangen2[1], to=input$rangen2[2], by=1)),
                  "Number of assessments" = as.numeric(input$n2)
      )
      n3 <-switch(input$var, 
                  "Number of participants" = as.numeric(input$n3),
                  "Number of observations" = as.numeric(input$n3),
                  "Number of assessments" = as.numeric(seq(from=input$rangen3[1], to=input$rangen3[2], by=1))
      )
      res_SD_A <-switch(input$var, 
                        "Number of participants" = as.numeric(sqrt(log(1+(input$sa/100)^2))),
                        "Number of observations" = as.numeric(sqrt(log(1+(input$sa/100)^2))),
                        "Number of assessments" = as.numeric(sqrt(log(1+(input$sa/100)^2)))
      )
      res_SD_I <-switch(input$var, 
                        "Number of participants" = as.numeric(sqrt(log(1+(input$si/100)^2))),
                        "Number of observations" = as.numeric(sqrt(log(1+(input$si/100)^2))),
                        "Number of assessments" = as.numeric(sqrt(log(1+(input$si/100)^2)))
      )
      res_SD_G <-switch(input$var, 
                        "Number of participants" = as.numeric(sqrt(log(1+(input$sg/100)^2))),
                        "Number of observations" = as.numeric(sqrt(log(1+(input$sg/100)^2))),
                        "Number of assessments" = as.numeric(sqrt(log(1+(input$sg/100)^2)))
      )
      loop <- switch(input$var, 
                     "Number of participants" = as.numeric(seq(from=input$rangen1[1], to=input$rangen1[2], by=1)),
                     "Number of observations" = as.numeric(seq(from=input$rangen2[1], to=input$rangen2[2], by=1)),
                     "Number of assessments" = as.numeric(seq(from=input$rangen3[1], to=input$rangen3[2], by=1))
      )
      xlab <- switch(input$var, 
                     "Number of participants" = "Number of participants",
                     "Number of observations" = "Number of observations",
                     "Number of assessments" = "Number of assessments"
      )
      
      mean<-switch(input$choice,
                   "Normal"=as.numeric(input$mean),
                   "Log-Normal"=as.numeric(10)
      )
      
      alpha<-as.numeric(input$alpha)
      loop1 <- switch(input$var, 
                      "Number of participants" = loop,
                      "Number of observations" = loop,
                      "Number of assessments" = loop
      )
      
      
      #####################################################################
      #####################################################################
      #####################CONFIDIENCE INTERVALS ##########################
      #####################################################################
      
      #degrees of freedom
      
      G<-n1-1
      I<-(n2-1)*n1
      A<-(n3-1)*n1*n2
      T<-n1*n2*n3-1
      
      #S
      
      S_G<-sqrt((res_SD_A^2)+(n3*(res_SD_I^2))+(n2*n3*(res_SD_G^2)))
      S_I<-sqrt(res_SD_A^2+(n3*res_SD_I^2))
      S_A<-sqrt(res_SD_A^2)
      
      
      #alpha
      
      alpha2<-alpha/200
      
      #G
      G_G<-1-(1/qf(alpha2, G, Inf, lower.tail=FALSE))
      G_I<-1-(1/qf(alpha2, I, Inf, lower.tail=FALSE))
      G_A<-1-(1/qf(alpha2, A, Inf, lower.tail=FALSE))
      
      #H
      H_G<-(1/qf(1-alpha2, G, Inf, lower.tail=FALSE))-1
      H_I<-(1/qf(1-alpha2, I, Inf, lower.tail=FALSE))-1
      H_A<-(1/qf(1-alpha2, A, Inf, lower.tail=FALSE))-1
      
      #G
      G_GI<-(((qf(alpha2, G, I, lower.tail=FALSE)-1)^2)- (G_G^2*qf(alpha2, G, I, lower.tail=FALSE)^2)-H_I^2)/ qf(alpha2, G, I, lower.tail=FALSE)
      G_IA<-(((qf(alpha2, I, A, lower.tail=FALSE)-1)^2)- (G_I^2*qf(alpha2, I, A, lower.tail=FALSE)^2)-H_A^2)/ qf(alpha2, I, A, lower.tail=FALSE)
      
      #H
      H_GI<-(((1-qf(1-alpha2, G, I, lower.tail=FALSE))^2)- (H_G^2*qf(1-alpha2, G, I, lower.tail=FALSE)^2)-G_I^2)/ qf(1-alpha2, G, I, lower.tail=FALSE)
      H_IA<-(((1-qf(1-alpha2, I, A, lower.tail=FALSE))^2)- (H_I^2*qf(1-alpha2, I, A, lower.tail=FALSE)^2)-G_A^2)/ qf(1-alpha2, I, A, lower.tail=FALSE)
      
      #V
      V_GL<-G_G^2*S_G^4+H_I^2*S_I^4+G_GI*S_G^2*S_I^2
      V_GU<-H_G^2*S_G^4+G_I^2*S_I^4+H_GI*S_G^2*S_I^2
      V_IL<-G_I^2*S_I^4+H_A^2*S_A^4+G_IA*S_I^2*S_A^2
      V_IU<-H_I^2*S_I^4+G_A^2*S_A^4+H_IA*S_I^2*S_A^2
      
      var_A_LB<-S_A^2/qf(alpha2, A, Inf, lower.tail=FALSE)
      var_A_UB<-S_A^2/qf(1-alpha2, A, Inf, lower.tail=FALSE)
      var_I_LB<-(S_I^2-S_A^2-sqrt(V_IL))/n3
      var_I_UB<-(S_I^2-S_A^2+sqrt(V_IU))/n3
      var_G_LB<-(S_G^2-S_I^2-sqrt(V_GL))/(n2*n3)
      var_G_UB<-(S_G^2-S_I^2+sqrt(V_GU))/(n2*n3)
      
      
      SD_A_CIL<-sqrt(var_A_LB)
      SD_A_CIU<-sqrt(var_A_UB)
      SD_I_CIL<-sqrt(var_I_LB)
      SD_I_CIU<-sqrt(var_I_UB)
      SD_G_CIL<-sqrt(var_G_LB)
      SD_G_CIU<-sqrt(var_G_UB)
      
      
      #####################################################################
      #####################################################################
      #####################UPPER AND LOWER CIS#############################
      #####################################################################
      
      ######SD_A
      #lower CI
      SD_A_CIL
      #upper CI
      SD_A_CIU
      
      #SD_I
      #lower CI
      SD_I_CIL
      #upper CI
      SD_I_CIU
      
      #SD_G
      #lower CI
      SD_G_CIL
      #upper CI
      SD_G_CIU
      
      yvals <- switch(input$var, 
                      "Number of participants" = rep(res_SD_A[1], length(loop)),
                      "Number of observations" = rep(res_SD_A[1], length(loop)),
                      "Number of assessments" = rep(res_SD_A[1], length(loop))
      )
      
      int <- switch(input$var, 
                    "Number of participants" =res_SD_A,
                    "Number of observations" = res_SD_A,
                    "Number of assessments" = res_SD_A
      )
      
      slo <- switch(input$var, 
                    "Number of participants" = 0,
                    "Number of observations" = 0,
                    "Number of assessments" = 0
      )
      a<-which(is.na(SD_I_CIL)==FALSE)
      b<-which(is.na(yvals)==FALSE)
      c<-which(is.na(SD_I_CIU)==FALSE)
      d<-Reduce(intersect, list(a,b,c))
      
      
      plot(loop1[d], sqrt(exp(yvals[d]^2)-1)*100, lty=3, col="cadetblue", ylab="Analytical CV %", xlab=xlab, ylim=c(min(sqrt(exp(SD_A_CIL[d]^2)-1)*100), max(sqrt(exp(SD_A_CIU[d]^2)-1)*100)))
      abline(sqrt(exp(int^2)-1)*100, slo)
      lines(loop1, sqrt(exp(SD_A_CIU[d]^2)-1)*100, lty=3, lwd=1,col="cadetblue4")
      lines(loop1, sqrt(exp(SD_A_CIL[d]^2)-1)*100, lty=3, lwd=1,col="cadetblue4")
    })
    
    output$plot8 <- renderPlot({
      ####################################################################
      ####################################################################
      ###############################INPUTS###############################
      ####################################################################
      #Inputs
      n1 <-switch(input$var, 
                  "Number of participants" = as.numeric(seq(from=input$rangen1[1], to=input$rangen1[2], by=1)),
                  "Number of observations" = as.numeric(input$n1),
                  "Number of assessments" = as.numeric(input$n1)
      )
      n2 <-switch(input$var, 
                  "Number of participants" = as.numeric(input$n2),
                  "Number of observations" = as.numeric(seq(from=input$rangen2[1], to=input$rangen2[2], by=1)),
                  "Number of assessments" = as.numeric(input$n2)
      )
      n3 <-switch(input$var, 
                  "Number of participants" = as.numeric(input$n3),
                  "Number of observations" = as.numeric(input$n3),
                  "Number of assessments" = as.numeric(seq(from=input$rangen3[1], to=input$rangen3[2], by=1))
      )
      res_SD_A <-switch(input$var, 
                        "Number of participants" = as.numeric(sqrt(log(1+(input$sa/100)^2))),
                        "Number of observations" = as.numeric(sqrt(log(1+(input$sa/100)^2))),
                        "Number of assessments" = as.numeric(sqrt(log(1+(input$sa/100)^2)))
      )
      res_SD_I <-switch(input$var, 
                        "Number of participants" = as.numeric(sqrt(log(1+(input$si/100)^2))),
                        "Number of observations" = as.numeric(sqrt(log(1+(input$si/100)^2))),
                        "Number of assessments" = as.numeric(sqrt(log(1+(input$si/100)^2)))
      )
      res_SD_G <-switch(input$var, 
                        "Number of participants" = as.numeric(sqrt(log(1+(input$sg/100)^2))),
                        "Number of observations" = as.numeric(sqrt(log(1+(input$sg/100)^2))),
                        "Number of assessments" = as.numeric(sqrt(log(1+(input$sg/100)^2)))
      )
      loop <- switch(input$var, 
                     "Number of participants" = as.numeric(seq(from=input$rangen1[1], to=input$rangen1[2], by=1)),
                     "Number of observations" = as.numeric(seq(from=input$rangen2[1], to=input$rangen2[2], by=1)),
                     "Number of assessments" = as.numeric(seq(from=input$rangen3[1], to=input$rangen3[2], by=1))
      )
      xlab <- switch(input$var, 
                     "Number of participants" = "Number of participants",
                     "Number of observations" = "Number of observations",
                     "Number of assessments" = "Number of assessments"
      )
      
      mean<-switch(input$choice,
                   "Normal"=as.numeric(input$mean),
                   "Log-Normal"=as.numeric(10)
      )
      
      alpha<-as.numeric(input$alpha)
      loop1 <- switch(input$var, 
                      "Number of participants" = loop,
                      "Number of observations" = loop,
                      "Number of assessments" = loop
      )
      
      
      #####################################################################
      #####################################################################
      #####################CONFIDIENCE INTERVALS ##########################
      #####################################################################
      
      #degrees of freedom
      
      G<-n1-1
      I<-(n2-1)*n1
      A<-(n3-1)*n1*n2
      T<-n1*n2*n3-1
      
      #S
      
      S_G<-sqrt((res_SD_A^2)+(n3*(res_SD_I^2))+(n2*n3*(res_SD_G^2)))
      S_I<-sqrt(res_SD_A^2+(n3*res_SD_I^2))
      S_A<-sqrt(res_SD_A^2)
      
      
      #alpha
      
      alpha2<-alpha/200
      
      #G
      G_G<-1-(1/qf(alpha2, G, Inf, lower.tail=FALSE))
      G_I<-1-(1/qf(alpha2, I, Inf, lower.tail=FALSE))
      G_A<-1-(1/qf(alpha2, A, Inf, lower.tail=FALSE))
      
      #H
      H_G<-(1/qf(1-alpha2, G, Inf, lower.tail=FALSE))-1
      H_I<-(1/qf(1-alpha2, I, Inf, lower.tail=FALSE))-1
      H_A<-(1/qf(1-alpha2, A, Inf, lower.tail=FALSE))-1
      
      #G
      G_GI<-(((qf(alpha2, G, I, lower.tail=FALSE)-1)^2)- (G_G^2*qf(alpha2, G, I, lower.tail=FALSE)^2)-H_I^2)/ qf(alpha2, G, I, lower.tail=FALSE)
      G_IA<-(((qf(alpha2, I, A, lower.tail=FALSE)-1)^2)- (G_I^2*qf(alpha2, I, A, lower.tail=FALSE)^2)-H_A^2)/ qf(alpha2, I, A, lower.tail=FALSE)
      
      #H
      H_GI<-(((1-qf(1-alpha2, G, I, lower.tail=FALSE))^2)- (H_G^2*qf(1-alpha2, G, I, lower.tail=FALSE)^2)-G_I^2)/ qf(1-alpha2, G, I, lower.tail=FALSE)
      H_IA<-(((1-qf(1-alpha2, I, A, lower.tail=FALSE))^2)- (H_I^2*qf(1-alpha2, I, A, lower.tail=FALSE)^2)-G_A^2)/ qf(1-alpha2, I, A, lower.tail=FALSE)
      
      #V
      V_GL<-G_G^2*S_G^4+H_I^2*S_I^4+G_GI*S_G^2*S_I^2
      V_GU<-H_G^2*S_G^4+G_I^2*S_I^4+H_GI*S_G^2*S_I^2
      V_IL<-G_I^2*S_I^4+H_A^2*S_A^4+G_IA*S_I^2*S_A^2
      V_IU<-H_I^2*S_I^4+G_A^2*S_A^4+H_IA*S_I^2*S_A^2
      
      var_A_LB<-S_A^2/qf(alpha2, A, Inf, lower.tail=FALSE)
      var_A_UB<-S_A^2/qf(1-alpha2, A, Inf, lower.tail=FALSE)
      var_I_LB<-(S_I^2-S_A^2-sqrt(V_IL))/n3
      var_I_UB<-(S_I^2-S_A^2+sqrt(V_IU))/n3
      var_G_LB<-(S_G^2-S_I^2-sqrt(V_GL))/(n2*n3)
      var_G_UB<-(S_G^2-S_I^2+sqrt(V_GU))/(n2*n3)
      
      
      SD_A_CIL<-sqrt(var_A_LB)
      SD_A_CIU<-sqrt(var_A_UB)
      SD_I_CIL<-sqrt(var_I_LB)
      SD_I_CIU<-sqrt(var_I_UB)
      SD_G_CIL<-sqrt(var_G_LB)
      SD_G_CIU<-sqrt(var_G_UB)
      
      
      #####################################################################
      #####################################################################
      #####################UPPER AND LOWER CIS#############################
      #####################################################################
      
      ######SD_A
      #lower CI
      SD_A_CIL
      #upper CI
      SD_A_CIU
      
      #SD_I
      #lower CI
      SD_I_CIL
      #upper CI
      SD_I_CIU
      
      #SD_G
      #lower CI
      SD_G_CIL
      #upper CI
      SD_G_CIU
      
      yvals <- switch(input$var, 
                      "Number of participants" = rep(res_SD_I[1], length(loop)),
                      "Number of observations" = rep(res_SD_I[1], length(loop)),
                      "Number of assessments" = rep(res_SD_I[1], length(loop))
      )
      
      int <- switch(input$var, 
                    "Number of participants" =res_SD_I,
                    "Number of observations" = res_SD_I,
                    "Number of assessments" = res_SD_I
      )
      
      slo <- switch(input$var, 
                    "Number of participants" = 0,
                    "Number of observations" = 0,
                    "Number of assessments" = 0
      )
      a<-which(is.na(SD_I_CIL)==FALSE)
      b<-which(is.na(yvals)==FALSE)
      c<-which(is.na(SD_I_CIU)==FALSE)
      d<-Reduce(intersect, list(a,b,c))
      
      
      plot(loop1[d], sqrt(exp(yvals[d]^2)-1)*100, lty=3, col="cadetblue", ylab="Within-individual CV %", xlab=xlab, ylim=c(min(sqrt(exp(SD_I_CIL[d]^2)-1)*100), max(sqrt(exp(SD_I_CIU[d]^2)-1)*100)))
      abline(sqrt(exp(int^2)-1)*100, slo)
      lines(loop1, sqrt(exp(SD_I_CIU[d]^2)-1)*100, lty=3, lwd=1,col="cadetblue4")
      lines(loop1, sqrt(exp(SD_I_CIL[d]^2)-1)*100, lty=3, lwd=1,col="cadetblue4")
    })
    
    output$plot9 <- renderPlot({
      ####################################################################
      ####################################################################
      ###############################INPUTS###############################
      ####################################################################
      #Inputs
      n1 <-switch(input$var, 
                  "Number of participants" = as.numeric(seq(from=input$rangen1[1], to=input$rangen1[2], by=1)),
                  "Number of observations" = as.numeric(input$n1),
                  "Number of assessments" = as.numeric(input$n1)
      )
      n2 <-switch(input$var, 
                  "Number of participants" = as.numeric(input$n2),
                  "Number of observations" = as.numeric(seq(from=input$rangen2[1], to=input$rangen2[2], by=1)),
                  "Number of assessments" = as.numeric(input$n2)
      )
      n3 <-switch(input$var, 
                  "Number of participants" = as.numeric(input$n3),
                  "Number of observations" = as.numeric(input$n3),
                  "Number of assessments" = as.numeric(seq(from=input$rangen3[1], to=input$rangen3[2], by=1))
      )
      res_SD_A <-switch(input$var, 
                        "Number of participants" = as.numeric(sqrt(log(1+(input$sa/100)^2))),
                        "Number of observations" = as.numeric(sqrt(log(1+(input$sa/100)^2))),
                        "Number of assessments" = as.numeric(sqrt(log(1+(input$sa/100)^2)))
      )
      res_SD_I <-switch(input$var, 
                        "Number of participants" = as.numeric(sqrt(log(1+(input$si/100)^2))),
                        "Number of observations" = as.numeric(sqrt(log(1+(input$si/100)^2))),
                        "Number of assessments" = as.numeric(sqrt(log(1+(input$si/100)^2)))
      )
      res_SD_G <-switch(input$var, 
                        "Number of participants" = as.numeric(sqrt(log(1+(input$sg/100)^2))),
                        "Number of observations" = as.numeric(sqrt(log(1+(input$sg/100)^2))),
                        "Number of assessments" = as.numeric(sqrt(log(1+(input$sg/100)^2)))
      )
      loop <- switch(input$var, 
                     "Number of participants" = as.numeric(seq(from=input$rangen1[1], to=input$rangen1[2], by=1)),
                     "Number of observations" = as.numeric(seq(from=input$rangen2[1], to=input$rangen2[2], by=1)),
                     "Number of assessments" = as.numeric(seq(from=input$rangen3[1], to=input$rangen3[2], by=1))
      )
      xlab <- switch(input$var, 
                     "Number of participants" = "Number of participants",
                     "Number of observations" = "Number of observations",
                     "Number of assessments" = "Number of assessments"
      )
      
      mean<-switch(input$choice,
                   "Normal"=as.numeric(input$mean),
                   "Log-Normal"=as.numeric(10)
      )
      
      alpha<-as.numeric(input$alpha)
      loop1 <- switch(input$var, 
                      "Number of participants" = loop,
                      "Number of observations" = loop,
                      "Number of assessments" = loop
      )
      
      
      #####################################################################
      #####################################################################
      #####################CONFIDIENCE INTERVALS ##########################
      #####################################################################
      
      #degrees of freedom
      
      G<-n1-1
      I<-(n2-1)*n1
      A<-(n3-1)*n1*n2
      T<-n1*n2*n3-1
      
      #S
      
      S_G<-sqrt((res_SD_A^2)+(n3*(res_SD_I^2))+(n2*n3*(res_SD_G^2)))
      S_I<-sqrt(res_SD_A^2+(n3*res_SD_I^2))
      S_A<-sqrt(res_SD_A^2)
      
      
      #alpha
      
      alpha2<-alpha/200
      
      #G
      G_G<-1-(1/qf(alpha2, G, Inf, lower.tail=FALSE))
      G_I<-1-(1/qf(alpha2, I, Inf, lower.tail=FALSE))
      G_A<-1-(1/qf(alpha2, A, Inf, lower.tail=FALSE))
      
      #H
      H_G<-(1/qf(1-alpha2, G, Inf, lower.tail=FALSE))-1
      H_I<-(1/qf(1-alpha2, I, Inf, lower.tail=FALSE))-1
      H_A<-(1/qf(1-alpha2, A, Inf, lower.tail=FALSE))-1
      
      #G
      G_GI<-(((qf(alpha2, G, I, lower.tail=FALSE)-1)^2)- (G_G^2*qf(alpha2, G, I, lower.tail=FALSE)^2)-H_I^2)/ qf(alpha2, G, I, lower.tail=FALSE)
      G_IA<-(((qf(alpha2, I, A, lower.tail=FALSE)-1)^2)- (G_I^2*qf(alpha2, I, A, lower.tail=FALSE)^2)-H_A^2)/ qf(alpha2, I, A, lower.tail=FALSE)
      
      #H
      H_GI<-(((1-qf(1-alpha2, G, I, lower.tail=FALSE))^2)- (H_G^2*qf(1-alpha2, G, I, lower.tail=FALSE)^2)-G_I^2)/ qf(1-alpha2, G, I, lower.tail=FALSE)
      H_IA<-(((1-qf(1-alpha2, I, A, lower.tail=FALSE))^2)- (H_I^2*qf(1-alpha2, I, A, lower.tail=FALSE)^2)-G_A^2)/ qf(1-alpha2, I, A, lower.tail=FALSE)
      
      #V
      V_GL<-G_G^2*S_G^4+H_I^2*S_I^4+G_GI*S_G^2*S_I^2
      V_GU<-H_G^2*S_G^4+G_I^2*S_I^4+H_GI*S_G^2*S_I^2
      V_IL<-G_I^2*S_I^4+H_A^2*S_A^4+G_IA*S_I^2*S_A^2
      V_IU<-H_I^2*S_I^4+G_A^2*S_A^4+H_IA*S_I^2*S_A^2
      
      var_A_LB<-S_A^2/qf(alpha2, A, Inf, lower.tail=FALSE)
      var_A_UB<-S_A^2/qf(1-alpha2, A, Inf, lower.tail=FALSE)
      var_I_LB<-(S_I^2-S_A^2-sqrt(V_IL))/n3
      var_I_UB<-(S_I^2-S_A^2+sqrt(V_IU))/n3
      var_G_LB<-(S_G^2-S_I^2-sqrt(V_GL))/(n2*n3)
      var_G_UB<-(S_G^2-S_I^2+sqrt(V_GU))/(n2*n3)
      
      
      SD_A_CIL<-sqrt(var_A_LB)
      SD_A_CIU<-sqrt(var_A_UB)
      SD_I_CIL<-sqrt(var_I_LB)
      SD_I_CIU<-sqrt(var_I_UB)
      SD_G_CIL<-sqrt(var_G_LB)
      SD_G_CIU<-sqrt(var_G_UB)
      
      
      #####################################################################
      #####################################################################
      #####################UPPER AND LOWER CIS#############################
      #####################################################################
      
      ######SD_A
      #lower CI
      SD_A_CIL
      #upper CI
      SD_A_CIU
      
      #SD_I
      #lower CI
      SD_I_CIL
      #upper CI
      SD_I_CIU
      
      #SD_G
      #lower CI
      SD_G_CIL
      #upper CI
      SD_G_CIU
      
      yvals <- switch(input$var, 
                      "Number of participants" = rep(res_SD_G[1], length(loop)),
                      "Number of observations" = rep(res_SD_G[1], length(loop)),
                      "Number of assessments" = rep(res_SD_G[1], length(loop))
      )
      
      int <- switch(input$var, 
                    "Number of participants" =res_SD_G,
                    "Number of observations" = res_SD_G,
                    "Number of assessments" = res_SD_G
      )
      
      slo <- switch(input$var, 
                    "Number of participants" = 0,
                    "Number of observations" = 0,
                    "Number of assessments" = 0
      )
      a<-which(is.na(SD_I_CIL)==FALSE)
      b<-which(is.na(yvals)==FALSE)
      c<-which(is.na(SD_I_CIU)==FALSE)
      d<-Reduce(intersect, list(a,b,c))
      
      
      plot(loop1[d], sqrt(exp(yvals[d]^2)-1)*100, lty=3, col="cadetblue", ylab="Between-individual CV %", xlab=xlab, ylim=c(min(sqrt(exp(SD_G_CIL[d]^2)-1)*100), max(sqrt(exp(SD_G_CIU[d]^2)-1)*100)))
      abline(sqrt(exp(int^2)-1)*100, slo)
      lines(loop1, sqrt(exp(SD_G_CIU[d]^2)-1)*100, lty=3, lwd=1,col="cadetblue4")
      lines(loop1, sqrt(exp(SD_G_CIL[d]^2)-1)*100, lty=3, lwd=1,col="cadetblue4")
    })
    
    
    output$plot4A <- renderPlot({
      ####################################################################
      ####################################################################
      ###############################INPUTS###############################
      ####################################################################
      #Inputs
      
      
      n1 <-switch(input$var, 
                  "Number of participants" = as.numeric(seq(from=input$rangen1[1], to=input$rangen1[2], by=1)),
                  "Number of observations" = as.numeric(input$n1),
                  "Number of assessments" = as.numeric(input$n1)
      )
      n2 <-switch(input$var, 
                  "Number of participants" = as.numeric(input$n2),
                  "Number of observations" = as.numeric(seq(from=input$rangen2[1], to=input$rangen2[2], by=1)),
                  "Number of assessments" = as.numeric(input$n2)
      )
      n3 <-switch(input$var, 
                  "Number of participants" = as.numeric(input$n3),
                  "Number of observations" = as.numeric(input$n3),
                  "Number of assessments" = as.numeric(seq(from=input$rangen3[1], to=input$rangen3[2], by=1))
      )
      res_SD_A <-switch(input$var, 
                        "Number of participants" = as.numeric(input$sda),
                        "Number of observations" = as.numeric(input$sda),
                        "Number of assessments" = as.numeric(input$sda)
      )
      res_SD_I <-switch(input$var, 
                        "Number of participants" = as.numeric(input$sdi),
                        "Number of observations" = as.numeric(input$sdi),
                        "Number of assessments" = as.numeric(input$sdi)
      )
      res_SD_G <-switch(input$var, 
                        "Number of participants" = as.numeric(input$sdg),
                        "Number of observations" = as.numeric(input$sdg),
                        "Number of assessments" = as.numeric(input$sdg)
      )
      loop <- switch(input$var, 
                     "Number of participants" = as.numeric(seq(from=input$rangen1[1], to=input$rangen1[2], by=1)),
                     "Number of observations" = as.numeric(seq(from=input$rangen2[1], to=input$rangen2[2], by=1)),
                     "Number of assessments" = as.numeric(seq(from=input$rangen3[1], to=input$rangen3[2], by=1))
      )                 
      
      xlab <- switch(input$var, 
                     "Number of participants" = "Number of participants",
                     "Number of observations" = "Number of observations",
                     "Number of assessments" = "Number of assessments"
      )
      
      
      
      alpha<-as.numeric(input$alpha)
      
      loop1 <- switch(input$var, 
                      "Number of participants" = loop,
                      "Number of observations" = loop,
                      "Number of assessments" = loop
      )
      
      
      
      #####################################################################
      #####################################################################
      #####################CONFIDIENCE INTERVALS ##########################
      #####################################################################
      
      #degrees of freedom
      
      G<-n1-1
      I<-(n2-1)*n1
      A<-(n3-1)*n1*n2
      T<-n1*n2*n3-1
      
      #S
      
      S_G<-sqrt((res_SD_A^2)+(n3*(res_SD_I^2))+(n2*n3*(res_SD_G^2)))
      S_I<-sqrt(res_SD_A^2+(n3*res_SD_I^2))
      S_A<-sqrt(res_SD_A^2)
      
      
      #alpha
      
      alpha2<-alpha/200
      
      #G
      G_G<-1-(1/qf(alpha2, G, Inf, lower.tail=FALSE))
      G_I<-1-(1/qf(alpha2, I, Inf, lower.tail=FALSE))
      G_A<-1-(1/qf(alpha2, A, Inf, lower.tail=FALSE))
      
      #H
      H_G<-(1/qf(1-alpha2, G, Inf, lower.tail=FALSE))-1
      H_I<-(1/qf(1-alpha2, I, Inf, lower.tail=FALSE))-1
      H_A<-(1/qf(1-alpha2, A, Inf, lower.tail=FALSE))-1
      
      #G
      G_GI<-(((qf(alpha2, G, I, lower.tail=FALSE)-1)^2)- (G_G^2*qf(alpha2, G, I, lower.tail=FALSE)^2)-H_I^2)/ qf(alpha2, G, I, lower.tail=FALSE)
      G_IA<-(((qf(alpha2, I, A, lower.tail=FALSE)-1)^2)- (G_I^2*qf(alpha2, I, A, lower.tail=FALSE)^2)-H_A^2)/ qf(alpha2, I, A, lower.tail=FALSE)
      
      #H
      H_GI<-(((1-qf(1-alpha2, G, I, lower.tail=FALSE))^2)- (H_G^2*qf(1-alpha2, G, I, lower.tail=FALSE)^2)-G_I^2)/ qf(1-alpha2, G, I, lower.tail=FALSE)
      H_IA<-(((1-qf(1-alpha2, I, A, lower.tail=FALSE))^2)- (H_I^2*qf(1-alpha2, I, A, lower.tail=FALSE)^2)-G_A^2)/ qf(1-alpha2, I, A, lower.tail=FALSE)
      
      #V
      V_GL<-G_G^2*S_G^4+H_I^2*S_I^4+G_GI*S_G^2*S_I^2
      V_GU<-H_G^2*S_G^4+G_I^2*S_I^4+H_GI*S_G^2*S_I^2
      V_IL<-G_I^2*S_I^4+H_A^2*S_A^4+G_IA*S_I^2*S_A^2
      V_IU<-H_I^2*S_I^4+G_A^2*S_A^4+H_IA*S_I^2*S_A^2
      
      var_A_LB<-S_A^2/qf(alpha2, A, Inf, lower.tail=FALSE)
      var_A_UB<-S_A^2/qf(1-alpha2, A, Inf, lower.tail=FALSE)
      var_I_LB<-(S_I^2-S_A^2-sqrt(V_IL))/n3
      var_I_UB<-(S_I^2-S_A^2+sqrt(V_IU))/n3
      var_G_LB<-(S_G^2-S_I^2-sqrt(V_GL))/(n2*n3)
      var_G_UB<-(S_G^2-S_I^2+sqrt(V_GU))/(n2*n3)
      
      
      SD_A_CIL<-sqrt(var_A_LB)
      SD_A_CIU<-sqrt(var_A_UB)
      SD_I_CIL<-sqrt(var_I_LB)
      SD_I_CIU<-sqrt(var_I_UB)
      SD_G_CIL<-sqrt(var_G_LB)
      SD_G_CIU<-sqrt(var_G_UB)
      
      
      #####################################################################
      #####################################################################
      #####################UPPER AND LOWER CIS#############################
      #####################################################################
      
      ######SD_A
      #lower CI
      SD_A_CIL
      #upper CI
      SD_A_CIU
      
      #SD_I
      #lower CI
      SD_I_CIL
      #upper CI
      SD_I_CIU
      
      #SD_G
      #lower CI
      SD_G_CIL
      #upper CI
      SD_G_CIU
      
      yvals <- switch(input$var, 
                      "Number of participants" = rep(res_SD_A[1], length(loop)),
                      "Number of observations" = rep(res_SD_A[1], length(loop)),
                      "Number of assessments" = rep(res_SD_A[1], length(loop))
      )
      
      int <- switch(input$var, 
                    "Number of participants" =res_SD_A,
                    "Number of observations" = res_SD_A,
                    "Number of assessments" = res_SD_A
      )
      
      slo <- switch(input$var, 
                    "Number of participants" = 0,
                    "Number of observations" = 0,
                    "Number of assessments" = 0
                    
      )
      
      a<-which(is.na(SD_I_CIL)==FALSE)
      b<-which(is.na(yvals)==FALSE)
      c<-which(is.na(SD_I_CIU)==FALSE)
      d<-Reduce(intersect, list(a,b,c))
      
      plot(loop1[d], yvals, lty=3, col="cadetblue", ylab="Analytical SD", xlab=xlab, ylim=c(min(SD_A_CIL[d]), max(SD_A_CIU[d])))
      abline(int, slo)
      lines(loop1[d], SD_A_CIU[d], lty=3, lwd=1,col="cadetblue4")
      lines(loop1[d], SD_A_CIL[d], lty=3, lwd=1,col="cadetblue4")
    })
    
    
    output$plot5A <- renderPlot({
      ####################################################################
      ####################################################################
      ###############################INPUTS###############################
      ####################################################################
      #Inputs
      
      
      
      n1 <-switch(input$var, 
                  "Number of participants" = as.numeric(seq(from=input$rangen1[1], to=input$rangen1[2], by=1)),
                  "Number of observations" = as.numeric(input$n1),
                  "Number of assessments" = as.numeric(input$n1)
      )
      n2 <-switch(input$var, 
                  "Number of participants" = as.numeric(input$n2),
                  "Number of observations" = as.numeric(seq(from=input$rangen2[1], to=input$rangen2[2], by=1)),
                  "Number of assessments" = as.numeric(input$n2)
      )
      n3 <-switch(input$var, 
                  "Number of participants" = as.numeric(input$n3),
                  "Number of observations" = as.numeric(input$n3),
                  "Number of assessments" = as.numeric(seq(from=input$rangen3[1], to=input$rangen3[2], by=1))
      )
      res_SD_A <-switch(input$var, 
                        "Number of participants" = as.numeric(input$sda),
                        "Number of observations" = as.numeric(input$sda),
                        "Number of assessments" = as.numeric(input$sda)
      )
      res_SD_I <-switch(input$var, 
                        "Number of participants" = as.numeric(input$sdi),
                        "Number of observations" = as.numeric(input$sdi),
                        "Number of assessments" = as.numeric(input$sdi)
      )
      res_SD_G <-switch(input$var, 
                        "Number of participants" = as.numeric(input$sdg),
                        "Number of observations" = as.numeric(input$sdg),
                        "Number of assessments" = as.numeric(input$sdg)
                        
      )
      loop <- switch(input$var, 
                     "Number of participants" = as.numeric(seq(from=input$rangen1[1], to=input$rangen1[2], by=1)),
                     "Number of observations" = as.numeric(seq(from=input$rangen2[1], to=input$rangen2[2], by=1)),
                     "Number of assessments" = as.numeric(seq(from=input$rangen3[1], to=input$rangen3[2], by=1))
      )                     
      xlab <- switch(input$var, 
                     "Number of participants" = "Number of participants",
                     "Number of observations" = "Number of observations",
                     "Number of assessments" = "Number of assessments"
      )
      
      
      
      alpha<-as.numeric(input$alpha)
      
      loop1 <- switch(input$var, 
                      "Number of participants" = loop,
                      "Number of observations" = loop,
                      "Number of assessments" = loop
      )
      
      
      
      
      #####################################################################
      #####################################################################
      #####################CONFIDIENCE INTERVALS ##########################
      #####################################################################
      
      #degrees of freedom
      
      G<-n1-1
      I<-(n2-1)*n1
      A<-(n3-1)*n1*n2
      T<-n1*n2*n3-1
      
      #S
      
      S_G<-sqrt((res_SD_A^2)+(n3*(res_SD_I^2))+(n2*n3*(res_SD_G^2)))
      S_I<-sqrt(res_SD_A^2+(n3*res_SD_I^2))
      S_A<-sqrt(res_SD_A^2)
      
      
      #alpha
      
      alpha2<-alpha/200
      
      #G
      G_G<-1-(1/qf(alpha2, G, Inf, lower.tail=FALSE))
      G_I<-1-(1/qf(alpha2, I, Inf, lower.tail=FALSE))
      G_A<-1-(1/qf(alpha2, A, Inf, lower.tail=FALSE))
      
      #H
      H_G<-(1/qf(1-alpha2, G, Inf, lower.tail=FALSE))-1
      H_I<-(1/qf(1-alpha2, I, Inf, lower.tail=FALSE))-1
      H_A<-(1/qf(1-alpha2, A, Inf, lower.tail=FALSE))-1
      
      #G
      G_GI<-(((qf(alpha2, G, I, lower.tail=FALSE)-1)^2)- (G_G^2*qf(alpha2, G, I, lower.tail=FALSE)^2)-H_I^2)/ qf(alpha2, G, I, lower.tail=FALSE)
      G_IA<-(((qf(alpha2, I, A, lower.tail=FALSE)-1)^2)- (G_I^2*qf(alpha2, I, A, lower.tail=FALSE)^2)-H_A^2)/ qf(alpha2, I, A, lower.tail=FALSE)
      
      #H
      H_GI<-(((1-qf(1-alpha2, G, I, lower.tail=FALSE))^2)- (H_G^2*qf(1-alpha2, G, I, lower.tail=FALSE)^2)-G_I^2)/ qf(1-alpha2, G, I, lower.tail=FALSE)
      H_IA<-(((1-qf(1-alpha2, I, A, lower.tail=FALSE))^2)- (H_I^2*qf(1-alpha2, I, A, lower.tail=FALSE)^2)-G_A^2)/ qf(1-alpha2, I, A, lower.tail=FALSE)
      
      #V
      V_GL<-G_G^2*S_G^4+H_I^2*S_I^4+G_GI*S_G^2*S_I^2
      V_GU<-H_G^2*S_G^4+G_I^2*S_I^4+H_GI*S_G^2*S_I^2
      V_IL<-G_I^2*S_I^4+H_A^2*S_A^4+G_IA*S_I^2*S_A^2
      V_IU<-H_I^2*S_I^4+G_A^2*S_A^4+H_IA*S_I^2*S_A^2
      
      var_A_LB<-S_A^2/qf(alpha2, A, Inf, lower.tail=FALSE)
      var_A_UB<-S_A^2/qf(1-alpha2, A, Inf, lower.tail=FALSE)
      var_I_LB<-(S_I^2-S_A^2-sqrt(V_IL))/n3
      var_I_UB<-(S_I^2-S_A^2+sqrt(V_IU))/n3
      var_G_LB<-(S_G^2-S_I^2-sqrt(V_GL))/(n2*n3)
      var_G_UB<-(S_G^2-S_I^2+sqrt(V_GU))/(n2*n3)
      
      
      SD_A_CIL<-sqrt(var_A_LB)
      SD_A_CIU<-sqrt(var_A_UB)
      SD_I_CIL<-sqrt(var_I_LB)
      SD_I_CIU<-sqrt(var_I_UB)
      SD_G_CIL<-sqrt(var_G_LB)
      SD_G_CIU<-sqrt(var_G_UB)
      
      
      #####################################################################
      #####################################################################
      #####################UPPER AND LOWER CIS#############################
      #####################################################################
      
      ######SD_A
      #lower CI
      SD_A_CIL
      #upper CI
      SD_A_CIU
      
      #SD_I
      #lower CI
      SD_I_CIL
      #upper CI
      SD_I_CIU
      
      #SD_G
      #lower CI
      SD_G_CIL
      #upper CI
      SD_G_CIU
      
      yvals <- switch(input$var, 
                      "Number of participants" = rep(res_SD_I[1], length(loop)),
                      "Number of observations" = rep(res_SD_I[1], length(loop)),
                      "Number of assessments" = rep(res_SD_I[1], length(loop))
      )
      
      int <- switch(input$var, 
                    "Number of participants" =res_SD_I,
                    "Number of observations" = res_SD_I,
                    "Number of assessments" = res_SD_I
      )
      
      slo <- switch(input$var, 
                    "Number of participants" = 0,
                    "Number of observations" = 0,
                    "Number of assessments" = 0
      )
      
      a<-which(is.na(SD_I_CIL)==FALSE)
      b<-which(is.na(yvals)==FALSE)
      c<-which(is.na(SD_I_CIU)==FALSE)
      d<-Reduce(intersect, list(a,b,c))
      
      
      plot(loop1[d], yvals[d], lty=3, col="cadetblue", ylab="Within-indivudual SD", xlab=xlab, ylim=c(min(SD_I_CIL[d]), max(SD_I_CIU[d])))
      abline(int, slo)
      lines(loop1[d], SD_I_CIU[d], lty=3, lwd=1,col="cadetblue4")
      lines(loop1[d], SD_I_CIL[d], lty=3, lwd=1,col="cadetblue4")
    })
    
    
    output$plot6A <- renderPlot({
      ####################################################################
      ####################################################################
      ###############################INPUTS###############################
      ####################################################################
      #Inputs
      
      
      
      n1 <-switch(input$var, 
                  "Number of participants" = as.numeric(seq(from=input$rangen1[1], to=input$rangen1[2], by=1)),
                  "Number of observations" = as.numeric(input$n1),
                  "Number of assessments" = as.numeric(input$n1)
      )
      n2 <-switch(input$var, 
                  "Number of participants" = as.numeric(input$n2),
                  "Number of observations" = as.numeric(seq(from=input$rangen2[1], to=input$rangen2[2], by=1)),
                  "Number of assessments" = as.numeric(input$n2)
      )
      n3 <-switch(input$var, 
                  "Number of participants" = as.numeric(input$n3),
                  "Number of observations" = as.numeric(input$n3),
                  "Number of assessments" = as.numeric(seq(from=input$rangen3[1], to=input$rangen3[2], by=1))
      )
      res_SD_A <-switch(input$var, 
                        "Number of participants" = as.numeric(input$sda),
                        "Number of observations" = as.numeric(input$sda),
                        "Number of assessments" = as.numeric(input$sda)
      )
      res_SD_I <-switch(input$var, 
                        "Number of participants" = as.numeric(input$sdi),
                        "Number of observations" = as.numeric(input$sdi),
                        "Number of assessments" = as.numeric(input$sdi)
      )
      res_SD_G <-switch(input$var, 
                        "Number of participants" = as.numeric(input$sdg),
                        "Number of observations" = as.numeric(input$sdg),
                        "Number of assessments" = as.numeric(input$sdg)
      )
      loop <- switch(input$var, 
                     "Number of participants" = as.numeric(seq(from=input$rangen1[1], to=input$rangen1[2], by=1)),
                     "Number of observations" = as.numeric(seq(from=input$rangen2[1], to=input$rangen2[2], by=1)),
                     "Number of assessments" = as.numeric(seq(from=input$rangen3[1], to=input$rangen3[2], by=1))
      )                 
      
      xlab <- switch(input$var, 
                     "Number of participants" = "Number of participants",
                     "Number of observations" = "Number of observations",
                     "Number of assessments" = "Number of assessments"
      )
      
      
      
      alpha<-as.numeric(input$alpha)
      
      loop1 <- switch(input$var, 
                      "Number of participants" = loop,
                      "Number of observations" = loop,
                      "Number of assessments" = loop
      )
      
      
      
      #####################################################################
      #####################################################################
      #####################CONFIDIENCE INTERVALS ##########################
      #####################################################################
      
      #degrees of freedom
      
      G<-n1-1
      I<-(n2-1)*n1
      A<-(n3-1)*n1*n2
      T<-n1*n2*n3-1
      
      #S
      
      S_G<-sqrt((res_SD_A^2)+(n3*(res_SD_I^2))+(n2*n3*(res_SD_G^2)))
      S_I<-sqrt(res_SD_A^2+(n3*res_SD_I^2))
      S_A<-sqrt(res_SD_A^2)
      
      
      #alpha
      
      alpha2<-alpha/200
      
      #G
      G_G<-1-(1/qf(alpha2, G, Inf, lower.tail=FALSE))
      G_I<-1-(1/qf(alpha2, I, Inf, lower.tail=FALSE))
      G_A<-1-(1/qf(alpha2, A, Inf, lower.tail=FALSE))
      
      #H
      H_G<-(1/qf(1-alpha2, G, Inf, lower.tail=FALSE))-1
      H_I<-(1/qf(1-alpha2, I, Inf, lower.tail=FALSE))-1
      H_A<-(1/qf(1-alpha2, A, Inf, lower.tail=FALSE))-1
      
      #G
      G_GI<-(((qf(alpha2, G, I, lower.tail=FALSE)-1)^2)- (G_G^2*qf(alpha2, G, I, lower.tail=FALSE)^2)-H_I^2)/ qf(alpha2, G, I, lower.tail=FALSE)
      G_IA<-(((qf(alpha2, I, A, lower.tail=FALSE)-1)^2)- (G_I^2*qf(alpha2, I, A, lower.tail=FALSE)^2)-H_A^2)/ qf(alpha2, I, A, lower.tail=FALSE)
      
      #H
      H_GI<-(((1-qf(1-alpha2, G, I, lower.tail=FALSE))^2)- (H_G^2*qf(1-alpha2, G, I, lower.tail=FALSE)^2)-G_I^2)/ qf(1-alpha2, G, I, lower.tail=FALSE)
      H_IA<-(((1-qf(1-alpha2, I, A, lower.tail=FALSE))^2)- (H_I^2*qf(1-alpha2, I, A, lower.tail=FALSE)^2)-G_A^2)/ qf(1-alpha2, I, A, lower.tail=FALSE)
      
      #V
      V_GL<-G_G^2*S_G^4+H_I^2*S_I^4+G_GI*S_G^2*S_I^2
      V_GU<-H_G^2*S_G^4+G_I^2*S_I^4+H_GI*S_G^2*S_I^2
      V_IL<-G_I^2*S_I^4+H_A^2*S_A^4+G_IA*S_I^2*S_A^2
      V_IU<-H_I^2*S_I^4+G_A^2*S_A^4+H_IA*S_I^2*S_A^2
      
      var_A_LB<-S_A^2/qf(alpha2, A, Inf, lower.tail=FALSE)
      var_A_UB<-S_A^2/qf(1-alpha2, A, Inf, lower.tail=FALSE)
      var_I_LB<-(S_I^2-S_A^2-sqrt(V_IL))/n3
      var_I_UB<-(S_I^2-S_A^2+sqrt(V_IU))/n3
      var_G_LB<-(S_G^2-S_I^2-sqrt(V_GL))/(n2*n3)
      var_G_UB<-(S_G^2-S_I^2+sqrt(V_GU))/(n2*n3)
      
      
      SD_A_CIL<-sqrt(var_A_LB)
      SD_A_CIU<-sqrt(var_A_UB)
      SD_I_CIL<-sqrt(var_I_LB)
      SD_I_CIU<-sqrt(var_I_UB)
      SD_G_CIL<-sqrt(var_G_LB)
      SD_G_CIU<-sqrt(var_G_UB)
      
      
      #####################################################################
      #####################################################################
      #####################UPPER AND LOWER CIS#############################
      #####################################################################
      
      ######SD_A
      #lower CI
      SD_A_CIL
      #upper CI
      SD_A_CIU
      
      #SD_I
      #lower CI
      SD_I_CIL
      #upper CI
      SD_I_CIU
      
      #SD_G
      #lower CI
      SD_G_CIL
      #upper CI
      SD_G_CIU
      
      
      yvals <- switch(input$var, 
                      "Number of participants" = rep(res_SD_G[1], length(loop)),
                      "Number of observations" = rep(res_SD_G[1], length(loop)),
                      "Number of assessments" = rep(res_SD_G[1], length(loop))
      )
      
      int <- switch(input$var, 
                    "Number of participants" =res_SD_G,
                    "Number of observations" = res_SD_G,
                    "Number of assessments" = res_SD_G
      )
      
      slo <- switch(input$var, 
                    "Number of participants" = 0,
                    "Number of observations" = 0,
                    "Number of assessments" = 0
      )
      
      a<-which(is.na(SD_I_CIL)==FALSE)
      b<-which(is.na(yvals)==FALSE)
      c<-which(is.na(SD_I_CIU)==FALSE)
      a1<-which(is.infinite(SD_I_CIL)==FALSE)
      a2<-which(is.infinite(SD_I_CIU)==FALSE)
      d<-Reduce(intersect, list(a,b,c, a1, a2))
      
      plot(loop1[d], yvals[d], lty=3, col="cadetblue", ylab="Between-individual SD", xlab=xlab, ylim=c(min(SD_G_CIL[d]), max(SD_G_CIU[d])))
      abline(int, slo)
      lines(loop1[d], SD_G_CIU[d], lty=3, lwd=1,col="cadetblue4")
      lines(loop1[d], SD_G_CIL[d], lty=3, lwd=1,col="cadetblue4")
    })
    
    
  output$table1 <- renderTable({
    ####################################################################
    ####################################################################
    ###############################INPUTS###############################
    ####################################################################
    #Inputs
    
    
  n1 <-as.numeric(input$ln1)
  
  n2<-as.numeric(input$ln2)
    
  n3<-as.numeric(input$ln3)
    
  res_SD_A<-as.numeric(input$lsda)
    
  res_SD_I <-as.numeric(input$lsdi)
    
  res_SD_G <-as.numeric(input$lsdg)
    
    
  alpha<-as.numeric(input$alpha)
    
    
    
    #####################################################################
    #####################################################################
    #####################CONFIDIENCE INTERVALS ##########################
    #####################################################################
    
    #degrees of freedom
    
  G<-n1-1
  I<-(n2-1)*n1
  A<-(n3-1)*n1*n2
  T<-n1*n2*n3-1
    
    #S
    
  S_G<-sqrt((res_SD_A^2)+(n3*(res_SD_I^2))+(n2*n3*(res_SD_G^2)))
  S_I<-sqrt(res_SD_A^2+(n3*res_SD_I^2))
  S_A<-sqrt(res_SD_A^2)
    
    
    #alpha
    
   alpha2<-alpha/200
    
    #G
   G_G<-1-(1/qf(alpha2, G, Inf, lower.tail=FALSE))
   G_I<-1-(1/qf(alpha2, I, Inf, lower.tail=FALSE))
   G_A<-1-(1/qf(alpha2, A, Inf, lower.tail=FALSE))
    
    #H
   H_G<-(1/qf(1-alpha2, G, Inf, lower.tail=FALSE))-1
   H_I<-(1/qf(1-alpha2, I, Inf, lower.tail=FALSE))-1
   H_A<-(1/qf(1-alpha2, A, Inf, lower.tail=FALSE))-1
    
    #G
   G_GI<-(((qf(alpha2, G, I, lower.tail=FALSE)-1)^2)- (G_G^2*qf(alpha2, G, I, lower.tail=FALSE)^2)-H_I^2)/ qf(alpha2, G, I, lower.tail=FALSE)
   G_IA<-(((qf(alpha2, I, A, lower.tail=FALSE)-1)^2)- (G_I^2*qf(alpha2, I, A, lower.tail=FALSE)^2)-H_A^2)/ qf(alpha2, I, A, lower.tail=FALSE)
    #  
    #H
   H_GI<-(((1-qf(1-alpha2, G, I, lower.tail=FALSE))^2)- (H_G^2*qf(1-alpha2, G, I, lower.tail=FALSE)^2)-G_I^2)/ qf(1-alpha2, G, I, lower.tail=FALSE)
   H_IA<-(((1-qf(1-alpha2, I, A, lower.tail=FALSE))^2)- (H_I^2*qf(1-alpha2, I, A, lower.tail=FALSE)^2)-G_A^2)/ qf(1-alpha2, I, A, lower.tail=FALSE)
   #  
    #V
   V_GL<-G_G^2*S_G^4+H_I^2*S_I^4+G_GI*S_G^2*S_I^2
   V_GU<-H_G^2*S_G^4+G_I^2*S_I^4+H_GI*S_G^2*S_I^2
   V_IL<-G_I^2*S_I^4+H_A^2*S_A^4+G_IA*S_I^2*S_A^2
   V_IU<-H_I^2*S_I^4+G_A^2*S_A^4+H_IA*S_I^2*S_A^2
    
   var_A_LB<-S_A^2/qf(alpha2, A, Inf, lower.tail=FALSE)
   var_A_UB<-S_A^2/qf(1-alpha2, A, Inf, lower.tail=FALSE)
   var_I_LB<-(S_I^2-S_A^2-sqrt(V_IL))/n3
   var_I_UB<-(S_I^2-S_A^2+sqrt(V_IU))/n3
   var_G_LB<-(S_G^2-S_I^2-sqrt(V_GL))/(n2*n3)
   var_G_UB<-(S_G^2-S_I^2+sqrt(V_GU))/(n2*n3)
    
    
   SD_A_CIL<-sqrt(var_A_LB)
   SD_A_CIU<-sqrt(var_A_UB)
   SD_I_CIL<-sqrt(var_I_LB)
   SD_I_CIU<-sqrt(var_I_UB)
   SD_G_CIL<-sqrt(var_G_LB)
   SD_G_CIU<-sqrt(var_G_UB)
    
    
    #####################################################################
    #####################################################################
    #####################UPPER AND LOWER CIS#############################
    #####################################################################
    
    ######SD_A
    #lower CI
   SD_A_CIL
    #upper CI
   SD_A_CIU
    
    #SD_I
    #lower CI
   SD_I_CIL
    #upper CI
   SD_I_CIU
    
    #SD_G
    #lower CI
   SD_G_CIL
    #upper CI
   SD_G_CIU
    
   res_c<-c(res_SD_A, SD_A_CIL, SD_A_CIU, res_SD_I, SD_I_CIL, SD_I_CIU, res_SD_G, SD_G_CIL, SD_G_CIU)
    #  
    
   res_tab<-matrix(0, 1, 9)
   res_tab[1,]<-res_c
   colnames(res_tab)<-c("SDa", "CI LB", "CI UB", "SDi", "CI LB", "CI UB", "SDg", "CI LB", "CI UB")
    
      res_tab
    
 })
  
  output$table2 <- renderTable({
    ####################################################################
    ####################################################################
    ###############################INPUTS###############################
    ####################################################################
    #Inputs
    
    
    mean<-as.numeric(input$lmean)
    
    n1 <-as.numeric(input$ln1)
    
    n2 <-as.numeric(input$ln2)
    
    n3 <-as.numeric(input$ln3)
    
    res_SD_A <-as.numeric(input$lsa*mean/100)
    
    res_SD_I <-as.numeric(input$lsi*mean/100)
    
    res_SD_G <-as.numeric(input$lsg*mean/100)
    
    alpha<-as.numeric(input$alpha)
    
    
    #####################################################################
    #####################################################################
    #####################CONFIDIENCE INTERVALS ##########################
    #####################################################################
    
    #degrees of freedom
    
    G<-n1-1
    I<-(n2-1)*n1
    A<-(n3-1)*n1*n2
    T<-n1*n2*n3-1
    
    #S
    
    S_G<-sqrt((res_SD_A^2)+(n3*(res_SD_I^2))+(n2*n3*(res_SD_G^2)))
    S_I<-sqrt(res_SD_A^2+(n3*res_SD_I^2))
    S_A<-sqrt(res_SD_A^2)
    
    
    #alpha
    
    alpha2<-alpha/200
    
    #G
    G_G<-1-(1/qf(alpha2, G, Inf, lower.tail=FALSE))
    G_I<-1-(1/qf(alpha2, I, Inf, lower.tail=FALSE))
    G_A<-1-(1/qf(alpha2, A, Inf, lower.tail=FALSE))
    
    #H
    H_G<-(1/qf(1-alpha2, G, Inf, lower.tail=FALSE))-1
    H_I<-(1/qf(1-alpha2, I, Inf, lower.tail=FALSE))-1
    H_A<-(1/qf(1-alpha2, A, Inf, lower.tail=FALSE))-1
    
    #G
    G_GI<-(((qf(alpha2, G, I, lower.tail=FALSE)-1)^2)- (G_G^2*qf(alpha2, G, I, lower.tail=FALSE)^2)-H_I^2)/ qf(alpha2, G, I, lower.tail=FALSE)
    G_IA<-(((qf(alpha2, I, A, lower.tail=FALSE)-1)^2)- (G_I^2*qf(alpha2, I, A, lower.tail=FALSE)^2)-H_A^2)/ qf(alpha2, I, A, lower.tail=FALSE)
    #  
    #H
    H_GI<-(((1-qf(1-alpha2, G, I, lower.tail=FALSE))^2)- (H_G^2*qf(1-alpha2, G, I, lower.tail=FALSE)^2)-G_I^2)/ qf(1-alpha2, G, I, lower.tail=FALSE)
    H_IA<-(((1-qf(1-alpha2, I, A, lower.tail=FALSE))^2)- (H_I^2*qf(1-alpha2, I, A, lower.tail=FALSE)^2)-G_A^2)/ qf(1-alpha2, I, A, lower.tail=FALSE)
    #  
    #V
    V_GL<-G_G^2*S_G^4+H_I^2*S_I^4+G_GI*S_G^2*S_I^2
    V_GU<-H_G^2*S_G^4+G_I^2*S_I^4+H_GI*S_G^2*S_I^2
    V_IL<-G_I^2*S_I^4+H_A^2*S_A^4+G_IA*S_I^2*S_A^2
    V_IU<-H_I^2*S_I^4+G_A^2*S_A^4+H_IA*S_I^2*S_A^2
    
    var_A_LB<-S_A^2/qf(alpha2, A, Inf, lower.tail=FALSE)
    var_A_UB<-S_A^2/qf(1-alpha2, A, Inf, lower.tail=FALSE)
    var_I_LB<-(S_I^2-S_A^2-sqrt(V_IL))/n3
    var_I_UB<-(S_I^2-S_A^2+sqrt(V_IU))/n3
    var_G_LB<-(S_G^2-S_I^2-sqrt(V_GL))/(n2*n3)
    var_G_UB<-(S_G^2-S_I^2+sqrt(V_GU))/(n2*n3)
    
    
    SD_A_CIL<-sqrt(var_A_LB)
    SD_A_CIU<-sqrt(var_A_UB)
    SD_I_CIL<-sqrt(var_I_LB)
    SD_I_CIU<-sqrt(var_I_UB)
    SD_G_CIL<-sqrt(var_G_LB)
    SD_G_CIU<-sqrt(var_G_UB)
    
    
    #####################################################################
    #####################################################################
    #####################UPPER AND LOWER CIS#############################
    #####################################################################
    
    ######SD_A
    #lower CI
    SD_A_CIL
    #upper CI
    SD_A_CIU
    
    #SD_I
    #lower CI
    SD_I_CIL
    #upper CI
    SD_I_CIU
    
    #SD_G
    #lower CI
    SD_G_CIL
    #upper CI
    SD_G_CIU
    
    res_c<-c(res_SD_A, SD_A_CIL, SD_A_CIU, res_SD_I, SD_I_CIL, SD_I_CIU, res_SD_G, SD_G_CIL, SD_G_CIU)
    #  
    
    res_tab<-matrix(0, 1, 9)
    res_tab[1,]<-res_c
    colnames(res_tab)<-c("SDa", "CI LB", "CI UB", "SDi", "CI LB", "CI UB", "SDg", "CI LB", "CI UB")
    
    res_tab
    
  })

  
  output$table3 <- renderTable({
    ####################################################################
    ####################################################################
    ###############################INPUTS###############################
    ####################################################################
    #Inputs
    mean<-as.numeric(input$lmean)
    
    n1 <-as.numeric(input$ln1)
    
    n2 <-as.numeric(input$ln2)
    
    n3 <-as.numeric(input$ln3)
    
    res_SD_A <-as.numeric(sqrt(log(1+(input$lsa/100)^2)))
    
    res_SD_I <-as.numeric(sqrt(log(1+(input$lsi/100)^2)))
    
    res_SD_G <-as.numeric(sqrt(log(1+(input$lsg/100)^2)))
    

    alpha<-as.numeric(input$alpha)
    
    
    #####################################################################
    #####################################################################
    #####################CONFIDIENCE INTERVALS ##########################
    #####################################################################
    
    #degrees of freedom
    
    G<-n1-1
    I<-(n2-1)*n1
    A<-(n3-1)*n1*n2
    T<-n1*n2*n3-1
    
    #S
    
    S_G<-sqrt((res_SD_A^2)+(n3*(res_SD_I^2))+(n2*n3*(res_SD_G^2)))
    S_I<-sqrt(res_SD_A^2+(n3*res_SD_I^2))
    S_A<-sqrt(res_SD_A^2)
    
    
    #alpha
    
    alpha2<-alpha/200
    
    #G
    G_G<-1-(1/qf(alpha2, G, Inf, lower.tail=FALSE))
    G_I<-1-(1/qf(alpha2, I, Inf, lower.tail=FALSE))
    G_A<-1-(1/qf(alpha2, A, Inf, lower.tail=FALSE))
    
    #H
    H_G<-(1/qf(1-alpha2, G, Inf, lower.tail=FALSE))-1
    H_I<-(1/qf(1-alpha2, I, Inf, lower.tail=FALSE))-1
    H_A<-(1/qf(1-alpha2, A, Inf, lower.tail=FALSE))-1
    
    #G
    G_GI<-(((qf(alpha2, G, I, lower.tail=FALSE)-1)^2)- (G_G^2*qf(alpha2, G, I, lower.tail=FALSE)^2)-H_I^2)/ qf(alpha2, G, I, lower.tail=FALSE)
    G_IA<-(((qf(alpha2, I, A, lower.tail=FALSE)-1)^2)- (G_I^2*qf(alpha2, I, A, lower.tail=FALSE)^2)-H_A^2)/ qf(alpha2, I, A, lower.tail=FALSE)
    #  
    #H
    H_GI<-(((1-qf(1-alpha2, G, I, lower.tail=FALSE))^2)- (H_G^2*qf(1-alpha2, G, I, lower.tail=FALSE)^2)-G_I^2)/ qf(1-alpha2, G, I, lower.tail=FALSE)
    H_IA<-(((1-qf(1-alpha2, I, A, lower.tail=FALSE))^2)- (H_I^2*qf(1-alpha2, I, A, lower.tail=FALSE)^2)-G_A^2)/ qf(1-alpha2, I, A, lower.tail=FALSE)
    #  
    #V
    V_GL<-G_G^2*S_G^4+H_I^2*S_I^4+G_GI*S_G^2*S_I^2
    V_GU<-H_G^2*S_G^4+G_I^2*S_I^4+H_GI*S_G^2*S_I^2
    V_IL<-G_I^2*S_I^4+H_A^2*S_A^4+G_IA*S_I^2*S_A^2
    V_IU<-H_I^2*S_I^4+G_A^2*S_A^4+H_IA*S_I^2*S_A^2
    
    var_A_LB<-S_A^2/qf(alpha2, A, Inf, lower.tail=FALSE)
    var_A_UB<-S_A^2/qf(1-alpha2, A, Inf, lower.tail=FALSE)
    var_I_LB<-(S_I^2-S_A^2-sqrt(V_IL))/n3
    var_I_UB<-(S_I^2-S_A^2+sqrt(V_IU))/n3
    var_G_LB<-(S_G^2-S_I^2-sqrt(V_GL))/(n2*n3)
    var_G_UB<-(S_G^2-S_I^2+sqrt(V_GU))/(n2*n3)
    
    
    SD_A_CIL<-sqrt(var_A_LB)
    SD_A_CIU<-sqrt(var_A_UB)
    SD_I_CIL<-sqrt(var_I_LB)
    SD_I_CIU<-sqrt(var_I_UB)
    SD_G_CIL<-sqrt(var_G_LB)
    SD_G_CIU<-sqrt(var_G_UB)
    
    
    #####################################################################
    #####################################################################
    #####################UPPER AND LOWER CIS#############################
    #####################################################################
    
    ######SD_A
    #lower CI
    SD_A_CIL
    #upper CI
    SD_A_CIU
    
    #SD_I
    #lower CI
    SD_I_CIL
    #upper CI
    SD_I_CIU
    
    #SD_G
    #lower CI
    SD_G_CIL
    #upper CI
    SD_G_CIU
    
    res_c<-c(res_SD_A, SD_A_CIL, SD_A_CIU, res_SD_I, SD_I_CIL, SD_I_CIU, res_SD_G, SD_G_CIL, SD_G_CIU)
    #  
    
    res_tab<-matrix(0, 1, 9)
    res_tab[1,]<-res_c
    colnames(res_tab)<-c("SDa", "CI LB", "CI UB", "SDi", "CI LB", "CI UB", "SDg", "CI LB", "CI UB")
    
    res_tab
    
  })
  
  output$table4 <- renderTable({
    ####################################################################
    ####################################################################
    ###############################INPUTS###############################
    ####################################################################
    #Inputs
    mean<-as.numeric(input$lmean)
    
    n1 <-as.numeric(input$ln1)
    
    n2 <-as.numeric(input$ln2)
    
    n3 <-as.numeric(input$ln3)
    
    res_SD_A <-as.numeric(sqrt(log(1+(input$lsa/100)^2)))
    
    res_SD_I <-as.numeric(sqrt(log(1+(input$lsi/100)^2)))
    
    res_SD_G <-as.numeric(sqrt(log(1+(input$lsg/100)^2)))
    
    
    alpha<-as.numeric(input$alpha)
    

    #####################################################################
    #####################################################################
    #####################CONFIDIENCE INTERVALS ##########################
    #####################################################################
    
    #degrees of freedom
    
    G<-n1-1
    I<-(n2-1)*n1
    A<-(n3-1)*n1*n2
    T<-n1*n2*n3-1
    
    #S
    
    S_G<-sqrt((res_SD_A^2)+(n3*(res_SD_I^2))+(n2*n3*(res_SD_G^2)))
    S_I<-sqrt(res_SD_A^2+(n3*res_SD_I^2))
    S_A<-sqrt(res_SD_A^2)
    
    
    #alpha
    
    alpha2<-alpha/200
    
    #G
    G_G<-1-(1/qf(alpha2, G, Inf, lower.tail=FALSE))
    G_I<-1-(1/qf(alpha2, I, Inf, lower.tail=FALSE))
    G_A<-1-(1/qf(alpha2, A, Inf, lower.tail=FALSE))
    
    #H
    H_G<-(1/qf(1-alpha2, G, Inf, lower.tail=FALSE))-1
    H_I<-(1/qf(1-alpha2, I, Inf, lower.tail=FALSE))-1
    H_A<-(1/qf(1-alpha2, A, Inf, lower.tail=FALSE))-1
    
    #G
    G_GI<-(((qf(alpha2, G, I, lower.tail=FALSE)-1)^2)- (G_G^2*qf(alpha2, G, I, lower.tail=FALSE)^2)-H_I^2)/ qf(alpha2, G, I, lower.tail=FALSE)
    G_IA<-(((qf(alpha2, I, A, lower.tail=FALSE)-1)^2)- (G_I^2*qf(alpha2, I, A, lower.tail=FALSE)^2)-H_A^2)/ qf(alpha2, I, A, lower.tail=FALSE)
    #  
    #H
    H_GI<-(((1-qf(1-alpha2, G, I, lower.tail=FALSE))^2)- (H_G^2*qf(1-alpha2, G, I, lower.tail=FALSE)^2)-G_I^2)/ qf(1-alpha2, G, I, lower.tail=FALSE)
    H_IA<-(((1-qf(1-alpha2, I, A, lower.tail=FALSE))^2)- (H_I^2*qf(1-alpha2, I, A, lower.tail=FALSE)^2)-G_A^2)/ qf(1-alpha2, I, A, lower.tail=FALSE)
    #  
    #V
    V_GL<-G_G^2*S_G^4+H_I^2*S_I^4+G_GI*S_G^2*S_I^2
    V_GU<-H_G^2*S_G^4+G_I^2*S_I^4+H_GI*S_G^2*S_I^2
    V_IL<-G_I^2*S_I^4+H_A^2*S_A^4+G_IA*S_I^2*S_A^2
    V_IU<-H_I^2*S_I^4+G_A^2*S_A^4+H_IA*S_I^2*S_A^2
    
    var_A_LB<-S_A^2/qf(alpha2, A, Inf, lower.tail=FALSE)
    var_A_UB<-S_A^2/qf(1-alpha2, A, Inf, lower.tail=FALSE)
    var_I_LB<-(S_I^2-S_A^2-sqrt(V_IL))/n3
    var_I_UB<-(S_I^2-S_A^2+sqrt(V_IU))/n3
    var_G_LB<-(S_G^2-S_I^2-sqrt(V_GL))/(n2*n3)
    var_G_UB<-(S_G^2-S_I^2+sqrt(V_GU))/(n2*n3)
    
    
    SD_A_CIL<-sqrt(var_A_LB)
    SD_A_CIU<-sqrt(var_A_UB)
    SD_I_CIL<-sqrt(var_I_LB)
    SD_I_CIU<-sqrt(var_I_UB)
    SD_G_CIL<-sqrt(var_G_LB)
    SD_G_CIU<-sqrt(var_G_UB)
    
    
    #####################################################################
    #####################################################################
    #####################UPPER AND LOWER CIS#############################
    #####################################################################
    
    ######SD_A
    #lower CI
    SD_A_CIL
    
    #upper CI
    SD_A_CIU
    
    #SD_I
    #lower CI
    SD_I_CIL
    #upper CI
    SD_I_CIU
    
    #SD_G
    #lower CI
    SD_G_CIL
    #upper CI
    SD_G_CIU
    
    res_cv<-c(sqrt(exp(res_SD_A^2)-1)*100, sqrt(exp(SD_A_CIL^2)-1)*100, sqrt(exp(SD_A_CIU^2)-1)*100, sqrt(exp(res_SD_I^2)-1)*100, sqrt(exp(SD_I_CIL^2)-1)*100, sqrt(exp(SD_I_CIU^2)-1)*100, sqrt(exp(res_SD_G^2)-1)*100, sqrt(exp(SD_G_CIL^2)-1)*100, sqrt(exp(SD_G_CIU^2)-1)*100)
        #  
    
    res_tab<-matrix(0, 1, 9)
    res_tab[1,]<-res_cv
    colnames(res_tab)<-c("CVa %", "CI LB", "CI UB", "CVi %", "CI LB", "CI UB", "CVg %", "CI LB", "CI UB")
    
    res_tab
    
  })

  
  

  })
    