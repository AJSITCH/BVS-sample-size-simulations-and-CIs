
library(shiny)
library("nlme")


shinyServer(
  function(input, output) {


        output$text1 <- renderText({ 
          paste("You have selected data type")
        })

        output$table1 <- renderTable({ 
        
        alpha<-as.numeric(input$alpha)
        
        ##Sample size#####################
        n1<-as.numeric(input$n1)
        n2<-as.numeric(input$n2)
        n3<-as.numeric(input$n3)
        
        ##Mean############################
        mean<-as.numeric(input$mean1)
        
        ###SDs############################
        SD_G <-switch(input$choice2, 
                    "SD" = as.numeric(input$sdg),
                    "CV" = (as.numeric(input$cvg)/100)*input$mean1)
        SD_I <-switch(input$choice2, 
                      "SD" = as.numeric(input$sdi),
                      "CV" = (as.numeric(input$cvi)/100)*input$mean1)
                      
        SD_A <-switch(input$choice2, 
                      "SD" = as.numeric(input$sda),
                      "CV" = (as.numeric(input$cva)/100)*input$mean1)
                      
        

        ##################################
        
        #####Repeated simulations#########
        sims<-as.numeric(input$sims)
        ##################################
        
        
        #####Looping for number of repeated simulations
        seed<-as.numeric(input$seed)
        set.seed(seed)
        for (p in 1:sims)
        {
          
          
          ################################################
          ################################################
          #########DATA SIMULATION########################
          ################################################
          ################################################
          
          
          ################################################
          #Generating a mean value for each participant###
          ################################################
          participant_vals<-matrix(0,n1,2)
          colnames(participant_vals)<-c("participant", "participant_mean")
          participant_vals[,1]<-c(1:n1)
          participant_vals[,2]<-rnorm(n1, mean, SD_G)
          
          ################################################
          #Generating observations for each individual####
          ################################################
          observation_vals<-matrix(0, n1*n2, 3)
          colnames(observation_vals)<-c("participant", "observation_point", "observation_mean")
          observation_vals[,1]<-rep(1:n1, each=n2)
          observation_vals[,2]<-rep(1:n2, n1)
          
          for (i in 1:n1)
          {
            observation_vals[((i-1)*n2+1):(i*n2),3]<-rnorm(n2, participant_vals[i,2], SD_I)
          }
          
          ################################################
          #Generating assessments for each observation####
          ################################################
          assessment_vals<-matrix(0, n1*n2*n3, 4)
          colnames(assessment_vals)<-c("participant", "observation_point", "assessment", "value")
          assessment_vals[,1]<-rep(1:n1, each=n2*n3)
          assessment_vals[,2]<-rep(rep(1:n2, each=n3),n1)
          assessment_vals[,3]<-rep(1:n3, n1*n2)
          
          for (i in 1:(n1*n2))
          {
            assessment_vals[((i-1)*n3+1):(i*n3),4]<-rnorm(n3, observation_vals[i,3], SD_A)
          }
          
          ##########################
          #converting data##########
          ##########################
          data<-as.data.frame(assessment_vals)
          
          ###############################################
          ###############################################
          ###modelling- data not transformed#############
          ###############################################
          ###############################################
          m1<- lme(value~1,data, random=~1|participant/observation_point)
        
          #####################################
          ###obtaining estimates from models###
          #####################################
          
          ##############
          #SDs and Vars#
          ##############
          model_sds<-as.numeric(VarCorr(m1)[,"StdDev"])
          
          res_V_A<-model_sds[5]^2
          res_V_I<-model_sds[4]^2
          res_V_G<-model_sds[2]^2
          res_V_T<-res_V_G+res_V_I+res_V_A
          
          res_SD_A<-model_sds[5]
          res_SD_I<-model_sds[4]
          res_SD_G<-model_sds[2]
          res_SD_T<-sqrt(res_V_T)
          
          #####CIs#####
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
          alpha2<-0.025
          
          #G
          G_G<-1-(1/qf(alpha2, G, Inf, lower.tail=FALSE))
          G_I<-1-(1/qf(alpha2, I, Inf, lower.tail=FALSE))
          G_A<-1-(1/qf(alpha2, A, Inf, lower.tail=FALSE))
          
          #H
          H_G<-(1/qf(1-alpha2, G, Inf, lower.tail=FALSE))-1
          H_I<-(1/qf(1-alpha2, I, Inf, lower.tail=FALSE))-1
          H_A<-(1/qf(1-alpha2, A, Inf, lower.tail=FALSE))-1
          
          
          #G
          G_GI<-(((qf(alpha2, G, I, lower.tail=FALSE)-1)^2)-(G_G^2*qf(alpha2, G, I, lower.tail=FALSE)^2)-H_I^2)/qf(alpha2, G, I, lower.tail=FALSE)
          G_IA<-(((qf(alpha2, I, A, lower.tail=FALSE)-1)^2)-(G_I^2*qf(alpha2, I, A, lower.tail=FALSE)^2)-H_A^2)/qf(alpha2, I, A, lower.tail=FALSE)
          
          
          #H
          H_GI<-(((1-qf(1-alpha2, G, I, lower.tail=FALSE))^2)-(H_G^2*qf(1-alpha2, G, I, lower.tail=FALSE)^2)-G_I^2)/qf(1-alpha2, G, I, lower.tail=FALSE)
          H_IA<-(((1-qf(1-alpha2, I, A, lower.tail=FALSE))^2)-(H_I^2*qf(1-alpha2, I, A, lower.tail=FALSE)^2)-G_A^2)/qf(1-alpha2, I, A, lower.tail=FALSE)
          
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
          
          #####
          #CVs#
          #####
          res_CV_A<-res_SD_A/mean(data[,4])
          res_CV_I<-res_SD_I/mean(data[,4])
          res_CV_TE<-sqrt(res_CV_A^2+res_CV_I^2)
          res_CV_G<-res_SD_G/mean(data[,4])
          res_CV_T<-res_SD_T/mean(data[,4])
          
          ####
          #II#
          ####
          res_II<-res_CV_TE/res_CV_G
          
          #####
          #RCV#
          #####
          res_RCV<-sqrt(2)*1.96*sqrt((res_CV_I)^2+(res_CV_A)^2)
          
          #####
          #ICC#
          #####
          res_ICC_A<-res_V_A/res_V_T
          res_ICC_I<-res_V_I/res_V_T
          res_ICC_G<-res_V_G/res_V_T
          
          ######
          #mean#
          ######
          mean_value<-mean(data[,4])
          
          
          ##################################################
          ##################################################
          #####SIMULATION STATISTICS########################
          ##################################################
          ##################################################
          res_SD<-cbind(res_SD_A, SD_A_CIL, SD_A_CIU, res_SD_I, SD_I_CIL, SD_I_CIU, res_SD_G, SD_G_CIL, SD_G_CIU)
          res<-cbind(res_SD_A, res_SD_I, res_SD_G, res_SD_T, res_CV_A, res_CV_I, res_CV_TE, res_CV_G, res_CV_T, res_II,  res_RCV, res_ICC_A, res_ICC_I, res_ICC_G, mean_value)
          
          ##################################################
          ##################################################
          ######EXPORTING FOR EACH SIMULATION###############
          ##################################################
          ##################################################
          
          if (p==1)
          {
            data_sd_t1p<-matrix(0, sims, length(res_SD))
            data_sd_t1p[p,]<-res_SD
            
            data_sd_t2p<-matrix(0, sims, length(res))
            data_sd_t2p[p,]<-res
            
          } else
            {
            data_sd_t1p[p,]<-res_SD
            data_sd_t2p[p,]<-res
            
          }
          
          
          ####################################################
          ####################################################
          #######SUMMARISING SIMULATIONS######################
          ####################################################
          ####################################################
          
          #############################
          #only after all simulations##
          #############################
          if (p==sims)
          {
            
            #################
            ###read in data##
            #################
            res_SD<-data_sd_t1p
            
            res<-data_sd_t2p
            
            
            ###########################
            ####PERFORMANCE MEASURES###
            ###########################
            
            #mean
            mean_SDA<-mean(res_SD[,1])
            mean_SDI<-mean(res_SD[,4])
            mean_SDG<-mean(res_SD[,7])
            
            #bias
            bias_SDA<-mean_SDA-SD_A
            bias_SDI<-mean_SDI-SD_I
            bias_SDG<-mean_SDG-SD_G
            
            #percentage bias
            pbias_SDA<-(bias_SDA/SD_A)*100
            pbias_SDI<-(bias_SDI/SD_I)*100
            pbias_SDG<-(bias_SDG/SD_G)*100
            
            #se
            se_mean_SDA<-sd(res_SD[,1])
            se_mean_SDI<-sd(res_SD[,4])
            se_mean_SDG<-sd(res_SD[,7])
            
            #standardised bias
            std_bias_SDA<-(bias_SDA/se_mean_SDA)*100
            std_bias_SDI<-(bias_SDI/se_mean_SDI)*100
            std_bias_SDG<-(bias_SDG/se_mean_SDG)*100
            
            #mean squared error
            MSE_SDA<-bias_SDA^2+se_mean_SDA^2
            MSE_SDI<-bias_SDI^2+se_mean_SDI^2
            MSE_SDG<-bias_SDG^2+se_mean_SDG^2
            
            #coverage and CI width
            est_CI_SDA<-rep(0, length(res_SD[,1]))
            est_CI_SDI<-rep(0, length(res_SD[,4]))
            est_CI_SDG<-rep(0, length(res_SD[,7]))
            
            for(i in 1:length(res_SD[,1]))
            {
              est_CI_SDA[i]<-ifelse(SD_A>=res_SD[i,2]&SD_A<=res_SD[i,3], 1, 0)
              est_CI_SDA[i]<-ifelse(is.na(res_SD[i,2]), NA, est_CI_SDA[i])
              est_CI_SDA[i]<-ifelse(is.na(res_SD[i,3]), NA, est_CI_SDA[i])
              
              est_CI_SDI[i]<-ifelse(SD_I>=res_SD[i,5]&SD_I<=res_SD[i,6], 1, 0)
              est_CI_SDI[i]<-ifelse(is.na(res_SD[i,5]), NA, est_CI_SDI[i])
              est_CI_SDI[i]<-ifelse(is.na(res_SD[i,6]), NA, est_CI_SDI[i])
              
              est_CI_SDG[i]<-ifelse(SD_G>=res_SD[i,8]&SD_G<=res_SD[i,9], 1, 0)
              est_CI_SDG[i]<-ifelse(is.na(res_SD[i,8]), NA, est_CI_SDG[i])
              est_CI_SDG[i]<-ifelse(is.na(res_SD[i,9]), NA, est_CI_SDG[i])
            }
            
            cov_SDA<-sum(est_CI_SDA, na.rm=TRUE)/length(which(is.na(est_CI_SDA)==FALSE))
            cov_SDI<-sum(est_CI_SDI, na.rm=TRUE)/length(which(is.na(est_CI_SDI)==FALSE))
            cov_SDG<-sum(est_CI_SDG, na.rm=TRUE)/length(which(is.na(est_CI_SDG)==FALSE))
            
            diff1<-res_SD[,3]-res_SD[,2]
            diff2<-res_SD[,6]-res_SD[,5]
            diff3<-res_SD[,9]-res_SD[,8]
            
            meanCI_width_SDA<-mean(diff1, na.rm=TRUE)
            meanCI_width_SDI<-mean(diff2, na.rm=TRUE)
            meanCI_width_SDG<-mean(diff3, na.rm=TRUE)
            
            n_noCI_SDA=length(which(is.na(est_CI_SDA)))
            n_noCI_SDI=length(which(is.na(est_CI_SDI)))
            n_noCI_SDG=length(which(is.na(est_CI_SDG)))
            
            
            ######################
            ###calculating means##
            ######################
            
            
            ######################################################
            #defining matrix, calculating means, median and range#
            ######################################################
            res_ranges<-matrix(0, 1, length(res[1,])*8) 
            for (i in 1: length(res[1,]))
            {
              res_ranges[(i*8)-7]<-mean(res[,i])
              res_ranges[(i*8)-6]<-median(res[,i])
              res_ranges[(i*8)-5]<-quantile(res[,i], 0.25)
              res_ranges[(i*8)-4]<-quantile(res[,i], 0.75)
              res_ranges[(i*8)-3]<-quantile(res[,i], 0.025)
              res_ranges[(i*8)-2]<-quantile(res[,i], 0.975)
              res_ranges[(i*8)-1]<-min(res[,i])
              res_ranges[(i*8)]<-max(res[,i])
            }
            
            col1<-c( "SD_A_mean", "SD_I_mean", "SD_G_mean", "SD_T_mean",  "CV_A_mean", "CV_I_mean", "CV_TE_mean", "CV_G_mean", "CV_T_mean", "II_mean", "RCV_mean", "ICC_A_mean", "ICC_I_mean", "ICC_G_mean", "mean_val_mean")
            
            nam1<-rep(0, length(res[1,])*8) 
            for (i in 1: length(res[1,]))
            {
              nam1[(i*8)-7]<-col1[i]
              nam1[(i*8)-6]<-c("median")
              nam1[(i*8)-5]<-c("Q1")
              nam1[(i*8)-4]<-c("Q3")
              nam1[(i*8)-3]<-c("025")
              nam1[(i*8)-2]<-c("975")
              nam1[(i*8)-1]<-c("min")
              nam1[(i*8)]<-c("max")
            }
            
            
            performance_measures1<-c(bias_SDA, bias_SDI, bias_SDG)
            performance_measures2<-c(pbias_SDA, pbias_SDI, pbias_SDG)
            performance_measures3<-c(std_bias_SDA, std_bias_SDI, std_bias_SDG)
            performance_measures4<-c(MSE_SDA, MSE_SDI, MSE_SDG)
            performance_measures5<-c(cov_SDA, cov_SDI, cov_SDG)
            performance_measures6<-c(meanCI_width_SDA, meanCI_width_SDI, meanCI_width_SDG)
            performance_measures7<-c(n_noCI_SDA, n_noCI_SDI, n_noCI_SDG)
            
            performance_measures<-rbind(round(performance_measures1, digits=6), round(performance_measures2, digits=3), round(performance_measures3, digits=3), round(performance_measures4, digits=6), round(performance_measures5, digits=3), round(performance_measures6, digits=3), performance_measures7)
            performance_measures<-matrix(performance_measures, 7, length(performance_measures1))
        
            
            vals_exp<-c(n1, n2, n3, SD_A, SD_I, SD_G, res_ranges)
            vals_exp<-matrix(vals_exp, 1, length(vals_exp))
            
            
            #performance measures
           
            rnames<-c("Bias", "% bias", "std % bias", "MSE", "Coverage", "Mean CI width", "No CI calculated")
            
            performance_measures<-cbind(rnames, performance_measures)
            
            colnames(performance_measures)<-c(" ", "SDa", "SDi", "SDg")
            

          }
          
        }
        performance_measures
        })
        
        output$table2 <- renderTable({ 
          
          alpha<-as.numeric(input$alpha)
          
          ##Sample size#####################
          n1<-as.numeric(input$n1)
          n2<-as.numeric(input$n2)
          n3<-as.numeric(input$n3)
          
          ##Mean############################
          mean<-as.numeric(input$mean1)
          
          ###SDs############################
          SD_G <-switch(input$choice2, 
                        "SD" = as.numeric(input$sdg),
                        "CV" = (as.numeric(input$cvg)/100)*input$mean1)
          SD_I <-switch(input$choice2, 
                        "SD" = as.numeric(input$sdi),
                        "CV" = (as.numeric(input$cvi)/100)*input$mean1)
          SD_A <-switch(input$choice2, 
                        "SD" = as.numeric(input$sda),
                        "CV" = (as.numeric(input$cva)/100)*input$mean1)
          
          
          
          ##################################
          
          #####Repeated simulations#########
          sims<-as.numeric(input$sims)
          ##################################
          
          
          #####Looping for number of repeated simulations
          seed<-as.numeric(input$seed)
          set.seed(seed)
          for (p in 1:sims)
          {
            
            
            ################################################
            ################################################
            #########DATA SIMULATION########################
            ################################################
            ################################################
            
            
            ################################################
            #Generating a mean value for each participant###
            ################################################
            participant_vals<-matrix(0,n1,2)
            colnames(participant_vals)<-c("participant", "participant_mean")
            participant_vals[,1]<-c(1:n1)
            participant_vals[,2]<-rnorm(n1, mean, SD_G)
            
            ################################################
            #Generating observations for each individual####
            ################################################
            observation_vals<-matrix(0, n1*n2, 3)
            colnames(observation_vals)<-c("participant", "observation_point", "observation_mean")
            observation_vals[,1]<-rep(1:n1, each=n2)
            observation_vals[,2]<-rep(1:n2, n1)
            
            for (i in 1:n1)
            {
              observation_vals[((i-1)*n2+1):(i*n2),3]<-rnorm(n2, participant_vals[i,2], SD_I)
            }
            
            ################################################
            #Generating assessments for each observation####
            ################################################
            assessment_vals<-matrix(0, n1*n2*n3, 4)
            colnames(assessment_vals)<-c("participant", "observation_point", "assessment", "value")
            assessment_vals[,1]<-rep(1:n1, each=n2*n3)
            assessment_vals[,2]<-rep(rep(1:n2, each=n3),n1)
            assessment_vals[,3]<-rep(1:n3, n1*n2)
            
            for (i in 1:(n1*n2))
            {
              assessment_vals[((i-1)*n3+1):(i*n3),4]<-rnorm(n3, observation_vals[i,3], SD_A)
            }
            
            ##########################
            #converting data##########
            ##########################
            data<-as.data.frame(assessment_vals)
            
            ###############################################
            ###############################################
            ###modelling- data not transformed#############
            ###############################################
            ###############################################
            m1<- lme(value~1,data, random=~1|participant/observation_point)
            
            #####################################
            ###obtaining estimates from models###
            #####################################
            
            ##############
            #SDs and Vars#
            ##############
            model_sds<-as.numeric(VarCorr(m1)[,"StdDev"])
            
            res_V_A<-model_sds[5]^2
            res_V_I<-model_sds[4]^2
            res_V_G<-model_sds[2]^2
            res_V_T<-res_V_G+res_V_I+res_V_A
            
            res_SD_A<-model_sds[5]
            res_SD_I<-model_sds[4]
            res_SD_G<-model_sds[2]
            res_SD_T<-sqrt(res_V_T)
            
            #####CIs#####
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
            alpha2<-0.025
            
            #G
            G_G<-1-(1/qf(alpha2, G, Inf, lower.tail=FALSE))
            G_I<-1-(1/qf(alpha2, I, Inf, lower.tail=FALSE))
            G_A<-1-(1/qf(alpha2, A, Inf, lower.tail=FALSE))
            
            #H
            H_G<-(1/qf(1-alpha2, G, Inf, lower.tail=FALSE))-1
            H_I<-(1/qf(1-alpha2, I, Inf, lower.tail=FALSE))-1
            H_A<-(1/qf(1-alpha2, A, Inf, lower.tail=FALSE))-1
            
            
            #G
            G_GI<-(((qf(alpha2, G, I, lower.tail=FALSE)-1)^2)-(G_G^2*qf(alpha2, G, I, lower.tail=FALSE)^2)-H_I^2)/qf(alpha2, G, I, lower.tail=FALSE)
            G_IA<-(((qf(alpha2, I, A, lower.tail=FALSE)-1)^2)-(G_I^2*qf(alpha2, I, A, lower.tail=FALSE)^2)-H_A^2)/qf(alpha2, I, A, lower.tail=FALSE)
            
            
            #H
            H_GI<-(((1-qf(1-alpha2, G, I, lower.tail=FALSE))^2)-(H_G^2*qf(1-alpha2, G, I, lower.tail=FALSE)^2)-G_I^2)/qf(1-alpha2, G, I, lower.tail=FALSE)
            H_IA<-(((1-qf(1-alpha2, I, A, lower.tail=FALSE))^2)-(H_I^2*qf(1-alpha2, I, A, lower.tail=FALSE)^2)-G_A^2)/qf(1-alpha2, I, A, lower.tail=FALSE)
            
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
            
            #####
            #CVs#
            #####
            res_CV_A<-res_SD_A/mean(data[,4])
            res_CV_I<-res_SD_I/mean(data[,4])
            res_CV_TE<-sqrt(res_CV_A^2+res_CV_I^2)
            res_CV_G<-res_SD_G/mean(data[,4])
            res_CV_T<-res_SD_T/mean(data[,4])
            
            ####
            #II#
            ####
            res_II<-res_CV_TE/res_CV_G
            
            #####
            #RCV#
            #####
            res_RCV<-sqrt(2)*1.96*sqrt((res_CV_I)^2+(res_CV_A)^2)
            
            #####
            #ICC#
            #####
            res_ICC_A<-res_V_A/res_V_T
            res_ICC_I<-res_V_I/res_V_T
            res_ICC_G<-res_V_G/res_V_T
            
            ######
            #mean#
            ######
            mean_value<-mean(data[,4])
            
            
            ##################################################
            ##################################################
            #####SIMULATION STATISTICS########################
            ##################################################
            ##################################################
            res_SD<-cbind(res_SD_A, SD_A_CIL, SD_A_CIU, res_SD_I, SD_I_CIL, SD_I_CIU, res_SD_G, SD_G_CIL, SD_G_CIU)
            res<-cbind(res_SD_A, res_SD_I, res_SD_G, res_SD_T, res_CV_A, res_CV_I, res_CV_TE, res_CV_G, res_CV_T, res_II,  res_RCV, res_ICC_A, res_ICC_I, res_ICC_G, mean_value)
            
            ##################################################
            ##################################################
            ######EXPORTING FOR EACH SIMULATION###############
            ##################################################
            ##################################################
            
            if (p==1)
            {
              data_sd_t1p<-matrix(0, sims, length(res_SD))
              data_sd_t1p[p,]<-res_SD
              
              data_sd_t2p<-matrix(0, sims, length(res))
              data_sd_t2p[p,]<-res
              
            }else
              {
              data_sd_t1p[p,]<-res_SD
              data_sd_t2p[p,]<-res
              
            }
            
            
            ####################################################
            ####################################################
            #######SUMMARISING SIMULATIONS######################
            ####################################################
            ####################################################
            
            #############################
            #only after all simulations##
            #############################
            if (p==sims)
            {
              
              #################
              ###read in data##
              #################
              res_SD<-data_sd_t1p
              
              res<-data_sd_t2p
              
              
              ###########################
              ####PERFORMANCE MEASURES###
              ###########################
              
              #mean
              mean_SDA<-mean(res_SD[,1])
              mean_SDI<-mean(res_SD[,4])
              mean_SDG<-mean(res_SD[,7])
              
              #bias
              bias_SDA<-mean_SDA-SD_A
              bias_SDI<-mean_SDI-SD_I
              bias_SDG<-mean_SDG-SD_G
              
              #percentage bias
              pbias_SDA<-(bias_SDA/SD_A)*100
              pbias_SDI<-(bias_SDI/SD_I)*100
              pbias_SDG<-(bias_SDG/SD_G)*100
              
              #se
              se_mean_SDA<-sd(res_SD[,1])
              se_mean_SDI<-sd(res_SD[,4])
              se_mean_SDG<-sd(res_SD[,7])
              
              #standardised bias
              std_bias_SDA<-(bias_SDA/se_mean_SDA)*100
              std_bias_SDI<-(bias_SDI/se_mean_SDI)*100
              std_bias_SDG<-(bias_SDG/se_mean_SDG)*100
              
              #mean squared error
              MSE_SDA<-bias_SDA^2+se_mean_SDA^2
              MSE_SDI<-bias_SDI^2+se_mean_SDI^2
              MSE_SDG<-bias_SDG^2+se_mean_SDG^2
              
              #coverage and CI width
              est_CI_SDA<-rep(0, length(res_SD[,1]))
              est_CI_SDI<-rep(0, length(res_SD[,4]))
              est_CI_SDG<-rep(0, length(res_SD[,7]))
              
              for(i in 1:length(res_SD[,1]))
              {
                est_CI_SDA[i]<-ifelse(SD_A>=res_SD[i,2]&SD_A<=res_SD[i,3], 1, 0)
                est_CI_SDA[i]<-ifelse(is.na(res_SD[i,2]), NA, est_CI_SDA[i])
                est_CI_SDA[i]<-ifelse(is.na(res_SD[i,3]), NA, est_CI_SDA[i])
                
                est_CI_SDI[i]<-ifelse(SD_I>=res_SD[i,5]&SD_I<=res_SD[i,6], 1, 0)
                est_CI_SDI[i]<-ifelse(is.na(res_SD[i,5]), NA, est_CI_SDI[i])
                est_CI_SDI[i]<-ifelse(is.na(res_SD[i,6]), NA, est_CI_SDI[i])
                
                est_CI_SDG[i]<-ifelse(SD_G>=res_SD[i,8]&SD_G<=res_SD[i,9], 1, 0)
                est_CI_SDG[i]<-ifelse(is.na(res_SD[i,8]), NA, est_CI_SDG[i])
                est_CI_SDG[i]<-ifelse(is.na(res_SD[i,9]), NA, est_CI_SDG[i])
              }
              
              cov_SDA<-sum(est_CI_SDA)/length(res_SD[,1])
              cov_SDI<-sum(est_CI_SDI)/length(res_SD[,1])
              cov_SDG<-sum(est_CI_SDG)/length(res_SD[,1])
              
              diff1<-res_SD[,3]-res_SD[,2]
              diff2<-res_SD[,6]-res_SD[,5]
              diff3<-res_SD[,9]-res_SD[,8]
              
              meanCI_width_SDA<-mean(diff1, na.rm=FALSE)
              meanCI_width_SDI<-mean(diff2, na.rm=FALSE)
              meanCI_width_SDG<-mean(diff3, na.rm=FALSE)
              
              n_noCI_SDA=length(which(is.na(est_CI_SDA)))
              n_noCI_SDI=length(which(is.na(est_CI_SDI)))
              n_noCI_SDG=length(which(is.na(est_CI_SDG)))
              
              
              ######################
              ###calculating means##
              ######################
              
              
              ######################################################
              #defining matrix, calculating means, median and range#
              ######################################################
              res_ranges<-matrix(0, 1, length(res[1,])*8) 
              for (i in 1: length(res[1,]))
              {
                res_ranges[(i*8)-7]<-mean(res[,i])
                res_ranges[(i*8)-6]<-median(res[,i])
                res_ranges[(i*8)-5]<-quantile(res[,i], 0.25)
                res_ranges[(i*8)-4]<-quantile(res[,i], 0.75)
                res_ranges[(i*8)-3]<-quantile(res[,i], 0.025)
                res_ranges[(i*8)-2]<-quantile(res[,i], 0.975)
                res_ranges[(i*8)-1]<-min(res[,i])
                res_ranges[(i*8)]<-max(res[,i])
              }
              
              col1<-c( "SD_A_mean", "SD_I_mean", "SD_G_mean", "SD_T_mean",  "CV_A_mean", "CV_I_mean", "CV_TE_mean", "CV_G_mean", "CV_T_mean", "II_mean", "RCV_mean", "ICC_A_mean", "ICC_I_mean", "ICC_G_mean", "mean_val_mean")
              
              nam1<-rep(0, length(res[1,])*8) 
              for (i in 1: length(res[1,]))
              {
                nam1[(i*8)-7]<-col1[i]
                nam1[(i*8)-6]<-c("median")
                nam1[(i*8)-5]<-c("Q1")
                nam1[(i*8)-4]<-c("Q3")
                nam1[(i*8)-3]<-c("025")
                nam1[(i*8)-2]<-c("975")
                nam1[(i*8)-1]<-c("min")
                nam1[(i*8)]<-c("max")
              }
              
              vals_exp<-matrix(0, 15, 8)

              for (i in 1:15)
              {
             
              vals_exp[i,1:8]<-c(res_ranges[((8*i)-7):(8*i)])
              }
              
              vals_exp<-rbind(vals_exp[1:3,], vals_exp[5:6,]*100, vals_exp[8,]*100, vals_exp[10, ], vals_exp[11:14,]*100, vals_exp[15,])
              
              rnames<-c("SDa", "SDi", "SDg", "CV a (%)", "CV i (%)",  "CV g (%)", "II",  "RCV (%)", "ICC a (%)", "ICC i (%)", "ICC g (%)", "Mean")
              vals_exp<-cbind(rnames, round(vals_exp, digits=4))
              
              colnames(vals_exp)<-c(" ", "Mean", "Median", "Q1", "Q3", "2.5th %ile", "97.5th %ile", "Min", "Max")
              

              
            }
            
          }
          vals_exp
        })
            
            


output$table3 <- renderTable({ 
  
  alpha<-as.numeric(input$alpha)
  
  ##Sample size#####################
  n1<-as.numeric(input$n1)
  n2<-as.numeric(input$n2)
  n3<-as.numeric(input$n3)
  
  ##Mean############################
  mean<-as.numeric(input$mean2)
  
  ###SDs############################
  CV_G <-as.numeric(input$cvg)/100
  CV_I <-as.numeric(input$cvi)/100
  CV_A <-as.numeric(input$cva)/100
  
  
  
  ##################################
  
  #####Repeated simulations#########
  sims<-as.numeric(input$sims)
  ##################################

  
  #####Looping for number of repeated simulations
  seed<-as.numeric(input$seed)
  set.seed(seed)
  
  #######################
  ##Calculating ln SDs###
  #######################
  #####
  
  
  
  #ln_SDs to achieve CVs
  ln_SD_G<-sqrt(log(1+CV_G^2))
  m_g<-exp(0+(ln_SD_G^2)/2)
  
  ln_SD_I<-sqrt(log(1+CV_I^2))
  m_i<-exp(0+(ln_SD_I^2)/2)
  
  ln_SD_A<-sqrt(log(1+CV_A^2))
  m_a<-exp(0+(ln_SD_A^2)/2)
  
  
  
  #####Looping for number of repeated simulations
  
  for (p in 1:sims)
  {
    
    ################################################
    ################################################
    #########DATA SIMULATION########################
    ################################################
    ################################################
    
    
    ################################################
    #Generating a mean value for each participant###
    ################################################
    ln_mu=exp(mean)/(m_g*m_i*m_a)
    participant_vals<-matrix(0,n1,2)
    colnames(participant_vals)<-c("participant", "participant_mean")
    participant_vals[,1]<-c(1:n1)
    participant_vals[,2]<-ln_mu*rlnorm(n1, 0, ln_SD_G)
    
    
    ################################################
    #Generating observations for each individual####
    ################################################
    observation_vals<-matrix(0, n1*n2, 3)
    colnames(observation_vals)<-c("participant", "observation_point", "observation_mean")
    observation_vals[,1]<-rep(1:n1, each=n2)
    observation_vals[,2]<-rep(1:n2, n1)
    
    for (i in 1:n1)
    {
      observation_vals[((i-1)*n2+1):(i*n2),3]<-participant_vals[i,2]*rlnorm(n2, 0, ln_SD_I)
    }
    
    ################################################
    #Generating assessments for each observation####
    ################################################
    assessment_vals<-matrix(0, n1*n2*n3, 4)
    colnames(assessment_vals)<-c("participant", "observation_point", "assessment", "value")
    assessment_vals[,1]<-rep(1:n1, each=n2*n3)
    assessment_vals[,2]<-rep(rep(1:n2, each=n3),n1)
    assessment_vals[,3]<-rep(1:n3, n1*n2)
    
    for (i in 1:(n1*n2))
    {
      assessment_vals[((i-1)*n3+1):(i*n3),4]<-observation_vals[i,3]*rlnorm(n3, 0, ln_SD_A)
    }
    
    
    ##########################
    #converting data##########
    ##########################
    data<-as.data.frame(assessment_vals)
    
    ###############################################
    ###############################################
    ###modelling- data log transformed#############
    ###############################################
    ###############################################
    m1<- lme(value~1,data, random=~1|participant/observation_point, na.action=na.exclude, control=lmeControl(returnObject=TRUE))
    model_sds<-as.numeric(VarCorr(m1)[,"StdDev"])
    res_V_A<-model_sds[5]^2
    res_V_I<-model_sds[4]^2
    res_V_G<-model_sds[2]^2
    res_V_T<-res_V_G+res_V_I+res_V_A
    
    res_SD_A<-model_sds[5]
    res_SD_I<-model_sds[4]
    res_SD_G<-model_sds[2]
    res_SD_T<-sqrt(res_V_T)
    
    ln_data<-cbind(data[,1:3],log(data[,4]))
    colnames(ln_data)<-c("participant", "observation_point", "assessment", "ln_value")
    ln_data<-as.data.frame(ln_data)
    m2<- lme(ln_value~1,ln_data, random=~1|participant/observation_point, na.action=na.exclude, control=lmeControl(returnObject=TRUE))
    
    #####################################
    ###obtaining estimates from models###
    #####################################
    
    
    #################
    ###transformed###
    #################
    
    ##############
    #SDs and Vars#
    ##############
    model_log_sds<-as.numeric(VarCorr(m2)[,"StdDev"])
    
    res_log_V_A<-model_log_sds[5]^2
    res_log_V_I<-model_log_sds[4]^2
    res_log_V_G<-model_log_sds[2]^2
    res_log_V_T<-res_log_V_G+res_log_V_I+res_log_V_A
    
    res_log_SD_A<-model_log_sds[5]
    res_log_SD_I<-model_log_sds[4]
    res_log_SD_G<-model_log_sds[2]
    res_log_SD_T<-sqrt(res_log_V_T)
    
    
    #####CIs#####
    #degrees of freedom
    
    G<-n1-1
    I<-(n2-1)*n1
    A<-(n3-1)*n1*n2
    T<-n1*n2*n3-1
    
    #S
    
    S_G<-sqrt((res_log_SD_A^2)+(n3*(res_log_SD_I^2))+(n2*n3*(res_log_SD_G^2)))
    S_I<-sqrt(res_log_SD_A^2+(n3*res_log_SD_I^2))
    S_A<-sqrt(res_log_SD_A^2)
    
    
    #alpha
    
    alpha2<-0.025
    
    #G
    G_G<-1-(1/qf(alpha2, G, Inf, lower.tail=FALSE))
    G_I<-1-(1/qf(alpha2, I, Inf, lower.tail=FALSE))
    G_A<-1-(1/qf(alpha2, A, Inf, lower.tail=FALSE))
    
    #H
    H_G<-(1/qf(1-alpha2, G, Inf, lower.tail=FALSE))-1
    H_I<-(1/qf(1-alpha2, I, Inf, lower.tail=FALSE))-1
    H_A<-(1/qf(1-alpha2, A, Inf, lower.tail=FALSE))-1
    
    
    #G
    G_GI<-(((qf(alpha2, G, I, lower.tail=FALSE)-1)^2)-(G_G^2*qf(alpha2, G, I, lower.tail=FALSE)^2)-H_I^2)/qf(alpha2, G, I, lower.tail=FALSE)
    G_IA<-(((qf(alpha2, I, A, lower.tail=FALSE)-1)^2)-(G_I^2*qf(alpha2, I, A, lower.tail=FALSE)^2)-H_A^2)/qf(alpha2, I, A, lower.tail=FALSE)
    
    
    #H
    H_GI<-(((1-qf(1-alpha2, G, I, lower.tail=FALSE))^2)-(H_G^2*qf(1-alpha2, G, I, lower.tail=FALSE)^2)-G_I^2)/qf(1-alpha2, G, I, lower.tail=FALSE)
    H_IA<-(((1-qf(1-alpha2, I, A, lower.tail=FALSE))^2)-(H_I^2*qf(1-alpha2, I, A, lower.tail=FALSE)^2)-G_A^2)/qf(1-alpha2, I, A, lower.tail=FALSE)
    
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
    
    
    #####
    #CVs#
    #####
    res_log_CV_A<-res_log_SD_A
    res_log_CV_I<-res_log_SD_I
    res_log_CV_TE<-sqrt(res_log_CV_A^2+res_log_CV_I^2)
    res_log_CV_G<-res_log_SD_G
    res_log_CV_T<-res_log_SD_T
    
    #####################
    #exact geometric CVs#
    #####################
    res_log_eCV_A<-sqrt(exp(res_log_SD_A^2)-1)
    res_log_eCV_I<-sqrt(exp(res_log_SD_I^2)-1)
    res_log_eCV_TE<-sqrt(res_log_eCV_A^2+res_log_eCV_I^2)
    res_log_eCV_G<-sqrt(exp(res_log_SD_G^2)-1)
    res_log_eCV_T<-sqrt(exp(res_log_SD_T^2)-1)
    
    ###############
    #geometric CVs#
    ###############
    res_log_aeCV_A<-(exp(res_log_SD_A)-1)
    res_log_aeCV_I<-(exp(res_log_SD_I)-1)
    res_log_aeCV_TE<-sqrt(res_log_aeCV_A^2+res_log_aeCV_I^2)
    res_log_aeCV_G<-(exp(res_log_SD_G)-1)
    res_log_aeCV_T<-(exp(res_log_SD_T)-1)
    
    ####
    #II#
    ####
    res_log_II<-res_log_CV_TE/res_log_CV_G
    res_log_eII<-res_log_eCV_TE/res_log_eCV_G
    res_log_aeII<-res_log_aeCV_TE/res_log_aeCV_G
    
    #####
    #RCV#
    #####
    res_log_RCV<-sqrt(2)*1.96*sqrt((res_log_CV_I)^2+(res_log_CV_A)^2)
    res_log_eRCV<-sqrt(2)*1.96*sqrt((res_log_eCV_I)^2+(res_log_eCV_A)^2)
    res_log_aeRCV<-sqrt(2)*1.96*sqrt((res_log_aeCV_I)^2+(res_log_aeCV_A)^2)
    
    #########################
    ##Asymmetric RCV#########
    #########################
    ete<-sqrt((res_log_CV_I)^2+(res_log_CV_A)^2)
    sig<-sqrt(log(ete^2+1))
    res_log_eRCV_pos<-(exp(1.96*sqrt(2)*sig)-1)
    res_log_eRCV_neg<-(exp(-1.96*sqrt(2)*sig)-1)
    
    ####################################
    ##Asymmetric RCV- arithmetic exact##
    ####################################
    eete<-sqrt((res_log_eCV_I)^2+(res_log_eCV_A)^2)
    esig<-sqrt(log(eete^2+1))
    res_log_eRCV_pos<-(exp(1.96*sqrt(2)*esig)-1)
    res_log_eRCV_neg<-(exp(-1.96*sqrt(2)*esig)-1)
    
    #####################################
    ##Asymmetric RCV- geometric exact####
    #####################################
    aete<-sqrt((res_log_aeCV_I)^2+(res_log_aeCV_A)^2)
    aesig<-sqrt(log(aete^2+1))
    res_log_aeRCV_pos<-(exp(1.96*sqrt(2)*aesig)-1)
    res_log_aeRCV_neg<-(exp(-1.96*sqrt(2)*aesig)-1)
    
    #####
    #ICC#
    #####
    res_log_ICC_A<-res_log_V_A/res_log_V_T
    res_log_ICC_I<-res_log_V_I/res_log_V_T
    res_log_ICC_G<-res_log_V_G/res_log_V_T
    
    ######
    #mean#
    ######
    mean_value<-mean(ln_data[,4])
    
    
    ##################################################
    ##################################################
    #####SIMULATION STATISTICS########################
    ##################################################
    ##################################################
    res_SD<-cbind(res_log_SD_A, SD_A_CIL, SD_A_CIU, res_log_SD_I, SD_I_CIL, SD_I_CIU, res_log_SD_G, SD_G_CIL, SD_G_CIU)
    res_log<-cbind(res_log_SD_A, res_log_SD_I, res_log_SD_G, res_log_SD_T, res_log_CV_A, res_log_CV_I, res_log_CV_TE, res_log_CV_G, res_log_CV_T, res_log_eCV_A, res_log_eCV_I, res_log_eCV_TE, res_log_eCV_G, res_log_eCV_T, res_log_aeCV_A, res_log_aeCV_I, res_log_aeCV_TE, res_log_aeCV_G, res_log_aeCV_T, res_log_II, res_log_eII, res_log_aeII, res_log_RCV, res_log_eRCV, res_log_aeRCV, ete, esig, res_log_eRCV_pos, res_log_eRCV_neg, aete, aesig, res_log_aeRCV_pos, res_log_aeRCV_neg, res_log_ICC_A, res_log_ICC_I, res_log_ICC_G, mean_value)
    

    ##################################################
    ##################################################
    ######EXPORTING FOR EACH SIMULATION###############
    ##################################################
    ##################################################
    
    if (p==1)
    {
      data_sd_t1p<-matrix(0, sims, length(res_SD))
      data_sd_t1p[p,]<-res_SD
      
      data_sd_t2p<-matrix(0, sims, length(res_log))
      data_sd_t2p[p,]<-res_log
      
    }else
    {
      data_sd_t1p[p,]<-res_SD
      data_sd_t2p[p,]<-res_log
      
    }
    
    
    ####################################################
    ####################################################
    #######SUMMARISING SIMULATIONS######################
    ####################################################
    ####################################################
    
    #############################
    #only after all simulations##
    #############################
    if (p==sims)
    {
      
      #################
      ###read in data##
      #################
      
      res_SD<-data_sd_t1p
      
      res_log<-data_sd_t2p
      
      ###########################
      ####PERFORMANCE MEASURES###
      ###########################
      #mean
      mean_SDA<-mean(res_SD[,1])
      mean_SDI<-mean(res_SD[,4])
      mean_SDG<-mean(res_SD[,7])
      
      #bias
      bias_SDA<-mean_SDA-ln_SD_A
      bias_SDI<-mean_SDI-ln_SD_I
      bias_SDG<-mean_SDG-ln_SD_G
      
      #percentage bias
      pbias_SDA<-(bias_SDA/ln_SD_A)*100
      pbias_SDI<-(bias_SDI/ln_SD_I)*100
      pbias_SDG<-(bias_SDG/ln_SD_G)*100
      
      #se
      se_mean_SDA<-sd(res_SD[,1])
      se_mean_SDI<-sd(res_SD[,4])
      se_mean_SDG<-sd(res_SD[,7])
      
      #standardised bias
      std_bias_SDA<-(bias_SDA/se_mean_SDA)*100
      std_bias_SDI<-(bias_SDI/se_mean_SDI)*100
      std_bias_SDG<-(bias_SDG/se_mean_SDG)*100
      
      #mean squared error
      MSE_SDA<-bias_SDA^2+se_mean_SDA^2
      MSE_SDI<-bias_SDI^2+se_mean_SDI^2
      MSE_SDG<-bias_SDG^2+se_mean_SDG^2
      
      
      #coverage and CI width
      est_CI_SDA<-rep(0, length(res_SD[,1]))
      est_CI_SDI<-rep(0, length(res_SD[,4]))
      est_CI_SDG<-rep(0, length(res_SD[,7]))
      
      for(i in 1:length(res_SD[,1]))
      {
        est_CI_SDA[i]<-ifelse(ln_SD_A>=res_SD[i,2]&ln_SD_A<=res_SD[i,3], 1, 0)
        est_CI_SDA[i]<-ifelse(is.na(res_SD[i,2]), NA, est_CI_SDA[i])
        est_CI_SDA[i]<-ifelse(is.na(res_SD[i,3]), NA, est_CI_SDA[i])
        
        est_CI_SDI[i]<-ifelse(ln_SD_I>=res_SD[i,5]&ln_SD_I<=res_SD[i,6], 1, 0)
        est_CI_SDI[i]<-ifelse(is.na(res_SD[i,5]), NA, est_CI_SDI[i])
        est_CI_SDI[i]<-ifelse(is.na(res_SD[i,6]), NA, est_CI_SDI[i])
        
        est_CI_SDG[i]<-ifelse(ln_SD_G>=res_SD[i,8]&ln_SD_G<=res_SD[i,9], 1, 0)
        est_CI_SDG[i]<-ifelse(is.na(res_SD[i,8]), NA, est_CI_SDG[i])
        est_CI_SDG[i]<-ifelse(is.na(res_SD[i,9]), NA, est_CI_SDG[i])
      }
      
      cov_SDA<-sum(est_CI_SDA, na.rm=TRUE)/length(which(is.na(est_CI_SDA)==FALSE))
      cov_SDI<-sum(est_CI_SDI, na.rm=TRUE)/length(which(is.na(est_CI_SDI)==FALSE))
      cov_SDG<-sum(est_CI_SDG, na.rm=TRUE)/length(which(is.na(est_CI_SDG)==FALSE))
      
      diff1<-res_SD[,3]-res_SD[,2]
      diff2<-res_SD[,6]-res_SD[,5]
      diff3<-res_SD[,9]-res_SD[,8]
      
      meanCI_width_SDA<-mean(diff1, na.rm=TRUE)
      meanCI_width_SDI<-mean(diff2, na.rm=TRUE)
      meanCI_width_SDG<-mean(diff3, na.rm=TRUE)
      
      

      n_noCI_SDA=length(which(is.na(est_CI_SDA)))
      n_noCI_SDI=length(which(is.na(est_CI_SDI)))
      n_noCI_SDG=length(which(is.na(est_CI_SDG)))
      
      
      
      ######################
      ###calculating means##
      ######################
      
      ######################################################
      #defining matrix, calculating means, median and range#
      ######################################################
      res_log_ranges<-matrix(0, 1, length(res_log[1,])*8) 
      for (i in 1: length(res_log[1,]))
      {
        res_log_ranges[(i*8)-7]<-mean(res_log[,i])
        res_log_ranges[(i*8)-6]<-median(res_log[,i])
        res_log_ranges[(i*8)-5]<-quantile(res_log[,i], 0.25)
        res_log_ranges[(i*8)-4]<-quantile(res_log[,i], 0.75)
        res_log_ranges[(i*8)-3]<-quantile(res_log[,i], 0.025)
        res_log_ranges[(i*8)-2]<-quantile(res_log[,i], 0.975)
        res_log_ranges[(i*8)-1]<-min(res_log[,i])
        res_log_ranges[(i*8)]<-max(res_log[,i])
      }
      

      col2<-c("log_SD_A_mean", "log_SD_I_mean", "log_SD_G_mean", "log_SD_T_mean", "log_CV_A_mean", "log_CV_I_mean", "log_CV_TE_mean", "log_CV_G_mean", "log_CV_T_mean", "log_eCV_A_mean", "log_eCV_I_mean", "log_eCV_TE_mean", "log_eCV_G_mean", "log_eCV_T_mean", "log_aeCV_A_mean", "log_aeCV_I_mean", "log_aeCV_TE_mean", "log_aeCV_G_mean", "log_aeCV_T_mean", "log_II_mean", "log_eII_mean", "log_aeII_mean", "log_RCV_mean", "log_eRCV_mean", "log_aeRCV_mean", "ete_mean", "esig_mean", "log_eRCV_pos_mean", "log_eRCV_neg_mean", "aete_mean", "aesig_mean", "log_aeRCV_pos_mean", "log_aeRCV_neg_mean", "log_ICC_A_mean", "log_ICC_I_mean", "log_ICC_G_mean", "mean_val_mean")
      
      nam2<-rep(0, length(res_log[1,])*8) 
      for (i in 1: length(res_log[1,]))
      {
        nam2[(i*8)-7]<-col2[i]
        nam2[(i*8)-6]<-c("median")
        nam2[(i*8)-5]<-c("Q1")
        nam2[(i*8)-4]<-c("Q3")
        nam2[(i*8)-3]<-c("025")
        nam2[(i*8)-2]<-c("975")
        nam2[(i*8)-1]<-c("min")
        nam2[(i*8)]<-c("max")
      }
      
      performance_measures1<-c(bias_SDA, bias_SDI, bias_SDG)
      performance_measures2<-c(pbias_SDA, pbias_SDI, pbias_SDG)
      performance_measures3<-c(std_bias_SDA, std_bias_SDI, std_bias_SDG)
      performance_measures4<-c(MSE_SDA, MSE_SDI, MSE_SDG)
      performance_measures5<-c(cov_SDA, cov_SDI, cov_SDG)
      performance_measures6<-c(meanCI_width_SDA, meanCI_width_SDI, meanCI_width_SDG)
      performance_measures7<-c(n_noCI_SDA, n_noCI_SDI, n_noCI_SDG)
      
      performance_measures<-rbind(round(performance_measures1, digits=6), round(performance_measures2, digits=3), round(performance_measures3, digits=3), round(performance_measures4, digits=6), round(performance_measures5, digits=3), round(performance_measures6, digits=3), performance_measures7)
      performance_measures<-matrix(performance_measures, 7, length(performance_measures1))

      
      
      #performance measures
      
      rnames<-c("Bias", "% bias", "std % bias", "MSE", "Coverage", "Mean CI width", "No CI calculated")
      
      performance_measures<-cbind(rnames, performance_measures)
      
      colnames(performance_measures)<-c(" ", "SDa", "SDi", "SDg")
      

      
    }
    
  }
  performance_measures
})






output$table4 <- renderTable({ 
  
  alpha<-as.numeric(input$alpha)
  
  ##Sample size#####################
  n1<-as.numeric(input$n1)
  n2<-as.numeric(input$n2)
  n3<-as.numeric(input$n3)
  
  ##Mean############################
  mean<-as.numeric(input$mean2)
  
  ###SDs############################
  CV_G <-as.numeric(input$cvg)/100
  CV_I <-as.numeric(input$cvi)/100
  CV_A <-as.numeric(input$cva)/100
  
  
  ##################################
  
  #####Repeated simulations#########
  sims<-as.numeric(input$sims)
  ##################################

  #####Looping for number of repeated simulations
  seed<-as.numeric(input$seed)
  set.seed(seed)
  
  #######################
  ##Calculating ln SDs###
  #######################
  #####
  
  
  
  #ln_SDs to achieve CVs
  ln_SD_G<-sqrt(log(1+CV_G^2))
  m_g<-exp(0+(ln_SD_G^2)/2)
  
  ln_SD_I<-sqrt(log(1+CV_I^2))
  m_i<-exp(0+(ln_SD_I^2)/2)
  
  ln_SD_A<-sqrt(log(1+CV_A^2))
  m_a<-exp(0+(ln_SD_A^2)/2)
  
  
  
  #####Looping for number of repeated simulations
  
  for (p in 1:sims)
  {
    
    ################################################
    ################################################
    #########DATA SIMULATION########################
    ################################################
    ################################################
    
    
    ################################################
    #Generating a mean value for each participant###
    ################################################
    ln_mu=exp(mean)/(m_g*m_i*m_a)
    participant_vals<-matrix(0,n1,2)
    colnames(participant_vals)<-c("participant", "participant_mean")
    participant_vals[,1]<-c(1:n1)
    participant_vals[,2]<-ln_mu*rlnorm(n1, 0, ln_SD_G)
    
    
    ################################################
    #Generating observations for each individual####
    ################################################
    observation_vals<-matrix(0, n1*n2, 3)
    colnames(observation_vals)<-c("participant", "observation_point", "observation_mean")
    observation_vals[,1]<-rep(1:n1, each=n2)
    observation_vals[,2]<-rep(1:n2, n1)
    
    for (i in 1:n1)
    {
      observation_vals[((i-1)*n2+1):(i*n2),3]<-participant_vals[i,2]*rlnorm(n2, 0, ln_SD_I)
    }
    
    ################################################
    #Generating assessments for each observation####
    ################################################
    assessment_vals<-matrix(0, n1*n2*n3, 4)
    colnames(assessment_vals)<-c("participant", "observation_point", "assessment", "value")
    assessment_vals[,1]<-rep(1:n1, each=n2*n3)
    assessment_vals[,2]<-rep(rep(1:n2, each=n3),n1)
    assessment_vals[,3]<-rep(1:n3, n1*n2)
    
    for (i in 1:(n1*n2))
    {
      assessment_vals[((i-1)*n3+1):(i*n3),4]<-observation_vals[i,3]*rlnorm(n3, 0, ln_SD_A)
    }
    
    
    ##########################
    #converting data##########
    ##########################
    data<-as.data.frame(assessment_vals)
    
    ###############################################
    ###############################################
    ###modelling- data log transformed#############
    ###############################################
    ###############################################
    m1<- lme(value~1,data, random=~1|participant/observation_point, na.action=na.exclude, control=lmeControl(returnObject=TRUE))
    model_sds<-as.numeric(VarCorr(m1)[,"StdDev"])
    res_V_A<-model_sds[5]^2
    res_V_I<-model_sds[4]^2
    res_V_G<-model_sds[2]^2
    res_V_T<-res_V_G+res_V_I+res_V_A
    
    res_SD_A<-model_sds[5]
    res_SD_I<-model_sds[4]
    res_SD_G<-model_sds[2]
    res_SD_T<-sqrt(res_V_T)
    
    ln_data<-cbind(data[,1:3],log(data[,4]))
    colnames(ln_data)<-c("participant", "observation_point", "assessment", "ln_value")
    ln_data<-as.data.frame(ln_data)
    m2<- lme(ln_value~1,ln_data, random=~1|participant/observation_point, na.action=na.exclude, control=lmeControl(returnObject=TRUE))
    
    #####################################
    ###obtaining estimates from models###
    #####################################
    
    
    #################
    ###transformed###
    #################
    
    ##############
    #SDs and Vars#
    ##############
    model_log_sds<-as.numeric(VarCorr(m2)[,"StdDev"])
    
    res_log_V_A<-model_log_sds[5]^2
    res_log_V_I<-model_log_sds[4]^2
    res_log_V_G<-model_log_sds[2]^2
    res_log_V_T<-res_log_V_G+res_log_V_I+res_log_V_A
    
    res_log_SD_A<-model_log_sds[5]
    res_log_SD_I<-model_log_sds[4]
    res_log_SD_G<-model_log_sds[2]
    res_log_SD_T<-sqrt(res_log_V_T)
    
    
    #####CIs#####
    #degrees of freedom
    
    G<-n1-1
    I<-(n2-1)*n1
    A<-(n3-1)*n1*n2
    T<-n1*n2*n3-1
    
    #S
    
    S_G<-sqrt((res_log_SD_A^2)+(n3*(res_log_SD_I^2))+(n2*n3*(res_log_SD_G^2)))
    S_I<-sqrt(res_log_SD_A^2+(n3*res_log_SD_I^2))
    S_A<-sqrt(res_log_SD_A^2)
    
    
    #alpha
    
    alpha2<-0.025
    
    #G
    G_G<-1-(1/qf(alpha2, G, Inf, lower.tail=FALSE))
    G_I<-1-(1/qf(alpha2, I, Inf, lower.tail=FALSE))
    G_A<-1-(1/qf(alpha2, A, Inf, lower.tail=FALSE))
    
    #H
    H_G<-(1/qf(1-alpha2, G, Inf, lower.tail=FALSE))-1
    H_I<-(1/qf(1-alpha2, I, Inf, lower.tail=FALSE))-1
    H_A<-(1/qf(1-alpha2, A, Inf, lower.tail=FALSE))-1
    
    
    #G
    G_GI<-(((qf(alpha2, G, I, lower.tail=FALSE)-1)^2)-(G_G^2*qf(alpha2, G, I, lower.tail=FALSE)^2)-H_I^2)/qf(alpha2, G, I, lower.tail=FALSE)
    G_IA<-(((qf(alpha2, I, A, lower.tail=FALSE)-1)^2)-(G_I^2*qf(alpha2, I, A, lower.tail=FALSE)^2)-H_A^2)/qf(alpha2, I, A, lower.tail=FALSE)
    
    
    #H
    H_GI<-(((1-qf(1-alpha2, G, I, lower.tail=FALSE))^2)-(H_G^2*qf(1-alpha2, G, I, lower.tail=FALSE)^2)-G_I^2)/qf(1-alpha2, G, I, lower.tail=FALSE)
    H_IA<-(((1-qf(1-alpha2, I, A, lower.tail=FALSE))^2)-(H_I^2*qf(1-alpha2, I, A, lower.tail=FALSE)^2)-G_A^2)/qf(1-alpha2, I, A, lower.tail=FALSE)
    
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
    
    
    #####
    #CVs#
    #####
    res_log_CV_A<-res_log_SD_A
    res_log_CV_I<-res_log_SD_I
    res_log_CV_TE<-sqrt(res_log_CV_A^2+res_log_CV_I^2)
    res_log_CV_G<-res_log_SD_G
    res_log_CV_T<-res_log_SD_T
    
    #####################
    #exact geometric CVs#
    #####################
    res_log_eCV_A<-sqrt(exp(res_log_SD_A^2)-1)
    res_log_eCV_I<-sqrt(exp(res_log_SD_I^2)-1)
    res_log_eCV_TE<-sqrt(res_log_eCV_A^2+res_log_eCV_I^2)
    res_log_eCV_G<-sqrt(exp(res_log_SD_G^2)-1)
    res_log_eCV_T<-sqrt(exp(res_log_SD_T^2)-1)
    
    ###############
    #geometric CVs#
    ###############
    res_log_aeCV_A<-(exp(res_log_SD_A)-1)
    res_log_aeCV_I<-(exp(res_log_SD_I)-1)
    res_log_aeCV_TE<-sqrt(res_log_aeCV_A^2+res_log_aeCV_I^2)
    res_log_aeCV_G<-(exp(res_log_SD_G)-1)
    res_log_aeCV_T<-(exp(res_log_SD_T)-1)
    
    ####
    #II#
    ####
    res_log_II<-res_log_CV_TE/res_log_CV_G
    res_log_eII<-res_log_eCV_TE/res_log_eCV_G
    res_log_aeII<-res_log_aeCV_TE/res_log_aeCV_G
    
    #####
    #RCV#
    #####
    res_log_RCV<-sqrt(2)*1.96*sqrt((res_log_CV_I)^2+(res_log_CV_A)^2)
    res_log_eRCV<-sqrt(2)*1.96*sqrt((res_log_eCV_I)^2+(res_log_eCV_A)^2)
    res_log_aeRCV<-sqrt(2)*1.96*sqrt((res_log_aeCV_I)^2+(res_log_aeCV_A)^2)
    
    #########################
    ##Asymmetric RCV#########
    #########################
    ete<-sqrt((res_log_CV_I)^2+(res_log_CV_A)^2)
    sig<-sqrt(log(ete^2+1))
    res_log_eRCV_pos<-(exp(1.96*sqrt(2)*sig)-1)
    res_log_eRCV_neg<-(exp(-1.96*sqrt(2)*sig)-1)
    
    ####################################
    ##Asymmetric RCV- arithmetic exact##
    ####################################
    eete<-sqrt((res_log_eCV_I)^2+(res_log_eCV_A)^2)
    esig<-sqrt(log(eete^2+1))
    res_log_eRCV_pos<-(exp(1.96*sqrt(2)*esig)-1)
    res_log_eRCV_neg<-(exp(-1.96*sqrt(2)*esig)-1)
    
    #####################################
    ##Asymmetric RCV- geometric exact####
    #####################################
    aete<-sqrt((res_log_aeCV_I)^2+(res_log_aeCV_A)^2)
    aesig<-sqrt(log(aete^2+1))
    res_log_aeRCV_pos<-(exp(1.96*sqrt(2)*aesig)-1)
    res_log_aeRCV_neg<-(exp(-1.96*sqrt(2)*aesig)-1)
    
    #####
    #ICC#
    #####
    res_log_ICC_A<-res_log_V_A/res_log_V_T
    res_log_ICC_I<-res_log_V_I/res_log_V_T
    res_log_ICC_G<-res_log_V_G/res_log_V_T
    
    ######
    #mean#
    ######
    mean_value<-mean(ln_data[,4])
    
    
    ##################################################
    ##################################################
    #####SIMULATION STATISTICS########################
    ##################################################
    ##################################################
    res_SD<-cbind(res_log_SD_A, SD_A_CIL, SD_A_CIU, res_log_SD_I, SD_I_CIL, SD_I_CIU, res_log_SD_G, SD_G_CIL, SD_G_CIU)
    res_log<-cbind(res_log_SD_A, res_log_SD_I, res_log_SD_G, res_log_SD_T, res_log_CV_A, res_log_CV_I, res_log_CV_TE, res_log_CV_G, res_log_CV_T, res_log_eCV_A, res_log_eCV_I, res_log_eCV_TE, res_log_eCV_G, res_log_eCV_T, res_log_aeCV_A, res_log_aeCV_I, res_log_aeCV_TE, res_log_aeCV_G, res_log_aeCV_T, res_log_II, res_log_eII, res_log_aeII, res_log_RCV, res_log_eRCV, res_log_aeRCV, ete, esig, res_log_eRCV_pos, res_log_eRCV_neg, aete, aesig, res_log_aeRCV_pos, res_log_aeRCV_neg, res_log_ICC_A, res_log_ICC_I, res_log_ICC_G, mean_value)
    
    ##################################################
    ##################################################
    ######EXPORTING FOR EACH SIMULATION###############
    ##################################################
    ##################################################
    
    if (p==1)
    {
      data_sd_t1p<-matrix(0, sims, length(res_SD))
      data_sd_t1p[p,]<-res_SD
      
      data_sd_t2p<-matrix(0, sims, length(res_log))
      data_sd_t2p[p,]<-res_log
      
    }else
    {
      data_sd_t1p[p,]<-res_SD
      data_sd_t2p[p,]<-res_log
      
    }
    
    
    ####################################################
    ####################################################
    #######SUMMARISING SIMULATIONS######################
    ####################################################
    ####################################################
    
    #############################
    #only after all simulations##
    #############################
    if (p==sims)
    {
      
      #################
      ###read in data##
      #################
      
      res_SD<-data_sd_t1p
      
      res_log<-data_sd_t2p
      
      ###########################
      ####PERFORMANCE MEASURES###
      ###########################
      #mean
      mean_SDA<-mean(res_SD[,1])
      mean_SDI<-mean(res_SD[,4])
      mean_SDG<-mean(res_SD[,7])
      
      #bias
      bias_SDA<-mean_SDA-ln_SD_A
      bias_SDI<-mean_SDI-ln_SD_I
      bias_SDG<-mean_SDG-ln_SD_G
      
      #percentage bias
      pbias_SDA<-(bias_SDA/ln_SD_A)*100
      pbias_SDI<-(bias_SDI/ln_SD_I)*100
      pbias_SDG<-(bias_SDG/ln_SD_G)*100
      
      #se
      se_mean_SDA<-sd(res_SD[,1])
      se_mean_SDI<-sd(res_SD[,4])
      se_mean_SDG<-sd(res_SD[,7])
      
      #standardised bias
      std_bias_SDA<-(bias_SDA/se_mean_SDA)*100
      std_bias_SDI<-(bias_SDI/se_mean_SDI)*100
      std_bias_SDG<-(bias_SDG/se_mean_SDG)*100
      
      #mean squared error
      MSE_SDA<-bias_SDA^2+se_mean_SDA^2
      MSE_SDI<-bias_SDI^2+se_mean_SDI^2
      MSE_SDG<-bias_SDG^2+se_mean_SDG^2
      
      
      #coverage and CI width
      est_CI_SDA<-rep(0, length(res_SD[,1]))
      est_CI_SDI<-rep(0, length(res_SD[,4]))
      est_CI_SDG<-rep(0, length(res_SD[,7]))
      
      for(i in 1:length(res_SD[,1]))
      {
        est_CI_SDA[i]<-ifelse(ln_SD_A>=res_SD[i,2]&ln_SD_A<=res_SD[i,3], 1, 0)
        est_CI_SDA[i]<-ifelse(is.na(res_SD[i,2]), NA, est_CI_SDA[i])
        est_CI_SDA[i]<-ifelse(is.na(res_SD[i,3]), NA, est_CI_SDA[i])
        
        est_CI_SDI[i]<-ifelse(ln_SD_I>=res_SD[i,5]&ln_SD_I<=res_SD[i,6], 1, 0)
        est_CI_SDI[i]<-ifelse(is.na(res_SD[i,5]), NA, est_CI_SDI[i])
        est_CI_SDI[i]<-ifelse(is.na(res_SD[i,6]), NA, est_CI_SDI[i])
        
        est_CI_SDG[i]<-ifelse(ln_SD_G>=res_SD[i,8]&ln_SD_G<=res_SD[i,9], 1, 0)
        est_CI_SDG[i]<-ifelse(is.na(res_SD[i,8]), NA, est_CI_SDG[i])
        est_CI_SDG[i]<-ifelse(is.na(res_SD[i,9]), NA, est_CI_SDG[i])
      }
      
      cov_SDA<-sum(est_CI_SDA)/length(res_SD[,1])
      cov_SDI<-sum(est_CI_SDI)/length(res_SD[,1])
      cov_SDG<-sum(est_CI_SDG)/length(res_SD[,1])
      
      diff1<-res_SD[,3]-res_SD[,2]
      diff2<-res_SD[,6]-res_SD[,5]
      diff3<-res_SD[,9]-res_SD[,8]
      
      meanCI_width_SDA<-mean(diff1, na.rm=FALSE)
      meanCI_width_SDI<-mean(diff2, na.rm=FALSE)
      meanCI_width_SDG<-mean(diff3, na.rm=FALSE)
      
      n_noCI_SDA=length(which(is.na(est_CI_SDA)))
      n_noCI_SDI=length(which(is.na(est_CI_SDI)))
      n_noCI_SDG=length(which(is.na(est_CI_SDG)))
      
      
      
      ######################
      ###calculating means##
      ######################
      
      ######################################################
      #defining matrix, calculating means, median and range#
      ######################################################
      res_log_ranges<-matrix(0, 1, length(res_log[1,])*8) 
      for (i in 1: length(res_log[1,]))
      {
      res_log_ranges[(i*8)-7]<-mean(res_log[,i])
      res_log_ranges[(i*8)-6]<-median(res_log[,i])
      res_log_ranges[(i*8)-5]<-quantile(res_log[,i], 0.25)
      res_log_ranges[(i*8)-4]<-quantile(res_log[,i], 0.75)
      res_log_ranges[(i*8)-3]<-quantile(res_log[,i], 0.025)
      res_log_ranges[(i*8)-2]<-quantile(res_log[,i], 0.975)
      res_log_ranges[(i*8)-1]<-min(res_log[,i])
      res_log_ranges[(i*8)]<-max(res_log[,i])
      }
      

      col2<-c("log_SD_A_mean", "log_SD_I_mean", "log_SD_G_mean", "log_SD_T_mean", "log_CV_A_mean", "log_CV_I_mean", "log_CV_TE_mean", "log_CV_G_mean", "log_CV_T_mean", "log_eCV_A_mean", "log_eCV_I_mean", "log_eCV_TE_mean", "log_eCV_G_mean", "log_eCV_T_mean", "log_aeCV_A_mean", "log_aeCV_I_mean", "log_aeCV_TE_mean", "log_aeCV_G_mean", "log_aeCV_T_mean", "log_II_mean", "log_eII_mean", "log_aeII_mean", "log_RCV_mean", "log_eRCV_mean", "log_aeRCV_mean", "ete_mean", "esig_mean", "log_eRCV_pos_mean", "log_eRCV_neg_mean", "aete_mean", "aesig_mean", "log_aeRCV_pos_mean", "log_aeRCV_neg_mean", "log_ICC_A_mean", "log_ICC_I_mean", "log_ICC_G_mean", "mean_val_mean")
      
      nam2<-rep(0, length(res_log[1,])*8) 
      for (i in 1: length(res_log[1,]))
      {
        nam2[(i*8)-7]<-col2[i]
        nam2[(i*8)-6]<-c("median")
        nam2[(i*8)-5]<-c("Q1")
        nam2[(i*8)-4]<-c("Q3")
        nam2[(i*8)-3]<-c("025")
        nam2[(i*8)-2]<-c("975")
        nam2[(i*8)-1]<-c("min")
        nam2[(i*8)]<-c("max")
      }
      
      
      vals_exp<-matrix(0, 37, 8)
      
      for (i in 1:37)
      {
        
        vals_exp[i,1:8]<-c(res_log_ranges[((8*i)-7):(8*i)])
      }
      
      vals_exp<-rbind(vals_exp[1:3,], vals_exp[5:6,]*100, vals_exp[8,]*100, vals_exp[10:11,]*100, vals_exp[13,]*100, vals_exp[15:16,]*100, vals_exp[18,]*100, vals_exp[20:22,], vals_exp[23:25,]*100, vals_exp[28:29,]*100, vals_exp[32:36,]*100, vals_exp[37,])
      
      
      rnames<-c("SD a", "SD i", "SD g",  "CV a (%)", "CV i (%)",  "CV g (%)", "exact geometric CV a (%)", "exact geometric CV i (%)","exact geometric CV g (%)", "geometric CV a (%)", "geometric CV i (%)", "geometic CV g (%)","II", "exact geometric II", "geometric II",  "RCV (%)", "exact geometric RCV (%)", "geometric RCV (%)","exact geometric RCV positive (%)", "exact geometric RCV negative (%)", "geometric RCV positive (%)", "geometric RCV negative (%)", "ICC a (%)", "ICC i (%)", "ICC g (%)", "Mean")
      vals_exp<-cbind(rnames, round(vals_exp, digits=4))
      
      colnames(vals_exp)<-c(" ", "Mean", "Median", "Q1", "Q3", "2.5th %ile", "97.5th %ile", "Min", "Max")

      

    }
    
  }
  vals_exp
})


  })

