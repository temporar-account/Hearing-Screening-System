####model
mods0.left <- lapply(1:4, function(i){
  dt$diff <- dt[[pta_variables_left[i]]] - dt[[tx_variables_left[i]]]
  lm(diff ~ zaoshengzhi_1, data = dt)
})
mods0.right <- lapply(1:4, function(i){
  dt$diff <- dt[[pta_variables_right[i]]] - dt[[tx_variables_right[i]]]
  lm(diff ~ zaoshengzhi_1, data = dt)
})
prep_pred_data <- function(data,
                           pta.model = NULL,
                           left.models = NULL,
                           right.models = NULL,
                           ptamodels = FALSE){
  
  dfm <- copy(data)
  
  if(ptamodels){
    if(!is.null(pta.model)){
      dfm$pta.txpred <- dfm$pta.tx + predict(pta.model, newdata = dfm)
    }else{
      dfm$pta.left.txpred <- dfm$pta.left.tx + predict(left.models, newdata = dfm)
      dfm$pta.right.txpred <- dfm$pta.right.tx + predict(right.models, newdata = dfm)
      dfm$pta.txpred <- apply(dfm[,c("pta.left.txpred", "pta.right.txpred")], 1, min)
    }
  }else{
    
    for(i in 1:4){
      dfm[[paste0("predleft_", i)]] <- dfm[[tx_variables_left[i]]] + predict(left.models[[i]], newdata = dfm)
      var_lab(dfm[[paste0("predleft_", i)]]) <- var_lab(dfm[[tx_variables_left[i]]])
      dfm[[paste0("predright_", i)]] <- dfm[[tx_variables_right[i]]] + predict(right.models[[i]], newdata = dfm)
      var_lab(dfm[[paste0("predright_", i)]]) <- var_lab(dfm[[tx_variables_right[i]]])
    }
    dfm$pta.left.txpred <- rowMeans(dfm[, paste0("predleft_", 1:4), with = FALSE])
    dfm$pta.right.txpred <- rowMeans(dfm[, paste0("predright_", 1:4), with = FALSE])
    dfm$pta.txpred <- apply(dfm[,c("pta.left.txpred", "pta.right.txpred")], 1, min)
  }
  
  var_lab(dfm$pta.txpred) <- "矫正较好耳PTA"
  dfm$pta.c.txpred <- fcase(
    dfm$pta.txpred < 20, 1,
    dfm$pta.txpred >= 20 & dfm$pta.txpred < 35, 2,
    dfm$pta.txpred >= 35 & dfm$pta.txpred < 50, 3,
    dfm$pta.txpred >= 50 & dfm$pta.txpred < 65, 4,
    dfm$pta.txpred >= 65 & dfm$pta.txpred < 80, 5,
    dfm$pta.txpred >= 80, 6
  )
  
  var_lab(dfm$pta.c.txpred) <- "矫正较好耳WHO PTA分类"
  
  dfm$pta.c0.txpred <- as.numeric(dfm$pta.txpred < 20)
  dfm$pta.c1.txpred <- as.numeric(dfm$pta.txpred < 35)
  var_lab(dfm$pta.c0.txpred) <- "矫正较好耳WHO PTA分类(20 dB)"
  var_lab(dfm$pta.c1.txpred) <- "矫正较好耳WHO PTA分类(35 dB)"
  val_lab(dfm$pta.c0.txpred) <- c("< 20 dB" = 1, "\u2265 20 dB" = 0)
  val_lab(dfm$pta.c1.txpred) <- c("< 35 dB" = 1, "\u2265 35 dB" = 0)
  
  val_lab(dfm$pta.c.txpred) <- c("< 20 dB" = 1,
                                 "20 to < 35 dB" = 2,
                                 "35 to < 50 dB" = 3,
                                 "50 to < 65 dB" = 4,
                                 "65 to < 80 dB" = 5,
                                 "\u2265 80 dB" = 6)
  
  return(dfm)
}
# PTA ==================
pta_variables_left<-c("audimeter_left_500","audimeter_left_1000","audimeter_left_2000","audimeter_left_4000")
pta_variables_right<-c("audimete_right_500","audimete_righ_1000","audimete_righ_2000","audimete_righ_4000")
#########APP
tx_variables_left <- c("app_left_500","app_left_1000","app_left_2000","app_left_4000")
tx_variables_right <- c("app_right_500","app_right_1000","app_right_2000","app_right_4000")

#####noise adjusted
dt1 <- prep_pred_data(iphone,
                      left.models = mods0.left,
                      right.models = mods0.right)
