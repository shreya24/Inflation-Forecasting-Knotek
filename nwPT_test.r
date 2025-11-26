nwPT_test <- function(actual, forecast){
  yt <- as.integer(actual) #assign actual to yt to make code shorter
  xt <- as.integer(forecast) #assign forecast to xt
  
  nT <- length(yt)
  
  # if all observations are successes
  if (sum(xt == yt) == nT){
    to_return <- c(PT=NA_real_, p.value=NA_real_, success_ratio=1)
    return(to_return)
  }
  
  # if there is no variation in x (always predicted an increase or not increase)
  if ((sum(xt == 0) == length(xt)) || (sum(xt == 1) == length(xt))){
    to_return <- c(PT=NA_real_, p.value=NA_real_, success_ratio=mean(xt == yt))
    return(to_return)
  }
  
  Yt <- matrix(yt[-1], ncol =1)
  Xt <- matrix(xt[-1], ncol =1)
  Yt2 <- matrix(yt[-nT], ncol =1)
  Xt2 <- matrix(xt[-nT], ncol =1)
  
  teta <- rep(1, nT-1)
  I <- diag(nT-1)
  W <- cbind(teta, Yt2, Xt2)
  
  P <- W%*%((t(W)%*%W)^(-1))%*%t(W)
  Mw <- I - P
  
  # calculating elements S as in formula
  Syy.w=((nT-1)^(-1))*t(Yt)%*%Mw%*%Yt
  Sxx.w=((nT-1)^(-1))*t(Xt)%*%Mw%*%Xt
  Sxy.w=((nT-1)^(-1))*t(Xt)%*%Mw%*%Yt
  Syx.w=((nT-1)^(-1))*t(Yt)%*%Mw%*%Xt
  
  PT=(nT-1)*(Syy.w^(-1)*Syx.w*Sxx.w^(-1)*Sxy.w)#finally calculating PT 
  
  p.value=1-pchisq(PT,df=1)#calculating p-value
  
  success_ratio <- sum(xt==yt)/nT
  
  return(c(PT=as.numeric(PT), p.value=as.numeric(p.value), success_ratio=success_ratio))
}

# Refer: https://economics.stackexchange.com/questions/25276/helping-in-understaing-new-pesaran-and-timmermann-test-and-r-code-validation?utm_source=chatgpt.com