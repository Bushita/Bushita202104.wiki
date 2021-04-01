library(iwakiPRJ)
dd1<-subset(da2015to19,YEAR==2019)
objective<-"VFA"
explanatory<-10:1000
cumres<-data.frame()
for(i in explanatory){
  if(all(is.na(dd1[,i]))){
    next
  }else if(colnames(dd1)[i]=="VFA"){
    next
  }else if(!is.factor(dd1[,i]) & !is.numeric(dd1[,i])){
    next
  }else if(is.factor(dd1[,i])){
    form<-as.formula(paste(objective,"~",colnames(dd1)[i]))
    res3<-try(res2<-kruskal.test(form,data=dd1),silent=TRUE)
    if(class(res3)=="try-error"){
      res2<-data.frame(p.value=NA,method=NA)
    }
    cumres<-rbind(cumres,c(
      item=colnames(dd1)[i],
      coef=NA,
      pvalue=format.pval(res2$p.value,eps=0.001,digits=3,nsmall=3),
      method=res2$method))
  }else{
    dd1[,i]<-as.numeric(dd1[,i])
    #form<-(paste("~",objective,"+","'",colnames(dd1)[i],"'",sep=""))
    #res1<-cor.test(form,data=dd1,method="spearman")
    res1<-cor.test(y=dd1[,objective],x=dd1[,i])
    cumres<-rbind(cumres,c(
      item=colnames(dd1)[i],
      coef=round(res1$estimate,2),
      pvalue=format.pval(res1$p.value,eps=0.001,digits=3,nsmall=3),
      method=res1$method))
    }
  }
colnames(cumres)<-c("item","Correlation_Coefficient","p-value","Method")
cumres[cumres$`p-value`<0.05 & abs(as.numeric(cumres$Correlation_Coefficient))>0.6,]
