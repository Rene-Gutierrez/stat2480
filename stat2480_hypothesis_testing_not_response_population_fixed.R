library(shiny)

population_size <- 6000L
sample_color <- function(k) hcl(h=(k*137.508)%%360,c=72,l=55)
p_value <- function(z,a) switch(a,left=pnorm(z),right=pnorm(z,lower.tail=FALSE),two=2*pnorm(-abs(z)))
selected_index <- function(x,n){i<-suppressWarnings(as.integer(x));if(length(i)!=1||is.na(i)||i<1||i>n)NA_integer_ else i}

ui <- fluidPage(
  tags$head(tags$style(HTML("
    html,body{height:100%;overflow:hidden}body{background:#f7f9fc}.container-fluid{padding:7px 14px}h2{margin:1px 0 6px;font-size:22px}
    .controls{display:flex;align-items:end;gap:6px;flex-wrap:wrap;padding:7px 10px;background:white;border-radius:10px;box-shadow:0 1px 5px #0002}.controls .form-group{margin-bottom:0}.controls .form-control{width:108px}.wide .form-control{width:165px}.controls .btn{min-width:105px;font-weight:600}
    .info{margin-top:6px;padding:6px 10px;background:#eaf3fb;border-left:5px solid #0072B2;border-radius:8px}#main_plot{margin-top:2px}@media(max-width:1100px){h2{font-size:18px}.controls{gap:3px}.controls .form-control{width:86px}.wide .form-control{width:140px}.controls .btn{min-width:90px}.info{font-size:12px}}
  "))),
  h2("Hypothesis Testing and Nonresponse Bias"),
  div(class="controls",
      numericInput("response_mean","Response mean",50,step=1),numericInput("nonresponse_mean","No-response mean",65,step=1),numericInput("response_rate","Response rate (%)",60,min=1,max=99,step=1),
      numericInput("sigma","Known within SD",10,min=.01,step=1),numericInput("mu0","Null mean",56,step=1),numericInput("n","Initial sample n",30,min=1,max=population_size,step=1),
      div(class="wide",selectInput("alternative","Alternative",c("Left-tailed"="left","Right-tailed"="right","Two-tailed"="two"),"two")),div(class="wide",selectInput("selected","Selected sample",character(0))),
      actionButton("generate","Generate Population",class="btn-primary"),actionButton("take","Take Sample",class="btn-success"),actionButton("clear","Clear",class="btn-warning")
  ),
  div(class="info",uiOutput("status")),plotOutput("main_plot",height="calc(100vh - 175px)")
)

server <- function(input,output,session){
  population<-reactiveVal(NULL);samples<-reactiveVal(list())
  clear_samples<-function(){samples(list());updateSelectInput(session,"selected",choices=character(0))}
  observeEvent(input$generate,{
    means<-as.numeric(c(input$response_mean,input$nonresponse_mean));rate<-as.numeric(input$response_rate)/100;sig<-as.numeric(input$sigma)
    if(any(!is.finite(means))||!is.finite(rate)||rate<=0||rate>=1||!is.finite(sig)||sig<=0)return(showNotification("Enter finite means, a response rate from 1% to 99%, and a positive SD.",type="error"))
    nr<-round(population_size*rate);sizes<-c(nr,population_size-nr);values<-group<-numeric(0)
    for(g in 1:2){z<-rnorm(sizes[g]);y<-means[g]+sig*(z-mean(z))/sd(z);values<-c(values,y);group<-c(group,rep(g,sizes[g]))}
    pop<-data.frame(id=seq_len(population_size),value=values,group=group,x=group+runif(population_size,-.28,.28));attr(pop,"mean")<-mean(values);attr(pop,"sd")<-sd(values);attr(pop,"rate")<-rate
    population(pop);clear_samples()
  })
  observeEvent(input$take,{
    pop<-population();if(is.null(pop))return(showNotification("Generate a population first.",type="warning"));n<-as.integer(input$n);mu0<-as.numeric(input$mu0)
    if(is.na(n)||n<1||n>nrow(pop)||!is.finite(mu0))return(showNotification("Use a valid null mean and sample size.",type="error"))
    ids<-sample(pop$id,n);rid<-ids[pop$group[ids]==1];nid<-ids[pop$group[ids]==2];nr<-length(rid);h<-samples();k<-length(h)+1L
    if(nr){ybar<-mean(pop$value[rid]);se<-attr(pop,"sd")/sqrt(nr);z<-(ybar-mu0)/se}else{ybar<-z<-NA_real_}
    h[[k]]<-list(ids=ids,response_ids=rid,nonresponse_ids=nid,n_response=nr,mean=ybar,z=z,color=sample_color(k));samples(h);updateSelectInput(session,"selected",choices=setNames(seq_len(k),paste("Sample",seq_len(k))),selected=k)
    if(!nr)showNotification("This sample had no respondents, so no test was constructed.",type="warning")
  })
  observeEvent(input$clear,clear_samples());observeEvent(input$n,{if(length(samples()))clear_samples()},ignoreInit=TRUE)
  output$status<-renderUI({pop<-population();h<-samples();if(is.null(pop))return(tags$span("Choose settings and click ",strong("Generate Population"),"."));sel<-selected_index(input$selected,length(h));z_now<-if(!is.na(sel)&&h[[sel]]$n_response>0)(h[[sel]]$mean-as.numeric(input$mu0))/(attr(pop,"sd")/sqrt(h[[sel]]$n_response))else NA_real_;pv<-if(is.finite(z_now))p_value(z_now,input$alternative)else NA;alt<-c(left="<",right=">",two="≠")[input$alternative]
  HTML(sprintf("<b>Actual overall mean:</b> %.2f &nbsp; | &nbsp; H<sub>0</sub>: μ = %.2f vs H<sub>1</sub>: μ %s %.2f &nbsp; | &nbsp; tests use respondents only &nbsp; | &nbsp; <b>Samples:</b> %d%s",attr(pop,"mean"),input$mu0,alt,input$mu0,length(h),if(is.finite(pv))sprintf(" &nbsp; | &nbsp; <b>Selected p-value: %.4g</b>",pv)else""))})
  output$main_plot<-renderPlot({
    pop<-population();h<-samples();par0<-par(no.readonly=TRUE);on.exit(par(par0));layout(matrix(1:3,1),widths=c(35,32.5,32.5));par(mar=c(3.7,4.4,3.2,1))
    if(is.null(pop)){for(i in 1:3){plot.new();text(.5,.5,"Generate population",font=2)};return()}
    sel<-selected_index(input$selected,length(h));actual<-attr(pop,"mean");mu0<-as.numeric(input$mu0)
    validmeans<-if(length(h))vapply(h,function(x)x$mean,numeric(1))else numeric(0);validmeans<-validmeans[is.finite(validmeans)];resp_counts<-if(length(h))vapply(h,`[[`,integer(1),"n_response")else integer(0);ref_n<-if(length(resp_counts)&&any(resp_counts>0))median(resp_counts[resp_counts>0]) else max(1,round(as.integer(input$n)*attr(pop,"rate")))
    se<-attr(pop,"sd")/sqrt(ref_n);ylim<-range(c(pop$value,mu0+c(-4.5,4.5)*se,validmeans),finite=TRUE);ylim<-ylim+c(-1,1)*.04*diff(ylim)
    cols<-c("#0072B2","#D55E00");plot(pop$x,pop$value,pch=16,col=adjustcolor(cols[pop$group],.16),cex=.55,xlim=c(.55,2.45),ylim=ylim,xaxt="n",xlab="Response status",ylab="Observation",main="Fixed Population");axis(1,1:2,c("Response","No Response"));abline(h=actual,col="#009E73",lwd=4,lty=3);abline(h=mu0,lwd=2,lty=2)
    if(!is.na(sel)){it<-h[[sel]];if(length(it$response_ids))points(pop$x[it$response_ids],pop$value[it$response_ids],pch=16,col=it$color,cex=.9);if(length(it$nonresponse_ids))points(pop$x[it$nonresponse_ids],pop$value[it$nonresponse_ids],pch=1,col=it$color,lwd=1.4,cex=.9)}
    legend("topright",c(sprintf("Actual mean %.2f",actual),sprintf("Null mean %.2f",mu0),"Filled: used","Open: excluded"),col=c("#009E73","black","black","black"),lty=c(3,2,NA,NA),lwd=c(4,2,NA,NA),pch=c(NA,NA,16,1),bg="white",cex=.68)
    # The null curve uses the selected sample's respondent count; otherwise the typical count.
    nr<-if(!is.na(sel)&&h[[sel]]$n_response>0)h[[sel]]$n_response else ref_n;se<-attr(pop,"sd")/sqrt(nr);ng<-seq(mu0-4.5*se,mu0+4.5*se,length.out=900);nd<-dnorm(ng,mu0,se);xmax<-max(nd)*1.18
    plot(nd,ng,type="l",lwd=4,col="#0072B2",xlim=c(0,xmax),ylim=ylim,xlab="Density",ylab="Respondent sample mean",main="Null Distribution");abline(h=actual,col="#009E73",lwd=4,lty=3);abline(h=mu0,lty=2,lwd=2)
    if(length(h)){ok<-which(vapply(h,function(x)is.finite(x$mean),logical(1)));if(length(ok)){m<-vapply(h[ok],`[[`,numeric(1),"mean");cs<-vapply(h[ok],`[[`,character(1),"color");points(rep(xmax*.035,length(ok)),m,pch=21,bg=cs,col="white",cex=1.35)};if(!is.na(sel)&&is.finite(h[[sel]]$mean))points(xmax*.035,h[[sel]]$mean,pch=21,bg=h[[sel]]$color,col="black",lwd=2,cex=1.9)}
    plot(NA,xlim=c(0,xmax),ylim=ylim,xlab="Density",ylab="Respondent sample mean",main="Selected P-value");abline(h=actual,col="#009E73",lwd=4,lty=3);abline(h=mu0,lty=2,lwd=2)
    if(is.na(sel)||h[[sel]]$n_response==0){lines(nd,ng,lwd=4,col="#0072B2");text(xmax*.5,mu0-2*se,if(is.na(sel))"Take a sample" else "No respondents in this sample",font=2)}else{it<-h[[sel]];obs<-it$mean;d<-abs(obs-mu0);rr<-switch(input$alternative,left=list(ng<=obs),right=list(ng>=obs),two=list(ng<=mu0-d,ng>=mu0+d));for(r in rr)if(any(r))polygon(c(nd[r],rep(0,sum(r))),c(ng[r],rev(ng[r])),col=adjustcolor(it$color,.42),border=NA);lines(nd,ng,lwd=4,col="#0072B2");abline(h=obs,col=it$color,lwd=3);z_now<-(obs-mu0)/(attr(pop,"sd")/sqrt(it$n_response));pv<-p_value(z_now,input$alternative);legend("topright",sprintf("p-value = %.4g",pv),text.col=it$color,text.font=2,cex=1.35,bg="white",box.col=it$color);legend("bottomright",c(sprintf("Sample %d",sel),sprintf("respondents = %d",it$n_response),sprintf("mean = %.3f",obs),sprintf("Z = %.3f",z_now)),bg="white",cex=.74)};box(col="gray55")
  },res=105)
}
shinyApp(ui,server)
