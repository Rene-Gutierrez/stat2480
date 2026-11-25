library(shiny)

population_size<-5000L
sample_color<-function(k)hcl(h=(k*137.508)%%360,c=72,l=55)
p_value<-function(z,a)switch(a,left=pnorm(z),right=pnorm(z,lower.tail=FALSE),two=2*pnorm(-abs(z)))
selected_index<-function(x,n){i<-suppressWarnings(as.integer(x));if(length(i)!=1||is.na(i)||i<1||i>n)NA_integer_ else i}
distribution_labels<-c(normal="Normal",uniform="Uniform",exponential="Exponential",gamma="Gamma (shape = 2)",lognormal="Lognormal",beta="Beta (2, 5)",bimodal="Bimodal Normal mixture")
draw_base<-function(f,n)switch(f,normal=rnorm(n),uniform=runif(n),exponential=rexp(n),gamma=rgamma(n,2),lognormal=rlnorm(n,0,.85),beta=rbeta(n,2,5),bimodal={g<-rbinom(n,1,.5);rnorm(n,ifelse(g==0,-2.2,2.2),.75)},rnorm(n))

ui<-fluidPage(
  tags$head(tags$style(HTML("
    html,body{height:100%;overflow:hidden}body{background:#f7f9fc}.container-fluid{padding:7px 14px}h2{margin:1px 0 6px;font-size:22px}.controls{display:flex;align-items:end;gap:7px;flex-wrap:wrap;padding:7px 10px;background:white;border-radius:10px;box-shadow:0 1px 5px #0002}.controls .form-group{margin-bottom:0}.controls .form-control{width:112px}.wide .form-control{width:180px}.controls .btn{min-width:108px;font-weight:600}.info{margin-top:6px;padding:6px 10px;background:#eaf3fb;border-left:5px solid #0072B2;border-radius:8px}#main_plot{margin-top:2px}@media(max-width:1100px){h2{font-size:18px}.controls{gap:3px}.controls .form-control{width:88px}.wide .form-control{width:145px}.controls .btn{min-width:90px}.info{font-size:12px}}
  "))),
  h2("Hypothesis Testing Under Assumed Normality — Fixed Population"),
  div(class="controls",div(class="wide",selectInput("distribution","Population distribution",setNames(names(distribution_labels),distribution_labels))),numericInput("mu","Population mean",50,step=1),numericInput("sigma","Known population SD",10,min=.01,step=1),numericInput("mu0","Null mean",50,step=1),numericInput("n","Sample n",30,min=1,max=population_size,step=1),div(class="wide",selectInput("alternative","Alternative",c("Left-tailed"="left","Right-tailed"="right","Two-tailed"="two"),"two")),div(class="wide",selectInput("selected","Selected sample",character(0))),actionButton("generate","Generate Population",class="btn-primary"),actionButton("take","Take Sample",class="btn-success"),actionButton("clear","Clear",class="btn-warning")),
  div(class="info",uiOutput("status")),plotOutput("main_plot",height="calc(100vh - 175px)")
)

server<-function(input,output,session){
  population<-reactiveVal(NULL);samples<-reactiveVal(list())
  clear_samples<-function(){samples(list());updateSelectInput(session,"selected",choices=character(0))}
  observeEvent(input$generate,{
    mu<-as.numeric(input$mu);sig<-as.numeric(input$sigma);fam<-input$distribution
    if(!fam%in%names(distribution_labels)||!is.finite(mu)||!is.finite(sig)||sig<=0)return(showNotification("Choose a distribution, finite mean, and positive SD.",type="error"))
    z<-draw_base(fam,population_size);values<-mu+sig*(z-mean(z))/sd(z);pop<-data.frame(id=seq_len(population_size),value=values,x=1+runif(population_size,-.34,.34));attr(pop,"mean")<-mean(values);attr(pop,"sd")<-sd(values);attr(pop,"label")<-unname(distribution_labels[fam]);population(pop);clear_samples()
  })
  observeEvent(input$take,{
    pop<-population();if(is.null(pop))return(showNotification("Generate a population first.",type="warning"));n<-as.integer(input$n);mu0<-as.numeric(input$mu0)
    if(is.na(n)||n<1||n>nrow(pop)||!is.finite(mu0))return(showNotification("Use a valid null mean and sample size.",type="error"))
    ids<-sample(pop$id,n);ybar<-mean(pop$value[ids]);se<-attr(pop,"sd")/sqrt(n);z<-(ybar-mu0)/se;h<-samples();k<-length(h)+1L;h[[k]]<-list(ids=ids,mean=ybar,z=z,color=sample_color(k));samples(h);updateSelectInput(session,"selected",choices=setNames(seq_len(k),paste("Sample",seq_len(k))),selected=k)
  })
  observeEvent(input$clear,clear_samples());observeEvent(input$n,{if(length(samples()))clear_samples()},ignoreInit=TRUE)
  output$status<-renderUI({pop<-population();h<-samples();if(is.null(pop))return(tags$span("Choose settings and click ",strong("Generate Population"),"."));sel<-selected_index(input$selected,length(h));z_now<-if(!is.na(sel))(h[[sel]]$mean-as.numeric(input$mu0))/(attr(pop,"sd")/sqrt(length(h[[sel]]$ids)))else NA_real_;pv<-if(is.finite(z_now))p_value(z_now,input$alternative)else NA;alt<-c(left="<",right=">",two="≠")[input$alternative]
  HTML(sprintf("<b>%s fixed population:</b> mean %.2f; known SD %.2f &nbsp; | &nbsp; H<sub>0</sub>: μ = %.2f vs H<sub>1</sub>: μ %s %.2f &nbsp; | &nbsp; <b>Samples:</b> %d%s",attr(pop,"label"),attr(pop,"mean"),attr(pop,"sd"),input$mu0,alt,input$mu0,length(h),if(is.finite(pv))sprintf(" &nbsp; | &nbsp; <b>Selected p-value: %.4g</b>",pv)else""))})
  output$main_plot<-renderPlot({
    pop<-population();h<-samples();par0<-par(no.readonly=TRUE);on.exit(par(par0));layout(matrix(1:3,1),widths=c(35,32.5,32.5));par(mar=c(3.7,4.4,3.2,1))
    if(is.null(pop)){for(i in 1:3){plot.new();text(.5,.5,"Generate population",font=2)};return()}
    sel<-selected_index(input$selected,length(h));actual<-attr(pop,"mean");mu0<-as.numeric(input$mu0);se<-attr(pop,"sd")/sqrt(max(1,as.integer(input$n)));means<-if(length(h))vapply(h,`[[`,numeric(1),"mean")else numeric(0)
    ylim<-range(c(pop$value,mu0+c(-4.5,4.5)*se,means),finite=TRUE);ylim<-ylim+c(-1,1)*.04*diff(ylim)
    plot(pop$x,pop$value,pch=16,col=adjustcolor("gray30",.18),cex=.6,xlim=c(.58,1.42),ylim=ylim,xaxt="n",xlab="Population observations",ylab="Observation",main=paste("Fixed",attr(pop,"label"),"Population"));abline(h=actual,col="#009E73",lwd=4,lty=3);abline(h=mu0,lwd=2,lty=2)
    if(!is.na(sel)){it<-h[[sel]];points(pop$x[it$ids],pop$value[it$ids],pch=16,col=it$color,cex=.9)};legend("topright",c(sprintf("Actual mean %.2f",actual),sprintf("Null mean %.2f",mu0)),col=c("#009E73","black"),lty=c(3,2),lwd=c(4,2),bg="white",cex=.72)
    ng<-seq(mu0-4.5*se,mu0+4.5*se,length.out=900);nd<-dnorm(ng,mu0,se);xmax<-max(nd)*1.18
    plot(nd,ng,type="l",lwd=4,col="#0072B2",xlim=c(0,xmax),ylim=ylim,xlab="Normal reference density",ylab=expression(bar(Y)),main="Null Distribution");abline(h=actual,col="#009E73",lwd=4,lty=3);abline(h=mu0,lty=2,lwd=2)
    if(length(h)){cs<-vapply(h,`[[`,character(1),"color");points(rep(xmax*.035,length(h)),means,pch=21,bg=cs,col="white",cex=1.35);if(!is.na(sel))points(xmax*.035,means[sel],pch=21,bg=h[[sel]]$color,col="black",lwd=2,cex=1.9)}
    plot(NA,xlim=c(0,xmax),ylim=ylim,xlab="Normal reference density",ylab=expression(bar(Y)),main="Selected P-value");abline(h=actual,col="#009E73",lwd=4,lty=3);abline(h=mu0,lty=2,lwd=2)
    if(is.na(sel)){lines(nd,ng,lwd=4,col="#0072B2");text(xmax*.5,mu0-2*se,"Take a sample",font=2)}else{it<-h[[sel]];obs<-it$mean;d<-abs(obs-mu0);rr<-switch(input$alternative,left=list(ng<=obs),right=list(ng>=obs),two=list(ng<=mu0-d,ng>=mu0+d));for(r in rr)if(any(r))polygon(c(nd[r],rep(0,sum(r))),c(ng[r],rev(ng[r])),col=adjustcolor(it$color,.42),border=NA);lines(nd,ng,lwd=4,col="#0072B2");abline(h=obs,col=it$color,lwd=3);z_now<-(obs-mu0)/(attr(pop,"sd")/sqrt(length(it$ids)));pv<-p_value(z_now,input$alternative);legend("topright",sprintf("p-value = %.4g",pv),text.col=it$color,text.font=2,cex=1.35,bg="white",box.col=it$color);legend("bottomright",c(sprintf("Sample %d",sel),sprintf("mean = %.3f",obs),sprintf("Z = %.3f",z_now)),bg="white",cex=.76)};box(col="gray55")
  },res=105)
}
shinyApp(ui,server)
