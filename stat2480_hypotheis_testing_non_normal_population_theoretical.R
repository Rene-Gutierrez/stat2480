library(shiny)

sample_color<-function(k)hcl(h=(k*137.508)%%360,c=72,l=55)
p_value<-function(z,a)switch(a,left=pnorm(z),right=pnorm(z,lower.tail=FALSE),two=2*pnorm(-abs(z)))
selected_index<-function(x,n){i<-suppressWarnings(as.integer(x));if(length(i)!=1||is.na(i)||i<1||i>n)NA_integer_ else i}
distribution_labels<-c(normal="Normal",uniform="Uniform",exponential="Exponential",gamma="Gamma (shape = 2)",lognormal="Lognormal",beta="Beta (2, 5)",bimodal="Bimodal Normal mixture")
base_moments<-function(f)switch(f,normal=c(mean=0,sd=1),uniform=c(mean=.5,sd=1/sqrt(12)),exponential=c(mean=1,sd=1),gamma=c(mean=2,sd=sqrt(2)),lognormal={s<-.85;c(mean=exp(s^2/2),sd=sqrt((exp(s^2)-1)*exp(s^2)))},beta=c(mean=2/7,sd=sqrt(10/392)),bimodal=c(mean=0,sd=sqrt(2.2^2+.75^2)),c(mean=0,sd=1))
draw_base<-function(f,n)switch(f,normal=rnorm(n),uniform=runif(n),exponential=rexp(n),gamma=rgamma(n,2),lognormal=rlnorm(n,0,.85),beta=rbeta(n,2,5),bimodal={g<-rbinom(n,1,.5);rnorm(n,ifelse(g==0,-2.2,2.2),.75)},rnorm(n))
base_density<-function(f,x)switch(f,normal=dnorm(x),uniform=dunif(x),exponential=dexp(x),gamma=dgamma(x,2),lognormal=dlnorm(x,0,.85),beta=dbeta(x,2,5),bimodal=.5*dnorm(x,-2.2,.75)+.5*dnorm(x,2.2,.75),dnorm(x))
draw_population<-function(f,n,mu,sig){m<-base_moments(f);mu+sig*(draw_base(f,n)-m["mean"])/m["sd"]}
population_density<-function(y,f,mu,sig){m<-base_moments(f);z<-m["mean"]+m["sd"]*(y-mu)/sig;as.numeric(m["sd"]/sig)*base_density(f,z)}
base_range<-function(f)switch(f,normal=c(-4.2,4.2),uniform=c(0,1),exponential=c(0,qexp(.9995)),gamma=c(0,qgamma(.9995,2)),lognormal=c(0,qlnorm(.9995,0,.85)),beta=c(0,1),bimodal=c(-5.5,5.5),c(-4.2,4.2))

ui<-fluidPage(
  tags$head(tags$style(HTML("
    html,body{height:100%;overflow:hidden}body{background:#f7f9fc}.container-fluid{padding:7px 14px}h2{margin:1px 0 6px;font-size:22px}.controls{display:flex;align-items:end;gap:7px;flex-wrap:wrap;padding:7px 10px;background:white;border-radius:10px;box-shadow:0 1px 5px #0002}.controls .form-group{margin-bottom:0}.controls .form-control{width:112px}.wide .form-control{width:180px}.controls .btn{min-width:108px;font-weight:600}.info{margin-top:6px;padding:6px 10px;background:#eaf3fb;border-left:5px solid #0072B2;border-radius:8px}#main_plot{margin-top:2px}@media(max-width:1100px){h2{font-size:18px}.controls{gap:3px}.controls .form-control{width:88px}.wide .form-control{width:145px}.controls .btn{min-width:90px}.info{font-size:12px}}
  "))),
  h2("Hypothesis Testing Under Assumed Normality — Theoretical Population"),
  div(class="controls",div(class="wide",selectInput("distribution","Population distribution",setNames(names(distribution_labels),distribution_labels))),numericInput("mu","Population mean",50,step=1),numericInput("sigma","Known population SD",10,min=.01,step=1),numericInput("mu0","Null mean",50,step=1),numericInput("n","Sample n",30,min=1,max=10000,step=1),div(class="wide",selectInput("alternative","Alternative",c("Left-tailed"="left","Right-tailed"="right","Two-tailed"="two"),"two")),div(class="wide",selectInput("selected","Selected sample",character(0))),actionButton("take","Take Sample",class="btn-success"),actionButton("clear","Clear",class="btn-warning")),
  div(class="info",uiOutput("status")),plotOutput("main_plot",height="calc(100vh - 175px)")
)

server<-function(input,output,session){
  samples<-reactiveVal(list());clear_samples<-function(){samples(list());updateSelectInput(session,"selected",choices=character(0))}
  settings<-reactive({list(f=input$distribution,mu=as.numeric(input$mu),sig=as.numeric(input$sigma),mu0=as.numeric(input$mu0),n=as.integer(input$n))})
  valid<-function(s)s$f%in%names(distribution_labels)&&is.finite(s$mu)&&is.finite(s$sig)&&s$sig>0&&is.finite(s$mu0)&&!is.na(s$n)&&s$n>=1&&s$n<=10000
  observeEvent(list(input$distribution,input$mu,input$sigma,input$n),{if(length(samples()))clear_samples()},ignoreInit=TRUE)
  observeEvent(input$take,{
    s<-settings();if(!valid(s))return(showNotification("Choose a distribution, finite parameters, a positive SD, and 1 ≤ n ≤ 10,000.",type="error"))
    values<-draw_population(s$f,s$n,s$mu,s$sig);ybar<-mean(values);se<-s$sig/sqrt(s$n);z<-(ybar-s$mu0)/se;h<-samples();k<-length(h)+1L;h[[k]]<-list(values=values,jitter=runif(s$n),mean=ybar,z=z,color=sample_color(k));samples(h);updateSelectInput(session,"selected",choices=setNames(seq_len(k),paste("Sample",seq_len(k))),selected=k)
  })
  observeEvent(input$clear,clear_samples())
  output$status<-renderUI({s<-settings();if(!valid(s))return(tags$span("Enter valid population and sampling settings."));h<-samples();sel<-selected_index(input$selected,length(h));z_now<-if(!is.na(sel))(h[[sel]]$mean-s$mu0)/(s$sig/sqrt(s$n))else NA_real_;pv<-if(is.finite(z_now))p_value(z_now,input$alternative)else NA;alt<-c(left="<",right=">",two="≠")[input$alternative]
  HTML(sprintf("<b>%s theoretical population:</b> mean %.2f; known SD %.2f &nbsp; | &nbsp; H<sub>0</sub>: μ = %.2f vs H<sub>1</sub>: μ %s %.2f &nbsp; | &nbsp; <b>Samples:</b> %d%s",unname(distribution_labels[s$f]),s$mu,s$sig,s$mu0,alt,s$mu0,length(h),if(is.finite(pv))sprintf(" &nbsp; | &nbsp; <b>Selected p-value: %.4g</b>",pv)else""))})
  output$main_plot<-renderPlot({
    s<-settings();h<-samples();par0<-par(no.readonly=TRUE);on.exit(par(par0));layout(matrix(1:3,1),widths=c(35,32.5,32.5));par(mar=c(3.7,4.4,3.2,1))
    if(!valid(s)){for(i in 1:3){plot.new();text(.5,.5,"Enter valid settings",font=2)};return()}
    sel<-selected_index(input$selected,length(h));means<-if(length(h))vapply(h,`[[`,numeric(1),"mean")else numeric(0);samplevals<-if(!is.na(sel))h[[sel]]$values else numeric(0);se<-s$sig/sqrt(s$n)
    bm<-base_moments(s$f);br<-base_range(s$f);population_limits<-s$mu+s$sig*(br-bm["mean"])/bm["sd"];ylim<-range(c(population_limits,s$mu0+c(-4.5,4.5)*se,means,samplevals),finite=TRUE);ylim<-ylim+c(-1,1)*.035*diff(ylim)
    pg<-seq(ylim[1],ylim[2],length.out=1200);pd<-population_density(pg,s$f,s$mu,s$sig);pmx<-max(pd,na.rm=TRUE);plot(pd,pg,type="l",lwd=4,col="#0072B2",xlim=c(0,pmx*1.2),ylim=ylim,xlab="Density",ylab="Observation",main=paste("Theoretical",unname(distribution_labels[s$f]),"Population"));abline(h=s$mu,col="#009E73",lwd=4,lty=3);abline(h=s$mu0,lwd=2,lty=2)
    if(!is.na(sel)){it<-h[[sel]];points(pmx*(.018+.075*it$jitter),it$values,pch=16,col=adjustcolor(it$color,.58),cex=if(s$n<=100).85 else if(s$n<=1000).55 else .35);points(pmx*.055,it$mean,pch=21,bg=it$color,col="black",cex=1.7)}
    legend("topright",c(sprintf("Population mean %.2f",s$mu),sprintf("Null mean %.2f",s$mu0)),col=c("#009E73","black"),lty=c(3,2),lwd=c(4,2),bg="white",cex=.72)
    ng<-seq(s$mu0-4.5*se,s$mu0+4.5*se,length.out=900);nd<-dnorm(ng,s$mu0,se);xmax<-max(nd)*1.18
    plot(nd,ng,type="l",lwd=4,col="#0072B2",xlim=c(0,xmax),ylim=ylim,xlab="Normal reference density",ylab=expression(bar(Y)),main="Null Distribution");abline(h=s$mu,col="#009E73",lwd=4,lty=3);abline(h=s$mu0,lty=2,lwd=2)
    if(length(h)){cs<-vapply(h,`[[`,character(1),"color");points(rep(xmax*.035,length(h)),means,pch=21,bg=cs,col="white",cex=1.35);if(!is.na(sel))points(xmax*.035,means[sel],pch=21,bg=h[[sel]]$color,col="black",lwd=2,cex=1.9)}
    plot(NA,xlim=c(0,xmax),ylim=ylim,xlab="Normal reference density",ylab=expression(bar(Y)),main="Selected P-value");abline(h=s$mu,col="#009E73",lwd=4,lty=3);abline(h=s$mu0,lty=2,lwd=2)
    if(is.na(sel)){lines(nd,ng,lwd=4,col="#0072B2");text(xmax*.5,s$mu0-2*se,"Take a sample",font=2)}else{it<-h[[sel]];obs<-it$mean;d<-abs(obs-s$mu0);rr<-switch(input$alternative,left=list(ng<=obs),right=list(ng>=obs),two=list(ng<=s$mu0-d,ng>=s$mu0+d));for(r in rr)if(any(r))polygon(c(nd[r],rep(0,sum(r))),c(ng[r],rev(ng[r])),col=adjustcolor(it$color,.42),border=NA);lines(nd,ng,lwd=4,col="#0072B2");abline(h=obs,col=it$color,lwd=3);z_now<-(obs-s$mu0)/se;pv<-p_value(z_now,input$alternative);legend("topright",sprintf("p-value = %.4g",pv),text.col=it$color,text.font=2,cex=1.35,bg="white",box.col=it$color);legend("bottomright",c(sprintf("Sample %d",sel),sprintf("mean = %.3f",obs),sprintf("Z = %.3f",z_now)),bg="white",cex=.76)};box(col="gray55")
  },res=105)
}
shinyApp(ui,server)
