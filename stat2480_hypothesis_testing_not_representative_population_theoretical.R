library(shiny)

sample_color <- function(k) hcl(h=(k*137.508)%%360,c=72,l=55)
p_value <- function(z,a) switch(a,left=pnorm(z),right=pnorm(z,lower.tail=FALSE),two=2*pnorm(-abs(z)))
selected_index <- function(x,n){i<-suppressWarnings(as.integer(x));if(length(i)!=1||is.na(i)||i<1||i>n)NA_integer_ else i}

ui <- fluidPage(
  tags$head(tags$style(HTML("
    html,body{height:100%;overflow:hidden}body{background:#f7f9fc}.container-fluid{padding:7px 14px}h2{margin:1px 0 6px;font-size:22px}
    .controls{display:flex;align-items:end;gap:6px;flex-wrap:wrap;padding:7px 10px;background:white;border-radius:10px;box-shadow:0 1px 5px #0002}.controls .form-group{margin-bottom:0}.controls .form-control{width:108px}.wide .form-control{width:180px}.controls .btn{min-width:105px;font-weight:600}
    .info{margin-top:6px;padding:6px 10px;background:#eaf3fb;border-left:5px solid #0072B2;border-radius:8px}#main_plot{margin-top:2px}@media(max-width:1100px){h2{font-size:18px}.controls{gap:3px}.controls .form-control{width:87px}.wide .form-control{width:145px}.controls .btn{min-width:90px}.info{font-size:12px}}
  "))),
  h2("Hypothesis Testing from Theoretical Subpopulations"),
  div(class="controls",
      numericInput("mu1","Distribution 1 mean",40,step=1),numericInput("mu2","Distribution 2 mean",50,step=1),numericInput("mu3","Distribution 3 mean",60,step=1),
      numericInput("sigma","Known within SD",10,min=.01,step=1),numericInput("mu0","Null mean",50,step=1),numericInput("n","Sample n",30,min=1,max=10000,step=1),
      div(class="wide",selectInput("alternative","Alternative",c("Left-tailed"="left","Right-tailed"="right","Two-tailed"="two"),"two")),
      div(class="wide",checkboxGroupInput("panels","Eligible distributions",c("1"="1","2"="2","3"="3"),selected=c("1","2","3"),inline=TRUE)),
      div(class="wide",selectInput("selected","Selected sample",character(0))),
      actionButton("take","Take Sample",class="btn-success"),actionButton("clear","Clear",class="btn-warning")
  ),
  div(class="info",uiOutput("status")),plotOutput("main_plot",height="calc(100vh - 175px)")
)

server <- function(input,output,session){
  samples<-reactiveVal(list())
  clear_samples<-function(){samples(list());updateSelectInput(session,"selected",choices=character(0))}
  settings<-reactive({list(mus=as.numeric(c(input$mu1,input$mu2,input$mu3)),sigma=as.numeric(input$sigma),mu0=as.numeric(input$mu0),n=as.integer(input$n),panels=as.integer(input$panels))})
  valid<-function(s) all(is.finite(s$mus))&&is.finite(s$sigma)&&s$sigma>0&&is.finite(s$mu0)&&!is.na(s$n)&&s$n>=1&&s$n<=10000&&length(s$panels)>0
  mixture_moments<-function(s){m<-mean(s$mus);sd<-sqrt(s$sigma^2+mean((s$mus-m)^2));c(mean=m,sd=sd)}
  observeEvent(list(input$mu1,input$mu2,input$mu3,input$sigma,input$n,input$panels),{if(length(samples()))clear_samples()},ignoreInit=TRUE)
  observeEvent(input$take,{
    s<-settings();if(!valid(s))return(showNotification("Use finite means, a positive SD, 1 ≤ n ≤ 10,000, and select a distribution.",type="error"))
    # sample.int avoids sample()'s special behavior when exactly one
    # numerically named distribution is selected (for example, sample(3, n)).
    panel_positions<-sample.int(length(s$panels),size=s$n,replace=TRUE)
    groups<-s$panels[panel_positions];values<-rnorm(s$n,s$mus[groups],s$sigma);mom<-mixture_moments(s);ybar<-mean(values);se<-mom["sd"]/sqrt(s$n);z<-(ybar-s$mu0)/se
    h<-samples();k<-length(h)+1L;h[[k]]<-list(values=values,groups=groups,jitter=runif(s$n),mean=ybar,z=as.numeric(z),color=sample_color(k));samples(h)
    updateSelectInput(session,"selected",choices=setNames(seq_len(k),paste("Sample",seq_len(k))),selected=k)
  })
  observeEvent(input$clear,clear_samples())
  output$status<-renderUI({s<-settings();if(!valid(s))return(tags$span("Enter valid population and sampling settings."));mom<-mixture_moments(s);h<-samples();sel<-selected_index(input$selected,length(h));z_now<-if(!is.na(sel))(h[[sel]]$mean-s$mu0)/(mom["sd"]/sqrt(s$n))else NA_real_;pv<-if(is.finite(z_now))p_value(z_now,input$alternative)else NA;alt<-c(left="<",right=">",two="≠")[input$alternative]
  HTML(sprintf("<b>Equal-weight mixture mean:</b> %.2f; <b>known SD:</b> %.2f &nbsp; | &nbsp; H<sub>0</sub>: μ = %.2f vs H<sub>1</sub>: μ %s %.2f &nbsp; | &nbsp; <b>Samples:</b> %d%s",mom["mean"],mom["sd"],s$mu0,alt,s$mu0,length(h),if(is.finite(pv))sprintf(" &nbsp; | &nbsp; <b>Selected p-value: %.4g</b>",pv)else""))})
  output$main_plot<-renderPlot({
    s<-settings();h<-samples();par0<-par(no.readonly=TRUE);on.exit(par(par0));layout(matrix(1:3,1),widths=c(35,32.5,32.5));par(mar=c(3.7,4.4,3.2,1))
    if(!valid(s)){for(i in 1:3){plot.new();text(.5,.5,"Enter valid settings",font=2)};return()}
    mom<-mixture_moments(s);actual<-mom["mean"];nullse<-mom["sd"]/sqrt(s$n);sel<-selected_index(input$selected,length(h))
    means<-if(length(h))vapply(h,`[[`,numeric(1),"mean")else numeric(0);samplevals<-if(!is.na(sel))h[[sel]]$values else numeric(0)
    ylim<-range(c(as.vector(outer(s$mus,c(-4.2,4.2)*s$sigma,"+")),s$mu0+c(-4.5,4.5)*nullse,means,samplevals),finite=TRUE);ylim<-ylim+c(-1,1)*.035*diff(ylim)
    grid<-seq(ylim[1],ylim[2],length.out=1000);dens<-sapply(s$mus,function(m)dnorm(grid,m,s$sigma));mx<-max(dens);cols<-c("#0072B2","#D55E00","#009E73")
    plot(NA,xlim=c(.55,3.48),ylim=ylim,xaxt="n",xlab="Theoretical subpopulations",ylab="Observation",main="Population Mixture");axis(1,1:3,paste("Distribution",1:3))
    for(g in 1:3)lines(g+dens[,g]/mx*.34,grid,lwd=4,col=cols[g]);abline(h=actual,col="#009E73",lwd=4,lty=3);abline(h=s$mu0,lwd=2,lty=2)
    if(!is.na(sel)){it<-h[[sel]];points(it$groups-.25+.10*it$jitter,it$values,pch=16,col=adjustcolor(it$color,.6),cex=if(s$n<200).8 else .45)}
    legend("topright",c(sprintf("Mixture mean %.2f",actual),sprintf("Null mean %.2f",s$mu0)),col=c("#009E73","black"),lty=c(3,2),lwd=c(4,2),bg="white",cex=.72)
    ng<-seq(s$mu0-4.5*nullse,s$mu0+4.5*nullse,length.out=900);nd<-dnorm(ng,s$mu0,nullse);xmax<-max(nd)*1.18
    plot(nd,ng,type="l",lwd=4,col="#0072B2",xlim=c(0,xmax),ylim=ylim,xlab="Density",ylab=expression(bar(Y)),main="Null Distribution");abline(h=actual,col="#009E73",lwd=4,lty=3);abline(h=s$mu0,lty=2,lwd=2)
    if(length(h)){cs<-vapply(h,`[[`,character(1),"color");points(rep(xmax*.035,length(h)),means,pch=21,bg=cs,col="white",cex=1.35);if(!is.na(sel))points(xmax*.035,means[sel],pch=21,bg=h[[sel]]$color,col="black",lwd=2,cex=1.9)}
    plot(NA,xlim=c(0,xmax),ylim=ylim,xlab="Density",ylab=expression(bar(Y)),main="Selected P-value");abline(h=actual,col="#009E73",lwd=4,lty=3);abline(h=s$mu0,lty=2,lwd=2)
    if(is.na(sel)){lines(nd,ng,lwd=4,col="#0072B2");text(xmax*.5,s$mu0-2*nullse,"Take a sample",font=2)}else{it<-h[[sel]];obs<-it$mean;d<-abs(obs-s$mu0);rr<-switch(input$alternative,left=list(ng<=obs),right=list(ng>=obs),two=list(ng<=s$mu0-d,ng>=s$mu0+d));for(r in rr)if(any(r))polygon(c(nd[r],rep(0,sum(r))),c(ng[r],rev(ng[r])),col=adjustcolor(it$color,.42),border=NA);lines(nd,ng,lwd=4,col="#0072B2");abline(h=obs,col=it$color,lwd=3);z_now<-(obs-s$mu0)/nullse;pv<-p_value(z_now,input$alternative);legend("topright",sprintf("p-value = %.4g",pv),text.col=it$color,text.font=2,cex=1.35,bg="white",box.col=it$color);legend("bottomright",c(sprintf("Sample %d",sel),sprintf("mean = %.3f",obs),sprintf("Z = %.3f",z_now)),bg="white",cex=.76)};box(col="gray55")
  },res=105)
}
shinyApp(ui,server)
