library(shiny)

panel_size <- 2000L
population_size <- 3L * panel_size
sample_color <- function(k) hcl(h = (k * 137.508) %% 360, c = 72, l = 55)

p_value <- function(z, alternative) {
  switch(alternative, left = pnorm(z), right = pnorm(z, lower.tail = FALSE),
         two = 2 * pnorm(-abs(z)))
}
selected_index <- function(x,n){i<-suppressWarnings(as.integer(x));if(length(i)!=1||is.na(i)||i<1||i>n)NA_integer_ else i}

ui <- fluidPage(
  tags$head(tags$style(HTML("
    html, body {height:100%; overflow:hidden} body{background:#f7f9fc}
    .container-fluid{padding:7px 14px} h2{margin:1px 0 6px;font-size:22px}
    .controls{display:flex;align-items:end;gap:6px;flex-wrap:wrap;padding:7px 10px;background:white;border-radius:10px;box-shadow:0 1px 5px #0002}
    .controls .form-group{margin-bottom:0}.controls .form-control{width:108px}.controls .btn{min-width:108px;font-weight:600}
    .wide .form-control{width:180px}.info{margin-top:6px;padding:6px 10px;background:#eaf3fb;border-left:5px solid #0072B2;border-radius:8px}
    #main_plot{margin-top:2px}@media(max-width:1100px){h2{font-size:18px}.controls{gap:3px}.controls .form-control{width:87px}.wide .form-control{width:145px}.controls .btn{min-width:91px}.info{font-size:12px}}
  "))),
  h2("Hypothesis Testing and Incomplete Population Sampling"),
  div(class="controls",
      numericInput("mu1","Panel 1 mean",40,step=1),
      numericInput("mu2","Panel 2 mean",50,step=1),
      numericInput("mu3","Panel 3 mean",60,step=1),
      numericInput("sigma","Within SD",10,min=.01,step=1),
      numericInput("mu0","Null mean",50,step=1),
      numericInput("n","Sample n",30,min=1,max=population_size,step=1),
      div(class="wide",selectInput("alternative","Alternative",c("Left-tailed"="left","Right-tailed"="right","Two-tailed"="two"),"two")),
      div(class="wide",checkboxGroupInput("panels","Eligible panels",c("1"="1","2"="2","3"="3"),selected=c("1","2","3"),inline=TRUE)),
      div(class="wide",selectInput("selected","Selected sample",character(0))),
      actionButton("generate","Generate Population",class="btn-primary"),
      actionButton("take","Take Sample",class="btn-success"),
      actionButton("clear","Clear",class="btn-warning")
  ),
  div(class="info",uiOutput("status")),
  plotOutput("main_plot",height="calc(100vh - 175px)")
)

server <- function(input, output, session) {
  population <- reactiveVal(NULL)
  samples <- reactiveVal(list())
  
  clear_samples <- function() {
    samples(list())
    updateSelectInput(session,"selected",choices=character(0))
  }
  
  observeEvent(input$generate, {
    mus <- as.numeric(c(input$mu1,input$mu2,input$mu3)); sig <- as.numeric(input$sigma)
    if (any(!is.finite(mus)) || !is.finite(sig) || sig <= 0) return(showNotification("Enter finite means and a positive SD.",type="error"))
    values <- groups <- numeric(0)
    for (g in 1:3) {
      z <- rnorm(panel_size); y <- mus[g] + sig * (z-mean(z))/sd(z)
      values <- c(values,y); groups <- c(groups,rep(g,panel_size))
    }
    pop <- data.frame(id=seq_len(population_size),value=values,group=groups,x=groups+runif(population_size,-.28,.28))
    attr(pop,"mean") <- mean(values); attr(pop,"sd") <- sd(values)
    population(pop); clear_samples()
  })
  
  observeEvent(input$take, {
    pop <- population(); if (is.null(pop)) return(showNotification("Generate a population first.",type="warning"))
    n <- as.integer(input$n); eligible <- as.integer(input$panels); mu0 <- as.numeric(input$mu0)
    pool <- which(pop$group %in% eligible)
    if (!length(eligible) || is.na(n) || n < 1 || n > length(pool) || !is.finite(mu0)) return(showNotification("Select panels and use a valid null mean and sample size.",type="error"))
    ids <- sample(pool,n); ybar <- mean(pop$value[ids]); se <- attr(pop,"sd")/sqrt(n); z <- (ybar-mu0)/se
    h <- samples(); k <- length(h)+1L
    h[[k]] <- list(ids=ids,mean=ybar,z=z,color=sample_color(k),panels=eligible)
    samples(h); updateSelectInput(session,"selected",choices=setNames(seq_len(k),paste("Sample",seq_len(k))),selected=k)
  })
  
  observeEvent(input$clear,clear_samples())
  observeEvent(list(input$n,input$panels),{if(length(samples())) clear_samples()},ignoreInit=TRUE)
  
  output$status <- renderUI({
    pop <- population(); h <- samples(); alt <- c(left="<",right=">",two="≠")[input$alternative]
    if(is.null(pop)) return(tags$span("Choose settings and click ",strong("Generate Population"),"."))
    sel <- selected_index(input$selected,length(h)); z_now <- if(!is.na(sel))(h[[sel]]$mean-as.numeric(input$mu0))/(attr(pop,"sd")/sqrt(length(h[[sel]]$ids))) else NA_real_; pv <- if(is.finite(z_now)) p_value(z_now,input$alternative) else NA
    HTML(sprintf("<b>Actual overall mean:</b> %.2f &nbsp; | &nbsp; <b>Test:</b> H<sub>0</sub>: μ = %.2f vs H<sub>1</sub>: μ %s %.2f &nbsp; | &nbsp; <b>Samples:</b> %d%s",attr(pop,"mean"),input$mu0,alt,input$mu0,length(h),if(is.finite(pv)) sprintf(" &nbsp; | &nbsp; <b>Selected p-value: %.4g</b>",pv) else ""))
  })
  
  output$main_plot <- renderPlot({
    pop <- population(); h <- samples(); par0 <- par(no.readonly=TRUE); on.exit(par(par0))
    layout(matrix(1:3,1),widths=c(35,32.5,32.5)); par(mar=c(3.7,4.4,3.2,1))
    if(is.null(pop)){for(i in 1:3){plot.new();text(.5,.5,"Generate population",font=2)};return()}
    sel <- selected_index(input$selected,length(h))
    actual <- attr(pop,"mean"); mu0 <- as.numeric(input$mu0); se <- attr(pop,"sd")/sqrt(max(1,as.integer(input$n)))
    means <- if(length(h)) vapply(h,`[[`,numeric(1),"mean") else numeric(0)
    ylim <- range(c(pop$value,mu0+c(-4.5,4.5)*se,means),finite=TRUE); ylim <- ylim+c(-1,1)*.04*diff(ylim)
    cols <- c("#0072B2","#D55E00","#009E73")
    plot(pop$x,pop$value,pch=16,col=adjustcolor(cols[pop$group],.16),cex=.55,xlim=c(.55,3.45),ylim=ylim,xaxt="n",xlab="Population panels",ylab="Observation",main="Fixed Population")
    axis(1,1:3,paste("Panel",1:3)); abline(h=actual,col="#009E73",lwd=4,lty=3); abline(h=mu0,col="black",lwd=2,lty=2)
    if(!is.na(sel)){it<-h[[sel]];points(pop$x[it$ids],pop$value[it$ids],pch=16,col=it$color,cex=.85)}
    legend("topright",c(sprintf("Actual mean %.2f",actual),sprintf("Null mean %.2f",mu0)),col=c("#009E73","black"),lty=c(3,2),lwd=c(4,2),bg="#fffffff0",cex=.72)
    grid <- seq(mu0-4.5*se,mu0+4.5*se,length.out=900); den <- dnorm(grid,mu0,se); xmax <- max(den)*1.18
    plot(den,grid,type="l",lwd=4,col="#0072B2",xlim=c(0,xmax),ylim=ylim,xlab="Density",ylab=expression(bar(Y)),main="Null Distribution")
    abline(h=actual,col="#009E73",lwd=4,lty=3);abline(h=mu0,lty=2,lwd=2)
    if(length(h)){cs<-vapply(h,`[[`,character(1),"color");points(rep(xmax*.035,length(h)),means,pch=21,bg=cs,col="white",cex=1.35);if(!is.na(sel))points(xmax*.035,means[sel],pch=21,bg=h[[sel]]$color,col="black",lwd=2,cex=1.9)}
    plot(NA,xlim=c(0,xmax),ylim=ylim,xlab="Density",ylab=expression(bar(Y)),main="Selected P-value");abline(h=actual,col="#009E73",lwd=4,lty=3);abline(h=mu0,lty=2,lwd=2)
    if(is.na(sel)){lines(den,grid,lwd=4,col="#0072B2");text(xmax*.5,mu0-2*se,"Take a sample",font=2)} else {
      it<-h[[sel]]; obs<-it$mean; d<-abs(obs-mu0); regions<-switch(input$alternative,left=list(grid<=obs),right=list(grid>=obs),two=list(grid<=mu0-d,grid>=mu0+d))
      for(r in regions)if(any(r))polygon(c(den[r],rep(0,sum(r))),c(grid[r],rev(grid[r])),col=adjustcolor(it$color,.42),border=NA)
      lines(den,grid,lwd=4,col="#0072B2");abline(h=obs,col=it$color,lwd=3);z_now<-(obs-mu0)/(attr(pop,"sd")/sqrt(length(it$ids)));pv<-p_value(z_now,input$alternative)
      legend("topright",sprintf("p-value = %.4g",pv),text.col=it$color,text.font=2,cex=1.35,bg="white",box.col=it$color)
      legend("bottomright",c(sprintf("Sample %d",sel),sprintf("mean = %.3f",obs),sprintf("Z = %.3f",z_now)),bty="o",bg="white",cex=.76)
    };box(col="gray55")
  },res=105)
}

shinyApp(ui,server)
