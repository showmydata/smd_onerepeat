# Repeated measures: 2 measures
# Git info: https://carpentries.github.io/sandpaper-docs/github-pat.html

library(shiny)
library(stringr)
library(tidyr)
library(readr)
library("gsheet")
library(mvtnorm)
library(psych)
library(sadists)

source("functions/d_and_cis.R")
source("functions/make_url.R")
source("functions/parse_url.R")
source("functions/add_data_link_to_url.R")
source("functions/get_data_from_url.R")
source("functions/ci_functions.R")
source("functions/equate_zscored_axis_ranges.R")
source("functions/perc_rank_rm.R")
source("functions/jitter_by_percent_min_wn2.R")
source("functions/process_label.R")

shinyServer(function(input, output, session) {

  output$ui_plot <- renderUI({
    if (input$dots_or_slopes=='slopes') {plotheight=input$plotheight_s; plotwidth=input$plotwidth_s}
    else if (input$dots_or_slopes=='dots') {plotheight=input$plotsize; plotwidth=input$plotsize}
    plotOutput("contents", width = plotwidth*8, height = plotheight*8)
  })
  output$contents <- renderPlot({

    # Import data
    if(input$myData>"") {
      v=unlist(strsplit(input$myData,"\n")); v=unlist(strsplit(v[1],"\t")); # Read original column headers
      if(!all(is.na(suppressWarnings(as.numeric(v))))) for (i in 1:length(v)) v[i]=paste("column ",i); # Replace numeric column labels
      d0=gsub(",","",input$myData); d0=gsub("'","",d0); d0=gsub("‘","",d0); d0=gsub("’","",d0); d0=gsub('"',"",d0); d0=gsub("“","",d0); d0=gsub("”","",d0) # Remove problematic characters
      for (i in 1:length(v)) { vv=v[i];
        if (nchar(vv)>20) {
          b=unlist(gregexpr(' ', vv)); c=max(b[b<20]); vv=paste(substr(vv,1,c-1), "\n", substr(vv,c+1,nchar(vv)), sep=""); v[i]=vv
        }
      }

      d <- read.table(text = d0, sep = '\t', header = FALSE)
      d2 <- read.table(text = d0, sep = '\t', header = TRUE);
      v=strtrim(v, 45)
    } else {
      d=attitude[,c(3,2)]; v=c("Knowledge\ntime 1","Knowledge\ntime 2"); colnames(d) <- v
      d=as.data.frame(get_data_from_url(d,session,input$datalink)); v=colnames(d)
    }
    d=as.data.frame(d);

    # Clean and wrap column labels
    v=gsub(".", " ", v, fixed=TRUE); v=gsub(",","",v); v=gsub("'","",v); v=gsub("‘","",v); v=gsub("’","",v); v=gsub('"',"",v); v=gsub("“","",v); v=gsub("”","",v)
    for (i in 1:length(v)) { vv=v[i];
      if (nchar(vv)>20) {
        b=unlist(gregexpr(' ', vv)); c=max(b[b<20]); vv=paste(substr(vv,1,c-1), "\n", substr(vv,c+1,nchar(vv)), sep=""); v[i]=vv
      }
    }

    # Identify numeric columns and labels
    d=d[rowSums(is.na(d) | d=="") != ncol(d), , drop=FALSE] # Exclude blank rows
    isdata=FALSE;
    dkeep=d;
    for (i in 1:length(d)) { # Identify columns with >20% numeric values
      d[,i]=suppressWarnings(as.numeric(as.character(d[,i]))); isdata[i]=FALSE; if(sum(!is.na(d[,i]))/length(d[,i])>.2) {isdata[i]=TRUE}
    }
    # Extract optional leading group column
    havegroups=length(d)>2 && !isdata[1] && all(isdata[2:3])
    groupall=if (havegroups) trimws(as.character(dkeep[,1])) else rep("",nrow(d)); groupall[is.na(groupall)]=""
    if (havegroups) {d=d[,-1,drop=FALSE]; dkeep=dkeep[,-1,drop=FALSE]; v=v[-1]; isdata=isdata[-1]}
    dolabels=FALSE
    if (length(d)>2) {
      dolabels=TRUE
      w1=which(isdata)
      w2=which(!isdata)
      dd=d[,w1[1:2]]
      v=v[w1[1:2]]
      if (length(w2)==0) thelabels=dkeep[,w1[3]] else thelabels=dkeep[,w2[1]]
    } else {
      dd=d[,1:2];
    }
    cc=complete.cases(dd); # Identify complete pairs
    if (length(d)>2) thelabels=thelabels[cc]
    pointgroups=groupall[cc] # Align groups with complete pairs
    d=dd[cc,];
    d=as.data.frame(d);

    # Group colors (first appearance among complete pairs)
    groups=unique(pointgroups[pointgroups!=""]); if (length(groups)==0) groups=""
    defaultcolors=c("#397DA5","#C66B59","#428E80","#8471AD","#C39848","#AF6D8D","#788F52","#648DAE")
    palette=if (length(groups)==1) "black" else if (length(groups)<=length(defaultcolors)) defaultcolors[seq_along(groups)] else grDevices::hcl.colors(length(groups),"Dark 3")
    entry=if (input$dots_or_slopes=="slopes") input$color_dot_s else input$color_dot
    cols=trimws(strsplit(entry,",",fixed=TRUE)[[1]])[seq_along(groups)]
    valid=vapply(cols,function(z) !is.na(z) && nzchar(z) && tryCatch({col2rgb(z); TRUE},error=function(e) FALSE),logical(1))
    palette[valid]=cols[valid]; dotcolors=palette[match(pointgroups,groups)]; dotcolors[is.na(dotcolors)]="black"

    # Group legend (relative position and symbol size)
    drawlegend=function(opacity, pch=NA, pt.cex=1, lwd=1, pt.lwd=1) {
      if (input$showlegend && havegroups && any(groups!="")) {
        usr=par("usr"); lx=input$legendx/100; ly=input$legendy/100
        xx=usr[1]+lx*diff(usr[1:2]); yy=usr[3]+ly*diff(usr[3:4]); cols=adjustcolor(palette,alpha.f=opacity/100)
        if (is.na(pch)) legend(xx, yy, xjust=lx, yjust=ly, legend=groups, col=cols, lty=1, lwd=lwd*input$legenddotsize/100, cex=input$legendtextsize/40, bty="n")
        else legend(xx, yy, xjust=lx, yjust=ly, legend=groups, col=cols, pch=pch, pt.cex=pt.cex*input$legenddotsize/100, pt.lwd=pt.lwd, cex=input$legendtextsize/40, bty="n")
      }
    }

    # Process slopes
    if (input$dots_or_slopes=='slopes') {
      x_s=d[,1]; y_s=d[,2];

      # Percentile ranks
      if (input$spearman_s==TRUE) {temp_s=cbind(x_s,y_s); temp_s=perc_rank_rm(temp_s); x_s=temp_s[,1]; y_s=temp_s[,2]}

      # Jitter data
      x1_s=jitter_by_percent_min_wn2(x_s,input$xjitter_s,ranked=FALSE)
      y1_s=jitter_by_percent_min_wn2(y_s,input$yjitter_s,ranked=FALSE)

      # Summary statistics and intervals
      dig_s=as.numeric(input$digits_s)
      xmean_s=mean(x_s)
      ymean_s=mean(y_s)
      xmedian_s=median(x_s)
      ymedian_s=median(y_s)
      z_s=y_s-x_s
      mean_difference_s=round(mean(z_s),dig_s)
      t_s=t.test(y_s, x_s, paired = TRUE)
      ci2_s=t_s$conf.int
      moe_s=(ci2_s[2]-ci2_s[1])/2
      n_s=sum(cc)
      r_s=cor(x_s,y_s)
      ci_r_s=round(CIr(r_s,n=n_s,level=.95),dig_s)

      # Raw standardized difference
      meansd_s=round(sqrt((sd(x_s)^2+sd(y_s)^2)/2),dig_s)
      standardized_mean_difference_raw_s=round(mean_difference_s/meansd_s,dig_s)
      standardized_ci2_raw_s=round(ci2_s/meansd_s,dig_s)

      # Bias-corrected standardized difference
      standardized_mean_difference_s=round(dp(cbind(x_s,y_s)),dig_s)
      standardized_ci2_s=round(adjustedlambdaprime(standardized_mean_difference_s,cbind(x_s,y_s)),dig_s)
      if (standardized_mean_difference_s<0) {standardized_mean_difference_s=-standardized_mean_difference_s; standardized_ci2_s=c(-standardized_ci2_s[2],-standardized_ci2_s[1])}

      # Paired t-test
      tt_s=t.test(x_s, y_s, paired=TRUE)

      # Axis ranges
      xmin_s=min(x_s); xmax_s=max(x_s); ymin_s=min(y_s); ymax_s=max(y_s);
      min_s=min(c(xmin_s,ymin_s)); if ((ymean_s-moe_s)<min_s) min_s=ymean_s-moe_s
      max_s=max(c(xmax_s,ymax_s)); if ((ymean_s+moe_s)>max_s) max_s=ymean_s+moe_s
      xlim_s=c(min_s, max_s)
      ylim_s=c(min_s, max_s)

      # User-specified axis range
      if(input$axisranges_s=="") stuff=1 else {rng_s=input$axisranges_s; rng_s=unlist(strsplit(rng_s,","));
        rng_s=as.numeric(rng_s); ylim_s[1:length(rng_s)]=rng_s; if (length(ylim_s)>2) ylim_s=ylim_s[1:2]}

      # Variable labels
      v1_s=process_label(input$xvariablelabel_s,v[1]); xlabel_s=v1_s;
      v2_s=process_label(input$yvariablelabel_s,v[2]); ylabel_s=v2_s;
      extra_margin_s=max(str_count(xlabel_s,"\n"),str_count(ylabel_s,"\n"),str_count(input$measurelabel_s,"\n")+1)
      title_extra_s=str_count(input$graphtitle_s,"\n")

      # Display statistics
      if (input$addmean_s) output$meantext_s = renderText(paste("Means (x = ",round(xmean_s,dig_s),", y = ",round(ymean_s,dig_s),")", ", n = " , n_s, "<br>",sep=""))
      if (input$addmedian_s) output$mediantext_s = renderText(paste("Medians (x = ",round(xmedian_s,dig_s),", y = ",round(ymedian_s,dig_s),")","<br>",sep=""))
      output$meandifftext_s = renderText(paste("Mean difference in original units = ",mean_difference_s,", 95% CI [",round(ci2_s[1],dig_s),", ",round(ci2_s[2],dig_s),"]<br>",sep=""))
      output$cohensdtext_raw_s = renderText(paste("Mean difference in SD units (Cohen's d) = ",standardized_mean_difference_raw_s,", 95% CI [",standardized_ci2_raw_s[1],", ",standardized_ci2_raw_s[2],"]<br>",sep=""))
      output$cohensdtext_unbiased_s = renderText(paste("Bias-corrected mean difference in SD units (Cohen's d unbiased) = ",standardized_mean_difference_s,", 95% CI [",standardized_ci2_s[1],", ",standardized_ci2_s[2],"]<br>",sep=""))
      output$corrtext_s = renderText(paste("r = ",round(r_s,dig_s),", 95% CI [",ci_r_s[1],", ",ci_r_s[2],"]<br>",sep=""))
      output$ttext_s = renderText(paste("t(", n_s-1, ") = ", signif(-tt_s$statistic,dig_s), ", ", "p = ", signif(tt_s$p.value,dig_s), "<br><br>",sep=""))
    }

    # Process dots
    if (input$dots_or_slopes=='dots') {
      x=d[,1]; y=d[,2];

      # Percentile ranks
      if (input$spearman==TRUE) {temp=cbind(x,y); temp=perc_rank_rm(temp); x=temp[,1]; y=temp[,2]}

      # Jitter data
      x1=jitter_by_percent_min_wn2(x,input$xjitter,ranked=FALSE)
      y1=jitter_by_percent_min_wn2(y,input$yjitter,ranked=FALSE)

      # Summary statistics and intervals
      dig=as.numeric(input$digits)
      xmean=mean(x)
      ymean=mean(y)
      xmedian=median(x)
      ymedian=median(y)
      z=y-x
      mean_difference=round(mean(z),dig)
      t=t.test(y, x, paired = TRUE)
      ci2=t$conf.int
      moe=(ci2[2]-ci2[1])/2
      n=sum(cc)
      r=cor(x,y)
      ci_r=round(CIr(r,n=n,level=.95),dig)

      # Raw standardized difference
      meansd=round(sqrt((sd(x)^2+sd(y)^2)/2),dig)
      standardized_mean_difference_raw=round(mean_difference/meansd,dig)
      standardized_ci2_raw=round(ci2/meansd,dig)

      # Bias-corrected standardized difference
      standardized_mean_difference=round(dp(cbind(x,y)),dig)
      standardized_ci2=round(adjustedlambdaprime(standardized_mean_difference,cbind(x,y)),dig)
      if (standardized_mean_difference<0) {standardized_mean_difference=-standardized_mean_difference; standardized_ci2=c(-standardized_ci2[2],-standardized_ci2[1])}

      # Paired t-test
      tt=t.test(x, y, paired=TRUE)

      # Axis ranges
      xmin=min(x); xmax=max(x); ymin=min(y); ymax=max(y);
      min=min(c(xmin,ymin)); if ((ymean-moe)<min) min=ymean-moe
      max=max(c(xmax,ymax)); if ((ymean+moe)>max) max=ymean+moe; if (dolabels) {labelnudge=(max-min)/60; max=max+labelnudge}
      xlim=c(min, max)
      ylim=c(min, max)

      # User-specified axis range
      if(input$axisranges=="") stuff=1 else {rng=input$axisranges; rng=unlist(strsplit(rng,",")); rng=as.numeric(rng); xlim[1:length(rng)]=rng; ylim[1:length(rng)]=rng}

      # Variable labels
      v1=process_label(input$xvariablelabel,v[1]); xlabel=v1;
      v2=process_label(input$yvariablelabel,v[2]); ylabel=v2;
      extra_margin=max(str_count(v1,"\n"),str_count(v2,"\n"))
      title_extra=str_count(input$graphtitle,"\n")

      # Display statistics
      if (input$addmean) output$meantext = renderText(paste("Means (x = ",round(xmean,dig),", y = ",round(ymean,dig),")", ", n = ", n, "<br>",sep=""))
      if (input$addmedian) output$mediantext = renderText(paste("Medians (x = ",round(xmedian,dig),", y = ",round(ymedian,dig),")","<br>",sep=""))
      output$meandifftext = renderText(paste("Mean difference = ",mean_difference,", 95% CI [",round(ci2[1],dig),", ",round(ci2[2],dig),"]<br>",sep=""))
      output$cohensdtext_raw = renderText(paste("Raw mean difference in SD units (Cohen's d raw) = ",standardized_mean_difference_raw,", 95% CI [",standardized_ci2_raw[1],", ",standardized_ci2_raw[2],"]<br>",sep=""))
      output$cohensdtext_unbiased = renderText(paste("Unbiased mean difference in SD units (Cohen's d unbiased) = ",standardized_mean_difference,", 95% CI [",standardized_ci2[1],", ",standardized_ci2[2],"]<br>",sep=""))
      output$corrtext = renderText(paste("r = ",round(r,dig),", 95% CI [",ci_r[1],", ",ci_r[2],"]<br>",sep=""))
      output$ttext = renderText(paste("t(", n-1, ") = ", signif(tt$statistic,dig), ", ", "p = ", signif(tt$p.value,dig),"<br><br>",sep=""))
    }

    yaxt_flag <- if (input$axisnums_s!="") "n" else "s"

    # Draw slope plot
    if (input$dots_or_slopes=='slopes') {
      makemyplot_s <- function() {
        par(mar = c(5 + extra_margin_s*2, 4 + extra_margin_s*2, 4 + title_extra_s*3, 2) + 0.1) # Adjust margins for multiline labels
        plot(0, 0, col = "white", xlab = "", ylab = input$measurelabel_s, xlim=c(0,3), ylim=ylim_s, cex.main=3, las = 1, cex.axis=input$numbersize/50, cex.lab=input$labelsize/40, xaxt="n", yaxt=yaxt_flag, frame=FALSE, main=input$graphtitle_s, mgp=c(4,1,0))
        axis(1, at = c(.5, 2.5), labels = c(xlabel_s, ylabel_s), cex.axis=input$labelsize/50, mgp=c(3,2.5+extra_margin_s*2,0))
        axis(side = 2, at = ylim_s, labels = FALSE)
        if (input$axisnums_s!="") {axisnums_s=as.numeric(unlist(strsplit(input$axisnums_s,",")));
          axis(side = 2, at = c(axisnums_s), labels = c(axisnums_s), cex.axis = input$numbersize/50, las=1)}
        if (input$addgrid_s & input$axisnums_s=="") grid(lty=1, nx=NA, ny=NULL, lwd = 1, col = "lightgray")
        else if (input$addgrid_s) abline(h = c(axisnums_s), lty = 1, lwd = 1, col = "lightgray")
        segments(x0=numeric(length(x1_s))+.5, y0=x1_s, x1=numeric(length(y1_s))+2.5, y1=y1_s, lwd=input$ind_linewidths/10, col=adjustcolor(dotcolors, alpha.f=input$lineopacity/100))
        if (input$adddots) {
          points(numeric(length(x1_s))+.5, x1_s, pch=19, cex=input$s_dotsize/20, col=adjustcolor(dotcolors, alpha.f=input$s_dotopacity/100))
          points(numeric(length(y1_s))+2.5, y1_s, pch=19, cex=input$s_dotsize/20, col=adjustcolor(dotcolors, alpha.f=input$s_dotopacity/100))
        }

        # Summary markers
        if (input$addmedian_s==TRUE) {
          points(.5,xmedian_s,pch=15,col=input$color_median_s,cex=input$mediansize_s/20)
          points(2.5,ymedian_s,pch=15,col=input$color_median_s,cex=input$mediansize_s/20)
          segments(x0=numeric(length(x1_s))+.5, y0=xmedian_s, x1=numeric(length(y1_s))+2.5, y1=ymedian_s, lwd=input$median_linewidth_s/10, col=input$color_median_s)
        }
        if (input$addmean_s==TRUE) {
          points(.5,xmean_s,pch=17,col=input$color_mean_s,cex=input$meansize_s/20)
          points(2.5,ymean_s,pch=17,col=input$color_mean_s,cex=input$meansize_s/20)
          segments(x0=.5, y0=xmean_s, +2.5, y1=ymean_s, lwd=input$mean_linewidth_s/10, col=input$color_mean_s)
        }
        if (dolabels) {text(.45, x1_s, labels=thelabels, cex=0.9, pos=2, col=rgb(0,0,0,.5))}
        if (dolabels) {text(2.55, y1_s, labels=thelabels, cex=0.9, pos=4, col=rgb(0,0,0,.5))}
        if (input$adddots) drawlegend(input$s_dotopacity, pch=19, pt.cex=input$s_dotsize/20)
        else drawlegend(input$lineopacity, lwd=input$ind_linewidths/10)
      }
      makemyplot_s()
    }

    # Draw dot plot
    if (input$dots_or_slopes=='dots') {
      makemyplot <- function() {
        par(pty="s")
        par(mar = c(5 + extra_margin*2, 4 + extra_margin*2, 4 + title_extra*3, 2) + 0.1) # Adjust margins for multiline labels
        plot(0,0,col="white", main=input$graphtitle, xlab="", ylab=ylabel, cex.main=3, cex.axis=1.5, xlim=xlim, ylim=ylim, frame=FALSE, cex.lab=2)
        if (input$addgrid) grid(lty=1, nx=NULL, ny=NULL, lwd = 1)
        points(x1, y1, pch=as.numeric(input$dottype), cex=input$dotsize/20, lwd=input$ringlw/10, col=adjustcolor(dotcolors, alpha.f=input$dotopacity/100))
        mtext(v1, side = 1, line = str_count(v1,"\n")*2+3, cex=2)
        if(input$lsline==TRUE) abline(lm(y~x), col=input$lsline_color, lwd=input$lw_lsline/10)
        if(input$xyline==TRUE) abline(a = 0, b = 1, col=input$xyline_color, lwd=input$lw_xyline/10)
        if (input$rug==TRUE) {
          rug(x1,side=1,quiet=TRUE,ticksize=.01); rug(y1,side=2,quiet=TRUE,ticksize=.01)
        }

        # Summary markers
        if (input$addmedian==TRUE) {
          points(xmedian,ymedian,pch=15,col=input$color_median,cex=input$mediansize/20)
        }
        if (input$addmean==TRUE) {
          if (input$add95ci==TRUE) {
            lines(c(xmean,xmean),c(ymean-moe,ymean+moe),col=input$color_ci, lwd=input$ci_lw/10)
          }
          points(xmean,ymean,pch=15,col=input$color_mean,cex=input$meansize/20)
        }
        if (dolabels) {text(x1, y1+labelnudge, labels=thelabels, cex=0.9, pos=3, col=rgb(0,0,0,.5))}
        if (input$showdifferences) apply(cbind(x1,x1,y1,y1-(y1-x1)),1,function(coords){lines(coords[1:2],coords[3:4],col=input$xyline_color)})
        drawlegend(input$dotopacity, pch=as.numeric(input$dottype), pt.cex=input$dotsize/20, pt.lwd=input$ringlw/10)
      }
      makemyplot()
    }

    # Create shareable URL
    settings=reactiveValuesToList(input);
    theurl=make_url(settings, get_all=FALSE, datalink=input$datalink, appurl="https://showmydata.shinyapps.io/onerepeat");
    theurl=gsub("\\n","\n",theurl,fixed=TRUE); theurl=gsub("\n","newline",theurl,fixed=TRUE);
    output$clip <- renderUI({ rclipButton(inputId = "clipbtn", icon = icon("clipboard"), label = "Copy link with current settings", clipText = theurl)})

    # Download slope plot
    if (input$dots_or_slopes=='slopes') {
      output$down_s <- downloadHandler(
        filename = function() {paste("myplot", input$filetype_s, sep=".")},
        content = function(file) {
          if(input$filetype_s == "png") png(file, units="in", width=input$plotwidth_s/9, height=input$plotheight_s/9, res=500)
          else if(input$filetype_s == "pdf") pdf(file, width=input$plotwidth_s/9, height=input$plotheight_s/9)
          makemyplot_s()
          dev.off()
        }
      )
    }

    # Download dot plot
    if (input$dots_or_slopes=='dots') {
      output$down <- downloadHandler(
        filename = function() {paste("myplot", input$filetype, sep=".")},
        content = function(file) {
          if(input$filetype == "png") png(file, units="in", width=input$plotsize/9, height=input$plotsize/9, res=500)
          else if(input$filetype == "pdf") pdf(file, width=input$plotsize/9, height=input$plotsize/9)
          makemyplot()
          dev.off()
        }
      )
    }

  })

  # Restore URL settings
  observe({ urlstring=session$clientData$url_search; if (urlstring!="") session <- parse_url(urlstring, session) })

})