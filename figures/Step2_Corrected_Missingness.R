# Source this file and call render_corrected_step2_figure(results_directory).
# Both panels are generated in R from the corrected audit CSV files.
render_corrected_step2_figure <- function(result_dir) {
  source_data <- read.csv(file.path(result_dir,"corrected_missingness_source.csv"))
  final <- read.csv(file.path(result_dir,"corrected_final_model_data.csv"))
  vars <- c("INDFMPIR","DBQ700","DBD895","PUQ100","PUQ110","SLD012","PAD680","DSDCOUNT")
  labels <- c("Income ratio","Diet quality","Meals away","Insecticide use","Herbicide use",
    "Sleep duration","Sedentary time","Supplements")
  mm <- as.matrix(source_data[vars]);storage.mode(mm) <- "logical"
  stopifnot(nrow(mm)==8038,nrow(final)==6563,!anyNA(mm))
  # Binary strings encode explicit set membership, not individual measurements.
  patterns <- apply(mm*1L,1,paste0,collapse="")
  counts <- table(patterns[patterns!="00000000"])
  selected <- head(order(-as.numeric(counts),names(counts)),10)
  count_values <- as.numeric(counts)[selected];pattern_names <- names(counts)[selected]
  pattern_matrix <- sapply(strsplit(pattern_names,"",fixed=TRUE),as.integer)
  sort_vars <- order(colSums(mm),decreasing=TRUE)
  corr_fields <- c("BMI_5","age_10","college_education","income_ratio","num_eating_out",
    "sleep_hours","sedetary_activity","num_supplements")
  corr_labels <- c("BMI","Age","College degree","Income ratio","Meals away","Sleep","Sedentary time","Supplements")
  cm <- cor(final[corr_fields])
  write.csv(data.frame(pattern=pattern_names,n=count_values),
    file.path(result_dir,"missingness_intersection_source.csv"),row.names=FALSE)
  write.csv(cm,file.path(result_dir,"correlation_source.csv"))
  draw <- function() {
    grid::grid.newpage()
    txt <- function(label,x,y,size=7,just="centre",rot=0,col="#172F3E",font=1)
      grid::grid.text(label,x,y,just=just,rot=rot,gp=grid::gpar(fontfamily="Arial",fontsize=size,col=col,fontface=font))
    line <- function(x,y,col="#172F3E",width=.6)
      grid::grid.lines(x,y,gp=grid::gpar(col=col,lwd=width))
    rect <- function(x,y,w,h,fill)
      grid::grid.rect(x,y,w,h,gp=grid::gpar(fill=fill,col=NA))
    dot <- function(x,y,col="#172F3E")
      grid::grid.points(grid::unit(x,"npc"),grid::unit(y,"npc"),pch=16,size=grid::unit(1.0,"mm"),gp=grid::gpar(col=col))
    txt("A",.015,.97,10,"left",font=2)
    txt("Missingness before complete-case filtering",.04,.97,8,"left",font=2)
    txt("8,038 baseline participants; 10 most frequent patterns",.04,.925,7,"left")
    xx <- seq(.29,.54,length.out=length(count_values))
    yy <- seq(.59,.20,length.out=8)
    max_count <- max(count_values);base_y <- .66
    for(j in seq_along(xx)) {
      ht <- count_values[j]/max_count*.18
      rect(xx[j],base_y+ht/2,.017,ht,"#4D78A6")
      txt(count_values[j],xx[j],base_y+ht+.018,6.2)
    }
    line(c(.24,.55),c(base_y,base_y),width=.5)
    txt("Participants",.244,.875,6.5,"left")
    totals <- colSums(mm)[sort_vars]
    for(i in 1:8) {
      txt(labels[sort_vars[i]],.145,yy[i],7,"right")
      w <- totals[i]/max(totals)*.058
      rect(.154+w/2,yy[i],w,.019,"#4D78A6")
      txt(totals[i],.219,yy[i],6.4,"left")
    }
    for(j in seq_along(xx)) {
      dot(rep(xx[j],8),yy,"#DCE2E6")
      active <- yy[pattern_matrix[sort_vars,j]==1]
      if(length(active)>1)line(rep(xx[j],2),range(active),width=.8)
      dot(rep(xx[j],length(active)),active)
    }
    txt("Missing per variable",.155,.145,6.7,"left")
    txt("Missing-variable combinations",.395,.145,7)
    txt("Dots indicate variables missing together.",.04,.09,6.7,"left")
    txt("Other, less frequent patterns are not shown.",.04,.052,6.7,"left")
    txt("B",.575,.97,10,"left",font=2)
    txt("Pearson correlations",.605,.97,8,"left",font=2)
    txt("6,563 final complete cases",.605,.925,7,"left")
    # Numbered keys keep all row/column labels within the page at publication width.
    cx <- seq(.65,.965,length.out=8);cy <- seq(.81,.36,length.out=8)
    pal <- colorRampPalette(c("#2166AC","white","#B2182B"))(201)
    for(i in 1:8)for(j in i:8) {
      value <- cm[i,j];fill <- pal[pmax(1,pmin(201,round((value+1)*100)+1))]
      rect(cx[j],cy[i],.043,.059,fill)
      txt(sprintf("%.2f",value),cx[j],cy[i],6.5,col=if(abs(value)>.7)"white" else "#172F3E")
    }
    for(i in 1:8) {
      txt(i,.615,cy[i],7)
      txt(i,cx[i],.865,7)
    }
    keys <- paste(seq_along(corr_labels),corr_labels,sep="  ")
    for(i in 1:4) {
      txt(keys[i],.595,.25-(i-1)*.045,6.7,"left")
      txt(keys[i+4],.79,.25-(i-1)*.045,6.7,"left")
    }
  }
  png(file.path(result_dir,"Figure3_Corrected_Missingness.png"),width=183/25.4,height=106/25.4,units="in",res=600,pointsize=10,type="cairo",bg="white")
  draw();dev.off()
  png(file.path(result_dir,"Figure3_Corrected_Missingness_Preview.png"),width=183/25.4,height=106/25.4,units="in",res=180,pointsize=10,type="cairo",bg="white")
  draw();dev.off()
  cairo_pdf(file.path(result_dir,"Figure3_Corrected_Missingness.pdf"),width=183/25.4,height=106/25.4,pointsize=10,family="Arial")
  draw();dev.off()
  writeLines(c("Panel A: 8,038 baseline participants; dots mark variables in a missingness intersection, not individual participants.",
    "The 10 most frequent nonempty missingness patterns are shown. The 6,563 complete cases have no missing values in these fields and are not a missingness intersection.",
    "Marginal missing-response counts include all baseline participants. Meals code 5555 is valid; only refusal/unknown/genuine missingness is counted as missing.",
    "Panel B: Pearson correlations among the final 6,563 participants. These model data are unchanged by the coding correction.",
    "Counts are unweighted. No hypothesis tests or confidence intervals are added to this descriptive figure."),
    file.path(result_dir,"Figure3_QA.txt"))
  invisible(cm)
}
