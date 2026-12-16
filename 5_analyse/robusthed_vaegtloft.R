# ROBUSTHEDSTEST: loft over månedsvægtene (intet loft, maks. 3 og maks. 2) for H4a og H4b, samlet. Køres fra R-mappen: Rscript robusthed_vaegtloft.R. Viser kun tal, ændrer ingen filer.
a2 <- readLines("analyse2_grafer.R", encoding="UTF-8"); a2<-a2[1:(grep("^# -+ Grafer -+",a2)[1]-1)]
i<-grep("^eval\\(parse\\(text = kode",a2); stopifnot(length(i)==1); ud<-list()
for(L in c(Inf,3,2)){ e<-new.env(parent=globalenv()); e$LOFT<-L
 b<-append(a2,'j <- grep("vgt = mean\\\\(n_md\\\\) / n_md", kode); stopifnot(length(j)==1); kode[j] <- sub("vgt = mean(n_md) / n_md", "vgt = pmin(mean(n_md) / n_md, LOFT)", kode[j], fixed=TRUE)',i-1)
 invisible(capture.output(eval(parse(text=b,encoding="UTF-8"),envir=e)))
 cat("maks vægt",max(e$maanedsvaegt$vgt),"\n")
 for(h in c("H4a","H4b")) ud[[paste(L,h)]]<-cbind(loft=L,h=h,as.data.frame(e$res[[h]]$test)) }
x<-do.call(rbind,ud); x<-x[x$Status=="Samlet",]; num<-sapply(x,is.numeric); num["loft"]<-FALSE; x[num]<-lapply(x[num],round,3); options(width=250); rownames(x)<-NULL; print(x[order(x$h,x$Medie),c("loft","h","Medie","Rød - blå","Nedre","Øvre","DR minus mediet","DR-forskel nedre","DR-forskel øvre")])
