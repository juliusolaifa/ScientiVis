library(scientivis)
library(ggplot2)
n <- 0L
check <- function(x) { stopifnot(isTRUE(x)); n <<- n+1L }
error <- function(expr) check(inherits(tryCatch(force(expr),error=identity),"error"))
p <- ggplot(datasets::mtcars, aes(wt, mpg, colour=factor(cyl))) + geom_point(size=3) +
  scale_colour_scientivis("dark", keys=c("4","6","8")) +
  theme_scientivis("display", appearance="dark") +
  theme(legend.position="right", plot.title=element_text(colour="#FFFFFF")) +
  labs(title="Preserve custom style",colour="Cylinders")
pr <- plot_profile("journal_single", width=4, height=3, dpi=100)
file <- tempfile(fileext=".pdf")
check(export_plot(p,file,pr,preserve_style=TRUE)$bytes>0)
old <- tools::md5sum(file)
error(export_plot(p,file,pr,preserve_style=TRUE)); check(identical(old,tools::md5sum(file)))
check(export_plot(p,file,pr,overwrite=TRUE,preserve_style=TRUE)$bytes>0)
unlink(file)
for (val in list(NA,1,"yes",c(TRUE,FALSE),NULL)) error(export_plot(p,file,pr,preserve_style=val))
error(export_plot(list(),file,pr,preserve_style=TRUE))
f <- scientific_figure(data.frame(x=1:3,y=2:4),x="x",y="y")
error(export_plot(f,file,pr,preserve_style=TRUE))
error(export_plot(present_plot(f),file,preserve_style=TRUE))
check(!file.exists(file))
if (capabilities("png")) {
  files <- vapply(1:4,function(i) tempfile(fileext=".png"),character(1))
  export_plot(p,files[1],pr,preserve_style=TRUE)
  ggsave(files[2],plot=p,device="png",width=pr$width,height=pr$height,units="in",dpi=pr$dpi,limitsize=TRUE)
  export_plot(p,files[3],pr)
  export_plot(p,files[4],pr,preserve_style=FALSE)
  hashes <- unname(tools::md5sum(files))
  check(hashes[1]==hashes[2]); check(hashes[3]==hashes[4]); check(hashes[1]!=hashes[3])
  unlink(files)
} else cat("PNG comparison unavailable; PDF export tests ran\n")
cat("CP7B preserve-style assertions passed:",n,"\n")
