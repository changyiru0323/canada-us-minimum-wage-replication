# Replicate the US benchmark and estimate the 2006–2024 extensions separately by country.

if (.Platform$OS.type == "windows") {
  Sys.unsetenv("LC_ALL")
  if (identical(Sys.getenv("LC_CTYPE"), "C.UTF-8")) Sys.unsetenv("LC_CTYPE")
  invisible(suppressWarnings(try(Sys.setlocale("LC_CTYPE", ".UTF-8"), silent = TRUE)))
}

find_this_file <- function() {
  filename <- "replicate.R"
  valid <- function(path) {
    if (length(path) != 1L || is.na(path) || !nzchar(path) || !file.exists(path)) return(FALSE)
    root <- dirname(dirname(path))
    identical(basename(path), filename) && basename(dirname(path)) == "code" &&
      dir.exists(file.path(root, "data", "raw")) &&
      file.exists(file.path(root, "code", "validation", "inputs.csv"))
  }
  frames <- rev(sys.frames())
  paths <- unlist(lapply(frames, function(frame) frame$ofile), use.names = FALSE)
  args <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  paths <- c(paths, sub("^--file=", "", args))
  for (path in paths) {
    if (valid(path)) return(normalizePath(path, winslash = "/", mustWork = TRUE))
  }
  if (interactive() && requireNamespace("rstudioapi", quietly = TRUE) &&
      rstudioapi::isAvailable()) {
    editor <- tryCatch(rstudioapi::getSourceEditorContext()$path, error = function(e) "")
    if (valid(editor)) return(normalizePath(editor, winslash = "/", mustWork = TRUE))
  }
  for (path in c(file.path(getwd(), "code", filename), file.path(getwd(), filename))) {
    if (valid(path)) return(normalizePath(path, winslash = "/", mustWork = TRUE))
  }
  if (interactive()) {
    message("Select code/replicate.R.")
    path <- tryCatch(file.choose(), error = function(e) "")
    if (valid(path)) return(normalizePath(path, winslash = "/", mustWork = TRUE))
  }
  stop("Run Rscript --vanilla code/replicate.R from the extracted package.", call. = FALSE)
}

prepare_packages <- function(root) {
  if (getRversion() < "4.4.0" || .Machine$sizeof.pointer < 8L)
    stop("Use 64-bit R 4.4 or later.", call. = FALSE)
  if (!l10n_info()[["UTF-8"]]) stop("Start R in a UTF-8 locale.", call. = FALSE)
  packages <- c("data.table","haven","readxl","jsonlite","digest","openssl","Matrix",
                "fixest","ggplot2","patchwork","svglite","ragg","scales","tidyselect",
                "zip","systemfonts","png")
  version <- paste(R.version$major, strsplit(R.version$minor,".",fixed=TRUE)[[1]][1],sep=".")
  lib <- file.path(root, ".R-library", R.version$platform, version)
  if (dir.exists(lib)) .libPaths(c(lib, .libPaths()))
  missing <- function() packages[!vapply(packages, requireNamespace, logical(1), quietly=TRUE)]
  needed <- missing()
  if (length(needed)) {
    message("Installing missing R packages in the project library: ", paste(needed,collapse=", "))
    dir.create(lib, recursive=TRUE, showWarnings=FALSE)
    .libPaths(c(lib, .libPaths()))
    repo <- unname(getOption("repos")["CRAN"])
    if (!length(repo) || is.na(repo) || repo == "@CRAN@") repo <- "https://cloud.r-project.org"
    utils::install.packages(needed, lib=lib, repos=repo, dependencies=NA)
    needed <- missing()
    if (length(needed)) stop("Check internet access and system prerequisites for: ",
                             paste(needed,collapse=", "), call.=FALSE)
  }
  invisible(packages)
}

find_xelatex <- function() {
  engine <- Sys.which("xelatex")
  if (nzchar(engine)) return(unname(engine))
  candidates <- c("/Library/TeX/texbin/xelatex", "/usr/bin/xelatex",
                  Sys.glob(path.expand("~/.TinyTeX/bin/*/xelatex")),
                  Sys.glob(path.expand("~/Library/TinyTeX/bin/*/xelatex")),
                  Sys.glob(file.path(Sys.getenv("APPDATA"),"TinyTeX/bin/*/xelatex.exe")),
                  Sys.glob(file.path(Sys.getenv("LOCALAPPDATA"),"Programs/MiKTeX/miktex/bin/x64/xelatex.exe")))
  found <- candidates[file.exists(candidates)]
  if (length(found)) normalizePath(found[1], winslash="/") else ""
}

master_file <- find_this_file()
PACKAGE_ROOT <- normalizePath(file.path(dirname(master_file), ".."), winslash = "/", mustWork = TRUE)
OUTPUT_ROOT <- file.path(PACKAGE_ROOT, "output")
ILLUSTRATE_ROOT <- file.path(PACKAGE_ROOT, "illustrate")

master_main <- function(analysis_only = FALSE) {
  prepare_packages(PACKAGE_ROOT)
  expected <- read.csv(file.path(PACKAGE_ROOT,"code","validation","inputs.csv"),
                       stringsAsFactors=FALSE, fileEncoding="UTF-8")
  absent <- expected$file[!file.exists(file.path(PACKAGE_ROOT,expected$file))]
  if (length(absent)) stop("Incomplete extraction. Missing: ", paste(head(absent,5),collapse=", "))
  if (!dir.exists(OUTPUT_ROOT) && !dir.create(OUTPUT_ROOT,recursive=TRUE,showWarnings=FALSE)) stop("Extract the archive to a writable directory.")
  engine <- if (analysis_only) "" else find_xelatex()
  if (nzchar(engine)) {
    Sys.setenv(PATH = paste(dirname(engine), Sys.getenv("PATH"), sep=.Platform$path.sep))
  } else if (!analysis_only) {
    message("XeLaTeX unavailable. The run will generate both Overleaf archives.")
  }
  oldwd <- setwd(PACKAGE_ROOT); on.exit(setwd(oldwd),add=TRUE)
  if (.Platform$OS.type == "windows") invisible(Sys.setlocale("LC_CTYPE", ".UTF-8"))
  run_id <- paste0(format(Sys.time(), "%Y%m%d_%H%M%S"), "_master")
  while (dir.exists(file.path(OUTPUT_ROOT, run_id)) || dir.exists(file.path(ILLUSTRATE_ROOT, run_id))) run_id <- paste0(run_id, "_")
  RUN <- file.path(OUTPUT_ROOT, run_id)
  ILLUSTRATE_RUN <- file.path(ILLUSTRATE_ROOT, run_id)
  if (!dir.create(RUN,recursive=TRUE,showWarnings=FALSE)) stop("Cannot create output directory: ",RUN)
  if (!dir.create(ILLUSTRATE_RUN,recursive=TRUE,showWarnings=FALSE)) stop("Cannot create figure directory: ",ILLUSTRATE_RUN)
  cache <- file.path(RUN, "scratch")

  # Express wages in 2016 local currency and use a fixed seed for the Canadian bootstrap.
  cfg <- list(package_root = PACKAGE_ROOT, year_start = 2006L, year_end = 2024L,
    price_base = 2016L, atol = 1e-8, rtol = 1e-6, chunk = 300000L, threads = 2L,
    bootstrap_reps = 9999L, seed = 20261019L, reuse_cache = FALSE,
    cache = cache, run_id = run_id)
  initialize_analysis(cfg, ILLUSTRATE_RUN)

  log_con <- file(O("logs", "full_execution.log"), open = "at", encoding = "UTF-8")
  sink(log_con, split = TRUE); sink(log_con, type = "message")
  on.exit({ sink(type = "message"); sink(); close(log_con) }, add = TRUE)
  programs <- master_file
  put(data.table::data.table(path = programs, sha256 = vapply(programs, sha, character(1))), O("validation/program_manifest.csv"))
  jwrite(cfg, O("settings.json"))

  outcome <- tryCatch({
    protected <- protected_manifest(); put(protected, O("validation/protected_before.csv"))
    state <- run_01()
    gate <- jsonlite::fromJSON(O("validation/historical_gate.json"))
    check(identical(gate$status, "PASS") && isTRUE(gate$extension_allowed), "US benchmark failed.")

    # Use the same sample definitions for the descriptive statistics and the regression panels.
    make_tables(state)
    state <- fit_models(state)
    contrasts <- fit_m5(state)

    make_figures(state)
    verify_integrity(protected)
    paths <- validate_figures()
    paths <- c(paths,plot_m5(contrasts))
    local_pdfs <- FALSE
    if (!analysis_only) {
      build_paper(contrasts,state)
      pdfs <- file.path(RUN,"final_paper",c("Paper_EN.pdf","Appendix_EN.pdf"))
      archives <- sub("[.]pdf$", ".zip", pdfs)
      check(all(file.exists(archives)), "Missing Overleaf archives")
      if (nzchar(engine)) check(all(file.exists(pdfs)), "Missing PDFs")
      local_pdfs <- all(file.exists(pdfs))
    }
    writeLines(capture.output(sessionInfo()),O('validation/sessionInfo.txt'))
    sources <- c("validation/contrast_reference.csv", "validation/inputs.csv", "validation/versions.csv")
    if (!analysis_only) sources <- c("paper/en.tex", sources)
    programs <- c(programs, file.path(PACKAGE_ROOT, "code", sources))
    put(data.table::data.table(path = programs, sha256 = vapply(programs, sha, character(1))), O("validation/program_manifest.csv"))
    put(data.table::data.table(path = paths, bytes = file.info(paths)$size, sha256 = vapply(paths, sha, character(1))), O("validation/figure_manifest.csv"))
    check(length(paths)==147L && !anyDuplicated(paths) && all(file.info(paths)$size>0), "Missing figures")
    jwrite(list(status = "COMPUTED_NUMERIC_CHECKS_PASS", visual_review = "REQUIRED", figure_files = length(paths),
      analysis_only = analysis_only, local_pdfs = local_pdfs, new_R_estimation = TRUE, script = basename(master_file)), O("validation/completion.json"))

    TRUE
  }, error = function(e) {
    jwrite(list(status = "FAILED", stage = "full", message = conditionMessage(e),
      call = if (is.null(conditionCall(e))) NULL else paste(deparse(conditionCall(e)), collapse = ""),
      calls = lapply(sys.calls(), function(x) paste(deparse(x), collapse = "")),
      time = format(Sys.time(), "%FT%T%z")), O("validation/run_failure.json"))
    if (exists("SOURCES", inherits = TRUE)) try(put(data.table::rbindlist(as.list(SOURCES), fill = TRUE), O("validation/source_manifest.csv")), silent = TRUE)
    say("Replication stopped:", conditionMessage(e)); FALSE
  }, finally = {
    if (exists("SOURCES", inherits = TRUE)) try(put(data.table::rbindlist(as.list(SOURCES), fill = TRUE), O("validation/source_manifest.csv")), silent = TRUE)
  })
  if (!isTRUE(outcome)) stop("See validation/run_failure.json in ", RUN, call. = FALSE)
  invisible(RUN)
}

# Construct quarterly wage panels for the US benchmark and the two country extensions.

initialize_analysis <- function(cfg, figure_dir) {
  settings <<- list(years = cfg$year_start:cfg$year_end, base = cfg$price_base,
    atol = cfg$atol, rtol = cfg$rtol, chunk = cfg$chunk, threads = cfg$threads,
    reps = cfg$bootstrap_reps, seed = cfg$seed)
  CACHE <<- cfg$cache
  dir.create(CACHE,recursive=TRUE,showWarnings=FALSE)
  ROOT <<- cfg$package_root
  RUN <<- file.path(ROOT, "output", cfg$run_id)
  ILLUSTRATE_RUN <<- figure_dir
  for (folder in c("logs", "validation", "data", "models", "figures", "tables"))
    dir.create(file.path(RUN, folder), showWarnings = FALSE)
  options(digits = 7, scipen = 6, warn = 1)
  suppressPackageStartupMessages(library(data.table))
  setDTthreads(settings$threads)
  SOURCES <<- new.env(parent = emptyenv())
  CMP <<- list()
}

pkgs<-c("data.table","haven","readxl","jsonlite","digest","openssl","Matrix","fixest","ggplot2","patchwork","svglite","ragg","scales","tidyselect","zip","systemfonts","png")

P<-function(...){
 rel<-do.call(file.path,as.list(...));rel<-gsub("\\\\","/",rel)
 if(startsWith(rel,"data/"))return(file.path(ROOT,rel))
 if(startsWith(rel,"output/regression_eq1/"))return(file.path(ROOT,"data/reference/regression_eq1",substring(rel,nchar("output/regression_eq1/")+1)))

 file.path(ROOT,rel)
}
O<-function(...)file.path(RUN,...)
put<-function(x,p){
 dir.create(dirname(p),recursive=TRUE,showWarnings=FALSE);d<-as.data.table(copy(x))
 for(v in names(d))if(is.double(d[[v]])&&!inherits(d[[v]],c("Date","POSIXt","integer64"))){
  a<-trimws(formatC(d[[v]],digits=17,format="g",width=0));a[is.na(d[[v]])]<-"";set(d,j=v,value=a)
 }
 fwrite(d,p,bom=TRUE,na="")
}
jwrite<-function(x,p)jsonlite::write_json(x,p,pretty=TRUE,auto_unbox=TRUE,na="null")
say<-function(...){s<-paste(format(Sys.time(),"%F %T"),paste(...,collapse=" "));cat(s,"\n");cat(s,"\n",file=O("logs/run.log"),append=TRUE)}
check<-function(ok,msg)if(!isTRUE(ok))stop(msg,call.=FALSE)
f32<-function(x)readBin(writeBin(as.double(x),raw(),size=4),double(),n=length(x),size=4)
# Accumulate monthly CPI values in single precision to reproduce quarterly price changes.
mean32_kahan<-function(x){
 s<-0;correction<-0
 for(v in x){y<-f32(v-correction);t<-f32(s+y);correction<-f32(f32(t-s)-y);s<-t}
 f32(s/length(x))
}
z0<-function(x){x[is.na(x)]<-0;x}
gt0<-function(x)is.finite(x)&x>0
qd<-function(y,m)as.integer((y-1960)*4+(m-1)%/%3)
sha<-function(p){con<-file(p,"rb");on.exit(close(con));paste0(openssl::sha256(con),collapse="")}
keycheck<-function(d,k)check(!anyDuplicated(d[,..k]),paste("Duplicate key",paste(k,collapse="+")))

need<-function(rel,role="retained source"){
 p<-normalizePath(P(rel),winslash="/",mustWork=FALSE);check(file.exists(p),paste("Missing input",p))
 if(!exists(p,SOURCES,inherits=FALSE)){
meta<-if(file.exists(paste0(p,".source.json")))tryCatch(jsonlite::fromJSON(paste0(p,".source.json")),error=function(e)list())else list()
  take<-function(keys){x<-unlist(meta[intersect(keys,names(meta))],use.names=FALSE);if(length(x))paste(x,collapse=" | ")else NA_character_}
  assign(p,list(path=p,role=role,bytes=file.info(p)$size,sha256=sha(p),source_url=take(c("url","source_url")),
   retrieved_utc=take(c("retrieved_utc","downloaded_utc")),version=take(c("version","release","dataset_version"))),SOURCES)
 }
 p
}
rdta<-function(rel,cols=NULL){p<-need(rel);as.data.table(haven::read_dta(p,col_select=if(is.null(cols))tidyselect::everything() else tidyselect::all_of(cols)))}
cached<-function(label,input,fun){

  fun()
}
compare<-function(a,b,key,cols,label,integer=character()){
 keycheck(a,key);keycheck(b,key)
 # Align the region, quarter and wage keys once and compare one variable at a time.
 left<-a[,..key];right<-b[,..key]
 left[,index_a:=.I];right[,index_b:=.I]
 m<-merge(left,right,by=key,all=TRUE)
 present<-!is.na(m$index_a)&!is.na(m$index_b)
 ans<-rbindlist(lapply(cols,function(v){
  r<-a[[v]][m$index_a];x<-b[[v]][m$index_b];tol<-if(v%in%integer)rep(0,length(r))else settings$atol+settings$rtol*abs(r)
  ok<-present&((is.na(r)&is.na(x))|(!is.na(r)&!is.na(x)&abs(x-r)<=tol));ok[is.na(ok)]<-FALSE
  if(any(!ok))put(head(cbind(m[!ok,..key],reference=r[!ok],actual=x[!ok],tolerance=tol[!ok]),100),O("validation",paste0(label,"_",gsub("[^a-zA-Z0-9_]","_",v),"_differences.csv")))
  data.table(comparison=label,variable=v,rows=nrow(m),failures=sum(!ok),maximum_difference=if(all(is.na(x-r)))0 else max(abs(x-r),na.rm=TRUE))
 }))
 CMP[[label]]<<-ans;put(ans,O("validation",paste0(label,".csv")));put(rbindlist(CMP,fill=TRUE),O("validation/comparison_summary.csv"));all(ans$failures==0)
}

# Use the authors’ CPI for the benchmark and national price series for the extension.
preflight<-function(){
 for(y in 1979:2024)need(sprintf("data/raw/replication_sources/NBER/annual/morg%02d.dta",y%%100),"independent NBER")
 for(f in c("totransfer.dta","state_names.dta","cpiursai1977-2016.dta","state_panels_cents_QJE.dta","totalpopulation_1979_2016.dta","state_panels_with3quant1979.dta","VZmw_quarterly_lagsleads_1979_2016.dta","qcew_state_overall_counts_2016.dta"))need(paste0("output/regression_eq1/author/data/",f),"author vintage")
  {
  for(y in 2006:2024)for(m in 1:12)need(sprintf("data/raw/LFS/monthly/pub%02d%02d.csv",m,y%%100),"LFS monthly")
  for(m in 1:12)need(sprintf("data/raw/replication_sources/Canada_LFS_2005/Canada_LFS_2005_%02d.csv",m),"classification only")
  for(f in c("data/raw/replication_sources/CPI/r-cpi-u-rs-allitems.xlsx","data/raw/CPI/Canada/18100004.csv",
   "data/raw/minimum_wage/US/mw_state_monthly.xlsx","data/raw/minimum_wage/US/mw_state_quarterly.xlsx","data/raw/minimum_wage/US/mw_state_changes.xlsx",
   "data/interim/supplementary/canada_minimum_wage_corrected.csv","data/interim/supplementary/canada_minimum_wage_audit_corrections.csv",
   "data/interim/supplementary/us_minimum_wage_changes_2023_2025.csv","data/interim/supplementary/canada_province_real_gdp_basic_prices_2006_2025.csv",
   "data/interim/supplementary/us_state_real_gdp_annual_2006_2025.csv","output/regression_eq1/source_readiness/US_QCEW_quarterly_2006_2024.csv"))need(f)
  for(c in c("US","Canada"))for(m in 1:4)for(k in c("coefficients","covariance","statistics"))
   need(paste0("output/regression_eq1/four_models/",c,"/model",m,"_",k,".csv"),"saved estimate comparison only")
 }
 for(side in c("before","after"))for(k in c("coefficients","covariance","statistics"))need(paste0("output/regression_eq1/results/reference_",side,"_",k,".csv"),"saved author reference only")
 versions<-rbindlist(lapply(pkgs,function(p)data.table(package=p,version=as.character(utils::packageVersion(p)))))
 put(versions,O("validation/package_versions.csv"))
 expected<-fread(file.path(ROOT,"code","validation","versions.csv"))
 versions<-merge(versions,expected,by="package",suffixes=c("_actual","_tested"),all.x=TRUE)
 put(versions,O("validation/version_comparison.csv"))
 put(rbindlist(as.list(SOURCES)),O("validation/source_manifest.csv"));writeLines(capture.output(sessionInfo()),O("logs/R_sessionInfo.txt"))
}
protected_manifest<-function(){
  f <- file.path(ROOT, fread(file.path(ROOT, "code", "validation", "inputs.csv"))$file)

  hashes <- vapply(f,sha,character(1))
  check(all(hashes == fread(file.path(ROOT,"code","validation","inputs.csv"))$sha256), "Input checksum mismatch")
  data.table(path=f,sha256=hashes)
}
verify_integrity<-function(protected){
 s<-rbindlist(as.list(SOURCES));s[,current_sha256:=vapply(path,sha,character(1))]
 s[,unchanged:=sha256==current_sha256];put(s,O("validation/source_integrity.csv"))
 protected[,current_sha256:=vapply(path,sha,character(1))]
 protected[,unchanged:=sha256==current_sha256];put(protected,O("validation/protected_output_integrity.csv"))
 check(all(s$unchanged)&&all(protected$unchanged),"Input changed")
}
hist_prices<-function(){
 x<-rdta("output/regression_eq1/author/data/cpiursai1977-2016.dta")
 d<-melt(x,id.vars="year",measure.vars=paste0("month",1:12),variable.name="v",value.name="raw");d[,month:=as.integer(sub("month","",v))]
 base<-mean(d[year==2016,raw]);d[,cpi:=f32(100*raw/base)];d[,.(year=as.integer(year),month,cpi)]
}
new_prices<-function(country){
 if(country=="US"){
  x<-as.data.table(readxl::read_xlsx(need("data/raw/replication_sources/CPI/r-cpi-u-rs-allitems.xlsx"),skip=5))
  d<-rbindlist(lapply(seq_len(nrow(x)),function(i){y<-suppressWarnings(as.integer(x[[1]][i]));if(is.na(y)||!y%in%2005:2024)return(NULL);data.table(year=y,month=1:12,raw=as.numeric(unlist(x[i,2:13,with=FALSE],use.names=FALSE)))}))
 }else{
  x<-fread(need("data/raw/CPI/Canada/18100004.csv"),select=c("REF_DATE","GEO","Products and product groups","VALUE"))
  d<-x[GEO=="Canada"&get("Products and product groups")=="All-items"&REF_DATE>="2005-01"&REF_DATE<="2024-12",.(year=as.integer(substr(REF_DATE,1,4)),month=as.integer(substr(REF_DATE,6,7)),raw=as.numeric(VALUE))]
 }
 keycheck(d,c("year","month"));check(nrow(d)==240&&!anyNA(d$raw),"Expected 240 months of CPI")
 d[,cpi:=f32(100*raw/mean(raw[year==2016]))];d[]
}

# Count the population before restricting the sample to employees with valid wages.
FIELDS<-c("year","month","intmonth","statenum","stfips","state","earnwt","paidhre","earnhre","earnwke","uhourse","uhours","earnhr","uearnwk","I25a","I25c","I25d","class","class94","age","sex","grade92","lfsr94","ftpt94","hhid","hhnum","lineno","minsamp")
nber<-function(y){
 p<-need(sprintf("data/raw/replication_sources/NBER/annual/morg%02d.dta",y%%100))
 d<-as.data.table(haven::read_dta(p,col_select=tidyselect::any_of(FIELDS)))
 put(data.table(year=y,field=names(d),label=vapply(d,function(x){a<-attr(x,"label");if(is.null(a))""else as.character(a)},character(1))),
     O("validation",paste0("NBER_",y,"_selected_dictionary.csv")))
 if("intmonth"%in%names(d))d[,month:=intmonth]
 if("stfips"%in%names(d))d[,statenum:=stfips]
 if(!"statenum"%in%names(d)){s<-rdta("output/regression_eq1/author/data/state_names.dta");d[,statenum:=s$statenum[match(state,s$censusnum)]]}
 d
}
clean_wage<-function(d,y){
 # Convert hourly pay from cents or divide weekly earnings by usual weekly hours.
 # Use unedited fields to identify imputation in 1989–1993 and account for gaps in flags.
 d<-copy(d);for(v in setdiff(FIELDS,names(d)))d[,(v):=NA_real_]
 h<-gt0(d$I25a);e<-gt0(d$I25d);a<-gt0(d$I25c)
 if(y%in%1989:1993){h<-(is.na(d$uhours)|d$uhours==0)&gt0(d$uhourse);e<-(is.na(d$uearnwk)|d$uearnwk==0)&gt0(d$earnwke);a<-(is.na(d$earnhr)|d$earnhr==0)&gt0(d$earnhre)}
 if(y%in%c(1994,1995)){known<-if(y==1994)rep(FALSE,nrow(d))else d$month>8;h<-h&known;e<-e&known;a<-a&known}
 w<-rep(NA_real_,nrow(d));i<-which(d$paidhre%in%1);w[i]<-f32(d$earnhre[i]/100);i<-which(d$paidhre%in%2);w[i]<-f32(d$earnwke[i]/d$uhourse[i])
 alloc<-(d$paidhre%in%2&(h|e))|(d$paidhre%in%1&a);self<-if(y<=1993)d$class%in%c(5,6)else d$class94%in%c(6,7)
 d[,.(year,month,statenum,earnwt,wage_nominal=w,valid_wage=is.finite(w)&w>0&!alloc&!self,
       allocated=alloc,selfemployed=self,age,sex,grade92,lfsr94,class94,uhourse,ftpt94,I25a,I25c,I25d)]
}
pop<-function(d,weight="earnwt"){
 # Weight monthly population totals by the number of records in each month.
 m<-d[,.(total=f32(sum(get(weight),na.rm=TRUE)),rows=.N),by=.(statenum,year,month)]
 m[,quarterdate:=qd(year,month)];m[,.(population=f32(sum(total*rows)/sum(rows))),by=.(statenum,quarterdate)]
}
counts<-function(d,pr,weight="earnwt"){
 # Deflate wages monthly and pool the tails of the 0.25-unit cells. Average monthly counts.
 d<-merge(d,pr[,.(year,month,cpi)],by=c("year","month"),all.x=TRUE);check(!anyNA(d$cpi),"CPI missing")
 d<-d[valid_wage==TRUE];cents<-f32(f32(d$wage_nominal/(d$cpi/100))*100)
 d[,":="(wagebins=fifelse(cents<125,100,fifelse(cents>=3000,3000,floor(cents/25)*25)),quarterdate=qd(year,month))]
 d[,.(count=sum(as.double(get(weight))/3)),by=.(statenum,quarterdate,wagebins)]
}
author_parts<-function(){
 p<-need("output/regression_eq1/author/data/totransfer.dta")
 id<-digest::digest(list(sha=get(p,SOURCES)$sha256,fields=FIELDS,chunk=settings$chunk))
 dir<-file.path(CACHE,paste0("author_parts_",id));dir.create(dir,showWarnings=FALSE)
 skip<-0L;i<-0L
 repeat{
  d<-as.data.table(haven::read_dta(p,col_select=tidyselect::any_of(FIELDS),skip=skip,n_max=settings$chunk))
  if(!nrow(d))break
  for(y in intersect(unique(d$year),1979:2016))saveRDS(d[year==y],file.path(dir,sprintf("%d_%04d.rds",y,i)),compress=FALSE)
  skip<-skip+nrow(d);i<-i+1L;if(nrow(d)<settings$chunk)break
 }
 dir
}
us_micro<-function(source,years,pr){
 dir <- if (source == "author") author_parts() else NULL
 if (!is.null(dir)) on.exit(unlink(dir,recursive=TRUE),add=TRUE)
 cc<-pp<-flow<-list()
 for(y in years){
  files<-if(source=="author")list.files(dir,pattern=paste0("^",y,"_"),full.names=TRUE)else need(sprintf("data/raw/replication_sources/NBER/annual/morg%02d.dta",y%%100))
  sig<-vapply(files,sha,character(1))
  geo<-need("output/regression_eq1/author/data/state_names.dta")
  z<-cached(paste(source,y,sep="_"),list(files=sig,geography=get(geo,SOURCES)$sha256,prices=pr[year==y],
    clean=body(clean_wage),pop=body(pop),counts=body(counts),reader=body(nber),precision=body(f32)),function(){
   raw<-if(source=="author")rbindlist(lapply(files,readRDS))else nber(y);d<-clean_wage(raw,y)
   list(counts=counts(d,pr),population=pop(raw),flow=data.table(source,year=y,raw=nrow(raw),wage=sum(d$valid_wage),allocated=sum(d$allocated),selfemployed=sum(d$selfemployed)))
  })
  cc[[as.character(y)]]<-z$counts;pp[[as.character(y)]]<-z$population;flow[[as.character(y)]]<-z$flow
 }
 for(i in seq_along(cc)){set(cc[[i]],j="statenum",value=as.numeric(cc[[i]]$statenum));set(pp[[i]],j="statenum",value=as.numeric(pp[[i]]$statenum))}
 list(counts=rbindlist(cc,ignore.attr=TRUE),population=rbindlist(pp,ignore.attr=TRUE),flow=rbindlist(flow))
}
# Keep all 117 wage cells for each observed region and quarter, including empty cells.
panel<-function(x,years){
 shell<-CJ(statenum=sort(unique(x$population$statenum)),quarterdate=seq((min(years)-1960)*4,(max(years)-1960)*4+3),wagebins=seq(100,3000,25))
 d<-merge(shell,x$counts,by=c("statenum","quarterdate","wagebins"),all.x=TRUE);d[is.na(count),count:=0]
 d[,countall:=sum(count),by=.(statenum,quarterdate)];d<-merge(d,x$population,by=c("statenum","quarterdate"),all.x=TRUE)
 d[,":="(year=1960L+quarterdate%/%4,quarter=quarterdate%%4+1L)]
 keycheck(d,c("statenum","quarterdate","wagebins"));check(!anyNA(d$population)&&all(d$population>0),"Missing population");d
}

# Align wages with each new minimum and use the four preceding quarters as year -1.
tile3<-function(x){a<-rep(NA_integer_,length(x));ok<-is.finite(x);if(any(ok)){c<-quantile(x[ok],c(1/3,2/3),type=2,names=FALSE);a[ok]<-1L+(x[ok]>c[1])+(x[ok]>c[2])};a}
lagv<-function(x,n)shift(x,n=abs(n),type=if(n>=0)"lag"else"lead")
# Separate the main events from small and federal increases. Allow exposures to overlap.
design<-function(base,pr,policy,hist=TRUE,country="US"){
 qp<-pr[,.(cpi=if(hist)f32(mean(cpi))else mean32_kahan(cpi)),by=.(quarterdate=qd(year,month))]
 if(!hist){
  reference_price<-rdta(paste0("output/regression_eq1/four_models/",country,"_quarterly_prices_2005_2024.dta"))
  check(compare(reference_price,qp,"quarterdate","cpi",paste0(country,"_quarterly_price_precision"),integer="cpi"),"Quarterly CPI mismatch")
 }
 d<-merge(copy(base),qp,by="quarterdate",all.x=TRUE)
 d<-merge(d,policy[,.(statenum,quarterdate,logmw)],by=c("statenum","quarterdate"),all.x=TRUE)
 check(!anyNA(d$cpi)&&!anyNA(d$logmw),"Incomplete policy or CPI data");setorder(d,statenum,wagebins,quarterdate)
 ids<-CJ(wagebins=sort(unique(d$wagebins)),statenum=sort(unique(d$statenum)));ids[,wagebinstate:=.I];d<-merge(d,ids,by=c("wagebins","statenum"))
 ids<-CJ(wagebins=sort(unique(d$wagebins)),quarterdate=sort(unique(d$quarterdate)));ids[,wagequarterdate:=.I];d<-merge(d,ids,by=c("wagebins","quarterdate"))
 setorder(d,statenum,wagebins,quarterdate)
 d[,":="(MW=f32(exp(logmw)),MW_real=f32(exp(logmw)/(cpi/100)),cleansample=as.integer(!hist|!quarterdate%between%c(136,142)),
  overallpop=population,overallcountpc=f32(count/population),overallcountpcall=f32(countall/population))]
 d[,":="(DMW=f32(MW-shift(MW)),DMW_real=f32(MW_real-shift(MW_real))),by=.(statenum,wagebins)]
 d[,MW_realM25:=f32(MW_real-MW_real%%.25)];d[,candidate:=!is.na(DMW)&DMW>0&!is.na(DMW_real)&DMW_real>.25]
 q<-unique(d[,.(statenum,quarterdate,year,MW,MW_real,MW_realM25,DMW,DMW_real,candidate,countall)]);setorder(q,statenum,quarterdate)
 for(k in 1:4){
  q[,(paste0("future",k)):=lagv(MW_realM25,-k),by=statenum]
  d<-merge(d,q[,c("statenum","quarterdate",paste0("future",k)),with=FALSE],by=c("statenum","quarterdate"))
  b<-d[,{n<-get(paste0("future",k))[1];old<-MW_realM25[1];i<-!is.na(n)&wagebins/100<n&wagebins/100>=old;j<-!is.na(n)&wagebins/100<n
    .(between=if(any(i))f32(sum(count[i]))else NA_real_,below=if(any(j))f32(sum(count[j]))else NA_real_)},by=.(statenum,quarterdate)]
  setorder(b,statenum,quarterdate);b[,":="(between=lagv(between,k),below=lagv(below,k)),by=statenum]
  q[,c(paste0("between",k),paste0("below",k)):=b[,.(between,below)]]
  q[,(paste0("all",k)):=lagv(countall,k),by=statenum];d[,(paste0("future",k)):=NULL]
 }
 e<-q[candidate==TRUE&(hist|year>=2006)]
 e[,belowshare:=f32(rowSums(sapply(.SD,z0))/rowSums(as.matrix(e[,paste0("all",1:4),with=FALSE]))),.SDcols=paste0("between",1:4)]
 e[,":="(toosmall=as.integer(is.finite(belowshare)&belowshare<.02),fedincrease=0L)]
 if(country=="US"){fq<-c(80,84,121,125,147,150,190,194,198);rr<-c(3.10,3.35,3.80,4.25,4.75,5.15,5.85,6.55,7.25)
  for(i in seq_along(fq))e[quarterdate==fq[i]&abs(MW-rr[i])<.00011,fedincrease:=1L]}
 e[,overallcountgroup:=NA_integer_];e[toosmall==0,overallcountgroup:=tile3(belowshare)]
 e[,belowsharegroup:=NA_integer_];e[gt0(overallcountgroup)&fedincrease!=1,belowsharegroup:=tile3(belowshare)];e[,alltreat:=1L]
 good<-e$quarterdate-12>=min(e$quarterdate)&e$quarterdate+19<=max(e$quarterdate)
 for(k in c(-12:-1,1:19))good<-good&!((e$quarterdate+k)%between%c(136,142))
 e[,fullbelowshare:=0L];e[good&gt0(overallcountgroup),fullbelowshare:=tile3(belowshare)]
 ec<-e[,.(statenum,quarterdate,belowshare,toosmall,fedincrease,overallcountgroup,belowsharegroup,fullbelowshare,alltreat)]
 d<-merge(d,ec,by=c("statenum","quarterdate"),all.x=TRUE);for(v in c("overallcountgroup","belowsharegroup","fullbelowshare"))d[is.na(get(v)),(v):=0L]
 setorder(d,statenum,wagebins,quarterdate);main<-d$candidate&gt0(d$overallcountgroup)&!(d$fedincrease%in%1)
 small<-(!is.na(d$DMW_real)&d$DMW_real>0&d$DMW_real<=.25&!is.na(d$DMW)&d$DMW>0)|(d$toosmall%in%1)
 fed<-d$fedincrease%in%1&gt0(d$overallcountgroup)&d$candidate
 for(s in c("m","p"))for(k in if(s=="m")1:7 else 0:7){
  t<-paste0(s,k);w<-d$wagebins/100;a<-d$MW_realM25;i<-if(s=="m")w>=a-k&w<a-k+1 else w>=a+k&w<a+k+1
  d[,tmp:=as.integer(main&i)];d[,(paste0("treat_",t)):=tmp+shift(tmp,1)+shift(tmp,2)+shift(tmp,3),by=.(statenum,wagebins)]
  for(h in c(4,8,12,16)){
   d[,(paste0("F",h,"treat_",t)):=z0(lagv(get(paste0("treat_",t)),-h)),by=.(statenum,wagebins)]
   d[,(paste0("L",h,"treat_",t)):=z0(lagv(get(paste0("treat_",t)),h)),by=.(statenum,wagebins)]}
  d[,(paste0("window_",t)):=get(paste0("F12treat_",t))+get(paste0("F8treat_",t))+get(paste0("F4treat_",t))+get(paste0("treat_",t))+get(paste0("L4treat_",t))+get(paste0("L8treat_",t))+get(paste0("L12treat_",t))+get(paste0("L16treat_",t))]
 }
 for(f in c(FALSE,TRUE))for(s in c("m","p")){
  sel<-if(f)fed else small;i<-if(s=="m")d$wagebins/100>=d$MW_realM25-4&d$wagebins/100<d$MW_realM25 else d$wagebins/100>=d$MW_realM25&d$wagebins/100<d$MW_realM25+5
  d[,tmp:=as.integer(sel&i)];t<-paste0(if(f)"f_"else"_",s);temp<-paste0("tempcont",t);post<-paste0("postcont",t)
  d[,(temp):=tmp+shift(tmp,1)+shift(tmp,2)+shift(tmp,3),by=.(statenum,wagebins)]
  d[,(post):=Reduce("+",lapply(0:19,function(k)lagv(tmp,k))),by=.(statenum,wagebins)]
  d[,(paste0("precont",t)):=z0(lagv(get(temp),-4)),by=.(statenum,wagebins)]
  d[,(paste0("earlycont",t)):=z0(lagv(get(temp),-12)+lagv(get(temp),-8)),by=.(statenum,wagebins)];d[is.na(get(post)),(post):=0]
 }
 d[,tmp:=NULL]
 if(hist)d[,wtoverall1979:=fifelse(cleansample==1,f32(population),NA_real_)]else{d<-d[year%in%2006:2024];d[,wtoverall2006:=f32(population)]}
 put(ec,O("data",paste0(country,if(hist)"_historical"else"_extension","_events.csv")));setorder(d,statenum,quarterdate,wagebins);d
}

BINS<-c(paste0("m",4:1),paste0("p",0:4))
PRE<-unlist(lapply(c(12,8),function(q)paste0("F",q,"treat_",BINS)))
POST<-unlist(lapply(c(0,4,8,12,16),function(q)paste0(if(q==0)""else paste0("L",q),"treat_",BINS)))
CAT<-unlist(lapply(c("","f"),function(f)unlist(lapply(c("m","p"),function(s)paste0(c("postcont","precont","earlycont"),f,"_",s)))))
WINDOW<-paste0("window_",BINS)
# Calibrate US survey employment counts to state totals from the QCEW.
calibrate<-function(d,hist=TRUE,country="US"){
 d<-copy(d)
 if(country=="US"){
  if(hist){q<-rdta("output/regression_eq1/author/data/qcew_state_overall_counts_2016.dta");q[,":="(statenum=statefips,quarterdate=(year-1960)*4+quarter-1)]}
  else{q<-fread(need("output/regression_eq1/source_readiness/US_QCEW_quarterly_2006_2024.csv"));q[,quarterdate:=(year-1960)*4+quarter-1]}
  d<-merge(d,q[,.(statenum,quarterdate,emp)],by=c("statenum","quarterdate"),all.x=TRUE);check(!anyNA(d$emp),"QCEW missing")
  d[,calibration:=fifelse(emp!=0,emp/countall,1)];d[,count:=count*calibration];d[emp!=0,overallcountpcall:=f32(emp/population)]
 }else d[,calibration:=1]
 d[,overallcountpc:=f32(count/population)];d
}
regress<-function(d,controls=character(),hist=FALSE){
 # Absorb region-by-wage and quarter-by-wage effects before estimating the event coefficients.
 # Use less than high school as the education reference group and log real GDP as a control.
 wt<-if(hist)"wtoverall1979"else"wtoverall2006"
 required<-c("statenum","wagebinstate","wagequarterdate","overallcountpc",wt,PRE,POST,WINDOW,CAT,controls)
 if(hist)required<-c(required,"cleansample","year")
 x<-d[,..required]
 vars<-c(PRE,POST,WINDOW,controls);map<-setNames(vars,vars)
 for(v in CAT){
  values<-sort(unique(x[[v]][!is.na(x[[v]])]))
  if(length(values)>1)for(k in values[-1]){
   nm<-paste0("cat_",v,"_",k);x[,(nm):=as.double(get(v)==k)];vars<-c(vars,nm);map[nm]<-paste0(k,".",v)
  }
 }
 keep<-complete.cases(x[,c("overallcountpc",wt,vars),with=FALSE]);if(hist)keep<-keep&x$cleansample==1&x$year>=1979
 x<-x[keep];x[,w:=get(wt)/mean(get(wt))]
 f<-as.formula(paste("overallcountpc ~",paste(vars,collapse="+"),"| wagebinstate + wagequarterdate"))
 fit<-fixest::feols(f,data=x,weights=~w,fixef.rm="none",demeaned=TRUE,fixef.tol=1e-10,fixef.iter=100000,collin.tol=1e-12,nthreads=settings$threads,notes=FALSE)
 X<-fit$X_demeaned;b<-coef(fit);u<-residuals(fit)
 if(!identical(colnames(X),names(b))) X<-X[,names(b),drop=FALSE]
 demeaned_y<-fit$y_demeaned
 omitted<-fit$collin.var
 rm(fit);gc()
 bread<-solve(crossprod(X,x$w*X));gc()
 scores<-rowsum(X*(x$w*u),x$statenum,reorder=TRUE)
 G<-uniqueN(x$statenum);N<-nrow(x);rank<-length(b);dfa<-uniqueN(x$wagequarterdate)-1L
 q<-G/(G-1)*(N-1)/(N-1-dfa-rank);V<-q*bread%*%crossprod(scores)%*%bread
 raw_names<-names(b);names(b)<-unname(map[raw_names]);dimnames(V)<-list(names(b),names(b))
 rss<-sum(x$w*u^2);ym<-weighted.mean(x$overallcountpc,x$w);tss<-sum(x$w*(x$overallcountpc-ym)^2);wtss<-sum(x$w*demeaned_y^2)
 true_rank<-uniqueN(x$wagebinstate)+uniqueN(x$wagequarterdate)-uniqueN(x$wagebins)+length(b)
 adjustment_df<-N-(uniqueN(x$wagebinstate)+uniqueN(x$wagequarterdate)-1+length(b))
 stats<-data.table(statistic=c("N","N_clust","df_r","df_a","rank","rss","tss","r2","r2_a","r2_within","r2_a_within","residual_df"),
  value=c(N,G,G-1,dfa,rank,rss,tss,1-rss/tss,1-(rss/adjustment_df)/(tss/(N-1)),1-rss/wtss,1-(rss/adjustment_df)/(wtss/(adjustment_df+length(b))),N-true_rank))
 mx<-vapply(raw_names,function(v)weighted.mean(x[[v]],x$w),numeric(1))
 intercept<-ym-sum(mx*as.numeric(b));cross_intercept<-as.vector(-V%*%mx)
 iv<-as.numeric(crossprod(mx,V%*%mx))
 list(b=b,V=V,stats=stats,fit=list(collin.var=omitted),x=x,X=X,bread=bread,u=u,q=q,raw_names=raw_names,map=map,
      intercept=list(estimate=intercept,se=sqrt(iv),cross=cross_intercept,variance=iv))
}
export_fit<-function(fit,label){
 put(data.table(term=names(fit$b),coefficient=as.numeric(fit$b),se=sqrt(diag(fit$V))),O("models",paste0(label,"_coefficients.csv")))
 v<-as.data.table(as.table(fit$V));setnames(v,c("row_term","column_term","value"));put(v,O("models",paste0(label,"_covariance.csv")))
 put(fit$stats,O("models",paste0(label,"_statistics.csv")));put(data.table(omitted=as.character(fit$fit$collin.var)),O("models",paste0(label,"_omitted.csv")))
}
check_fit<-function(fit,prefix,label,terms=NULL){
 a<-fread(need(paste0(prefix,"_coefficients.csv"),"saved reference only"),na.strings=c("","."))
 allnames<-a$term;if(!is.null(terms))a<-a[term%in%terms]
 omitted<-a[se==0];put(omitted,O("validation",paste0(label,"_reference_omitted.csv")))
 check(!nrow(omitted)||all(omitted$coefficient==0),"Nonzero omitted coefficient")
 a<-a[se!=0]
 b<-data.table(term=names(fit$b),coefficient=as.numeric(fit$b),se=sqrt(diag(fit$V)));b<-b[term%in%a$term]
 if("_cons"%in%a$term)b<-rbind(b,data.table(term="_cons",coefficient=fit$intercept$estimate,se=fit$intercept$se))
 ok<-compare(a,b,"term",c("coefficient","se"),paste0(label,"_b"))
 av<-fread(need(paste0(prefix,"_covariance.csv"),"saved reference only"))
 av[,":="(row_term=allnames[row],column_term=allnames[column])]
 av<-av[row_term%in%a$term&column_term%in%a$term,.(row_term,column_term,value)]
 bv<-as.data.table(as.table(fit$V));setnames(bv,c("row_term","column_term","value"));bv<-bv[row_term%in%a$term&column_term%in%a$term]
 if("_cons"%in%a$term){
  cross<-data.table(row_term=names(fit$b),column_term="_cons",value=fit$intercept$cross)
  bv<-rbind(bv,cross,data.table(row_term="_cons",column_term=names(fit$b),value=fit$intercept$cross),data.table(row_term="_cons",column_term="_cons",value=fit$intercept$variance))
 }
 ov<-compare(av,bv,c("row_term","column_term"),"value",paste0(label,"_V"))
 # The omitted coefficients and their covariance terms are zero by construction.
 ord<-if(is.null(terms))allnames else allnames[allnames%in%c(terms,"o.one")]
 fullv<-matrix(0,length(ord),length(ord),dimnames=list(ord,ord))
 for(i in seq_len(nrow(bv)))if(bv$row_term[i]%in%ord&&bv$column_term[i]%in%ord)fullv[bv$row_term[i],bv$column_term[i]]<-bv$value[i]
 fullb<-setNames(rep(0,length(ord)),ord)
 fullb[b$term]<-b$coefficient
 put(data.table(term=ord,coefficient=as.numeric(fullb),se=sqrt(diag(fullv))),O("models",paste0(label,"_reference_order_coefficients.csv")))
 nv<-as.data.table(as.table(fullv));setnames(nv,c("row_term","column_term","value"));put(nv,O("models",paste0(label,"_reference_order_covariance.csv")))
 rv<-fread(P(paste0(prefix,"_covariance.csv")));rv[,":="(row_term=allnames[row],column_term=allnames[column])]
 rv<-rv[row_term%in%ord&column_term%in%ord,.(row_term,column_term,value)]
 ov<-compare(rv,nv,c("row_term","column_term"),"value",paste0(label,"_full_V"))&&ov
 st<-fread(need(paste0(prefix,"_statistics.csv"),"saved reference only"));sc<-c("N","N_clust","df_r")
 os<-compare(st[statistic%in%sc],fit$stats[statistic%in%sc],"statistic","value",paste0(label,"_integers"),"value")
 if(is.null(terms)){
  mm<-merge(st[statistic%in%c("r2","r2_a","r2_within","r2_a_within","df_a","rank")],fit$stats,by="statistic",suffixes=c("_ref","_new"))
  mm[,pass:=abs(value_new-value_ref)<=fifelse(statistic%in%c("df_a","rank"),0,settings$atol+settings$rtol*abs(value_ref))]
  put(mm,O("validation",paste0(label,"_fit_statistics.csv")));os<-os&&all(mm$pass)
 }
 ok&&ov&&os
}
conditional<-function(fit,terms){
 k<-match(terms,names(fit$b));check(!anyNA(k),"Omitted event coefficient")
 b<-fit$b[k];delta<-as.numeric(crossprod(b,solve(fit$bread[k,k,drop=FALSE],b)))
 rss<-fit$stats[statistic=="rss",value];df<-fit$stats[statistic=="residual_df",value]
 data.table(rss=rss,restricted_rss=rss+delta,residual_df=df,r2_within=delta/(rss+delta),r2_a_within=1-(rss/df)/((rss+delta)/(df+length(k))))
}

# Reconstruct the 1979–2016 benchmark independently from the authors’ data and NBER MORG.
historical<-function(){
 pr<-hist_prices();pol<-rdta("output/regression_eq1/author/data/VZmw_quarterly_lagsleads_1979_2016.dta")
 refpath<-need("output/regression_eq1/author/data/state_panels_with3quant1979.dta")
 available<-names(haven::read_dta(refpath,n_max=0))
 core<-c("statenum","quarterdate","wagebins","year","count","countall","population","overallpop","overallcountpc","overallcountpcall","cleansample","wtoverall1979","wagebinstate","wagequarterdate","MW","DMW","MW_real","DMW_real","MW_realM25","overallcountgroup","belowsharegroup","fullbelowshare","fedincrease","belowshare","toosmall","alltreat")
 selected<-unique(c(intersect(core,available),grep("^(treat_|[FL](4|8|12|16)treat_|postcont|precont|earlycont|window_)",available,value=TRUE)))
 okall<-TRUE;fits<-list()
 for(src in c("author","nber")){
raw<-us_micro(src,1979:2016,pr);put(raw$flow,O("data",paste0(src,"_sample_flow.csv")))
  base<-panel(raw,1979:2016);des<-design(base,pr,pol,TRUE,"US")
  rm(raw,base);gc()
  ref<-as.data.table(haven::read_dta(refpath,col_select=tidyselect::all_of(selected)))
  cols<-intersect(c("year","count","countall","population","overallpop","overallcountpc","overallcountpcall","cleansample","wtoverall1979","wagebinstate","wagequarterdate","MW","DMW","MW_real","DMW_real","MW_realM25","overallcountgroup","belowsharegroup","fullbelowshare","fedincrease","belowshare","toosmall","alltreat",
    grep("^(treat_|[FL](4|8|12|16)treat_|postcont|precont|earlycont|window_)",names(des),value=TRUE)),names(ref))
  ints<-setdiff(cols,c("count","countall","population","overallpop","overallcountpc","overallcountpcall","wtoverall1979","MW","DMW","MW_real","DMW_real","MW_realM25","belowshare"))
  pass<-compare(ref,des,c("statenum","quarterdate","wagebins"),cols,paste0(src,"_historical_panel"),ints);okall<-okall&&pass
  rm(ref);gc()
  if(src=="nber"){
   prior<-readRDS(O("data/author_historical.rds"))
   pass<-compare(prior,des,c("statenum","quarterdate","wagebins"),cols,"new_nber_vs_author",ints)
   okall<-okall&&pass
   rm(prior);gc()
   unlink(O("data/author_historical.rds"))
  }
  cal<-calibrate(des,TRUE,"US")
  fit<-regress(cal,hist=TRUE);export_fit(fit,paste0(src,"_historical"))
  for(side in c("before","after")){
   block<-if(side=="before")PRE else POST
   pass<-check_fit(fit,paste0("output/regression_eq1/results/reference_",side),paste0(src,"_historical_",side),block);okall<-okall&&pass
   cs<-conditional(fit,block);cs[,event_block:=side];put(cs,O("models",paste0(src,"_",side,"_conditional_within.csv")))
   N<-nrow(fit$x);rss<-cs$rss;tss<-fit$stats[statistic=="tss",value]
   legacy_tss<-tss+sum(fit$x$wtoverall1979*fit$x$overallcountpc)^2/N
   legacy_df<-N-fit$stats[statistic=="df_a",value]-length(fit$b)-uniqueN(fit$x$wagebinstate)
   legacy<-data.table(statistic=c("N","r2","r2_a","r2_within","r2_a_within","df_r","N_clust","df_a","rank"),
    value=c(N,1-rss/legacy_tss,1-(rss/legacy_df)/(legacy_tss/N),1-rss/cs$restricted_rss,
      1-(rss/legacy_df)/(cs$restricted_rss/(legacy_df+length(block))),50,uniqueN(fit$x$statenum),
      fit$stats[statistic=="df_a",value]+length(fit$b)-length(block),length(block)))
   put(legacy,O("models",paste0(src,"_",side,"_legacy_comparable_statistics.csv")))
   rs<-fread(need(paste0("output/regression_eq1/results/reference_",side,"_statistics.csv")))
   mm<-merge(rs,legacy,by="statistic",suffixes=c("_ref","_new"))
   mm[,pass:=abs(value_new-value_ref)<=fifelse(statistic%in%c("N","df_r","N_clust","df_a","rank"),0,settings$atol+settings$rtol*abs(value_ref))]
   put(mm,O("validation",paste0(src,"_",side,"_legacy_statistics.csv")));okall<-okall&&all(mm$pass)
  }
  cal[,wtoverall2006:=wtoverall1979]
  nn<-normalizers(cal,hist=TRUE);ef<-effects(fit,nn,"US",1)$summary
  put(ef,O("models",paste0(src,"_historical_effects.csv")))
  rr<-fread(need("output/regression_eq1/nber_historical/published_table_metrics.csv","saved published transformations only"))[source=="saved"]
  names_map<-c(missing="missing_jobs",excess="excess_jobs",affected_employment="employment_change",mw_elasticity="mw_elasticity",wage="wage_change")
  ee<-ef[metric%in%names(names_map),.(metric=unname(names_map[metric]),estimate,se)]
  okall<-compare(rr[,.(metric,estimate,se)],ee,"metric",c("estimate","se"),paste0(src,"_published_effects"))&&okall
  published<-data.table(metric=names(names_map),b=c(-.018,.021,.028,.024,.068),s=c(.004,.003,.029,.025,.010))
  published<-merge(published,ef,by="metric")
  published[,rounded_match:=round(estimate,3)==b&round(se,3)==s]
  put(published,O("validation",paste0(src,"_published_rounding.csv")));okall<-okall&&all(published$rounded_match)
  x<-fit$x;N<-nrow(x);rss<-sum(x$w*fit$u^2);tss<-fit$stats[statistic=="tss",value]
  legacy<-tss+sum(x$wtoverall1979*x$overallcountpc)^2/N
  put(data.table(statistic=c("centered_r2","legacy_uncentered_r2"),value=c(1-rss/tss,1-rss/legacy)),O("models",paste0(src,"_historical_r2_definitions.csv")))
  fits[[src]]<-list(b=fit$b,V=fit$V,stats=fit$stats)
  if (src == "author") saveRDS(des, O("data/author_historical.rds"), compress = FALSE)
  rm(des,cal,fit,x);gc()
 }
 af<-fread(O("data/author_sample_flow.csv"));nf<-fread(O("data/nber_sample_flow.csv"))
 okall<-compare(af,nf,"year",c("raw","wage","allocated","selfemployed"),"annual_sample_flow",c("raw","wage","allocated","selfemployed"))&&okall
 saveRDS(fits,O("models/historical_estimates.rds"))
 jwrite(list(status=if(okall)"PASS"else"FAIL",fresh_R_computation=TRUE,extension_allowed=okall),O("validation/historical_gate.json"))
 if(!okall)stop("US benchmark failed",call.=FALSE)
  invisible(fits)
}

# Use 2005 only for event classification. Estimate the extension on 2006–2024 outcomes.
REGCA<-data.table::data.table(region=c(10,11,12,13,24,35,46,47,48,59),abbr=c("NL","PE","NS","NB","QC","ON","MB","SK","AB","BC"),
 name=c("Newfoundland and Labrador","Prince Edward Island","Nova Scotia","New Brunswick","Quebec","Ontario","Manitoba","Saskatchewan","Alberta","British Columbia"))
normalize_us<-function(y){
 d<-clean_wage(nber(y),y)
 edu<-fcase(d$grade92%between%c(31,38),1L,d$grade92==39,2L,d$grade92%between%c(40,42),3L,d$grade92%between%c(43,46),4L,default=NA_integer_)
 z<-d[,.(year,month,statefips=statenum,age,orgwgt=earnwt,educ=edu,
  lfstat=fcase(lfsr94%in%c(1,2),1L,lfsr94%in%c(3,4),2L,default=3L),cow1=class94,
  wageotc_noadj=fifelse(valid_wage,wage_nominal,NA_real_),hoursu1=uhourse,ftptstat=ftpt94,
  female=as.integer(sex==2),a_earnhour=as.integer(gt0(I25c)),a_weekpay=as.integer(gt0(I25d)),
  tc_earnhour=NA_real_,tc_weekpay=NA_real_)]
 dir.create(O("data/normalized"),showWarnings=FALSE)
 haven::write_dta(z,O("data/normalized",paste0("NBER_",y,".dta")));z
}
canada_micro<-function(years,pr){
 cc<-pp<-flows<-list()
 for(y in years){
  fs<-vapply(1:12,function(m)need(if(y==2005)sprintf("data/raw/replication_sources/Canada_LFS_2005/Canada_LFS_2005_%02d.csv",m)else sprintf("data/raw/LFS/monthly/pub%02d%02d.csv",m,y%%100)),character(1))
  z<-cached(paste0("Canada_",y),list(files=vapply(fs,sha,character(1)),prices=pr[year==y],counts=body(counts),pop=body(pop)),function(){
   ds<-lapply(1:12,function(m){
    d<-fread(fs[m]);d<-d[PROV%in%REGCA$region&AGE_12%in%1:12]
    w<-if(y==2005)"FWEIGHT"else"FINALWT";wage<-f32(d$HRLYEARN/if(y==2005)1 else 100)
    valid<-d$LFSSTAT%in%c(1,2)&d$COWMAIN%in%c(1,2)&is.finite(wage)&wage>0
    eg<-if(y==2005)rep(NA_integer_,nrow(d))else fcase(d$EDUC%in%0:1,1L,d$EDUC==2,2L,d$EDUC%in%3:4,3L,d$EDUC%in%5:6,4L)
    d[,.(year=as.integer(SURVYEAR),month=as.integer(SURVMNTH),statenum=PROV,earnwt=as.double(get(w)),
          wage_nominal=wage,valid_wage=valid,education_group=eg,
          employed=LFSSTAT%in%c(1,2),unemployed=LFSSTAT==3)]
   })
   d<-rbindlist(ds);check(all(gt0(d$earnwt)),"Missing LFS weight")
   list(counts=counts(d,pr),population=pop(d),
        controls=if(y==2005)NULL else d[,.(less_hs_share=sum(earnwt[education_group==1])/sum(earnwt),
          hs_share=sum(earnwt[education_group==2])/sum(earnwt),postsecondary_share=sum(earnwt[education_group==3])/sum(earnwt),
          university_share=sum(earnwt[education_group==4])/sum(earnwt)),by=.(statenum,quarterdate=qd(year,month))],
        flow=data.table(year=y,raw=nrow(d),wage=sum(d$valid_wage)))
  })
  cc[[as.character(y)]]<-z$counts;pp[[as.character(y)]]<-z$population;flows[[as.character(y)]]<-z$flow
  if(y>=2006){dir.create(O("data/controls"),showWarnings=FALSE);saveRDS(z$controls,O("data/controls",paste0("Canada_",y,".rds")))}

 }
 list(counts=rbindlist(cc),population=rbindlist(pp),flow=rbindlist(flows))
}
education_us<-function(){
 rbindlist(lapply(2006:2024,function(y){
  d<-nber(y);d<-d[gt0(earnwt)]
  d[,edu:=fcase(grade92%between%c(31,38),1L,grade92==39,2L,grade92%between%c(40,42),3L,grade92%between%c(43,46),4L)]
  check(!anyNA(d$edu),"Missing US education group")
  d[,.(less_hs_share=sum(earnwt[edu==1])/sum(earnwt),hs_share=sum(earnwt[edu==2])/sum(earnwt),
        postsecondary_share=sum(earnwt[edu==3])/sum(earnwt),university_share=sum(earnwt[edu==4])/sum(earnwt)),
    by=.(statenum,quarterdate=qd(year,month))]
 }))
}
# Assign annual real GDP to each quarter of the corresponding year.
gdp_controls<-function(country,edu){
 if(country=="US")g<-fread(need("data/interim/supplementary/us_state_real_gdp_annual_2006_2025.csv"))[,.(statenum=as.integer(statefips),year,real_gdp)]
 else g<-fread(need("data/interim/supplementary/canada_province_real_gdp_basic_prices_2006_2025.csv"))[,.(statenum=province_code,year=as.integer(REF_DATE),real_gdp=VALUE)]
 edu[,year:=1960+quarterdate%/%4];d<-merge(edu,g[year%in%2006:2024],by=c("statenum","year"),all.x=TRUE)
 check(!anyNA(d$real_gdp)&&all(d$real_gdp>0),"Missing GDP")
 d[,log_real_gdp:=log(real_gdp)];keycheck(d,c("statenum","quarterdate"));d
}

# Use the rate on the 15th for descriptive statistics and the quarterly maximum for events.
policy_extension<-function(country,pr){
 if(country=="Canada"){
  h<-fread(need("data/interim/supplementary/canada_minimum_wage_corrected.csv"))
  fix<-fread(need("data/interim/supplementary/canada_minimum_wage_audit_corrections.csv"))
  for(i in seq_len(nrow(fix))){
   a<-fix[i];dates<-na.omit(c(a$effective_date,a$replaces_effective_date));h<-h[!(jurisdiction==a$jurisdiction&effective_date%in%dates)]
   h<-rbind(h,data.table(jurisdiction=a$jurisdiction,effective_date=a$effective_date,wage=a$wage),fill=TRUE)
  }
  h<-merge(h,REGCA,by.x="jurisdiction",by.y="name");h<-h[,.(region,effective=as.IDate(effective_date),rate=as.numeric(gsub("[$,]","",wage)))]
  reg<-REGCA
 }else{
  h0<-as.data.table(readxl::read_xlsx(need("data/raw/minimum_wage/US/mw_state_monthly.xlsx")))
  reg<-unique(h0[,.(region=as.integer(get("State FIPS Code")),abbr=get("State Abbreviation"),name=Name)])
  h<-h0[get("Monthly Date")=="2005m9",.(region=as.integer(get("State FIPS Code")),effective=as.IDate("2005-09-30"),rate=round(get("Monthly State Maximum"),2))]
  z<-as.data.table(readxl::read_xlsx(need("data/raw/minimum_wage/US/mw_state_changes.xlsx")))
  z[,effective:=as.IDate(sprintf("%04d-%02d-%02d",year,month,day))]
  h<-rbind(h,z[effective>=as.IDate("2005-10-01")&effective<=as.IDate("2022-12-31"),.(region=as.integer(get("State FIPS Code")),effective,rate=round(mw,2))])
  z<-merge(fread(need("data/interim/supplementary/us_minimum_wage_changes_2023_2025.csv")),reg,by.x="state_abbr",by.y="abbr")
  h<-rbind(h,z[as.IDate(effective_date)<=as.IDate("2024-12-31"),.(region,effective=as.IDate(effective_date),rate=minimum_wage)])
 }
 h<-h[,.(rate=max(rate)),by=.(region,effective)];setkey(h,region,effective)
 dates<-as.IDate(seq(as.Date(if(country=="US")"2005-10-01"else"2005-01-01"),as.Date("2024-12-31"),by="day"))
 daily<-CJ(region=reg$region,date=dates);daily[,mw:=h[.SD,on=.(region,effective=date),roll=TRUE,rate]]
 if(country=="US")daily[,mw:=pmax(mw,fcase(date<as.IDate("2007-07-24"),5.15,date<as.IDate("2008-07-24"),5.85,date<as.IDate("2009-07-24"),6.55,default=7.25))]
 check(!anyNA(daily$mw),"Missing daily minimum wage")
 daily[,":="(year=as.integer(format(date,"%Y")),month=as.integer(format(date,"%m")))]
 q<-daily[,.(mw_quarter_max=max(mw)),by=.(region,year,quarter=(month-1L)%/%3L+1L)]
 if(country=="US"){
  h05<-as.data.table(readxl::read_xlsx(need("data/raw/minimum_wage/US/mw_state_quarterly.xlsx")))
  h05<-h05[substr(get("Quarterly Date"),1,4)=="2005",.(region=as.integer(get("State FIPS Code")),year=2005L,
    quarter=as.integer(substr(get("Quarterly Date"),6,6)),mw_quarter_max=round(pmax(get("Quarterly Federal Maximum"),get("Quarterly State Maximum")),2))]
  q<-rbind(h05,q[year>=2006])
 }
 q[,":="(statenum=region,quarterdate=(year-1960)*4+quarter-1,logmw=f32(log(mw_quarter_max)))]
 price_base<-mean(pr[year==2016,raw])
 cp<-pr[,.(cpi_quarter_mean=100*mean(raw)/price_base),by=.(quarterdate=qd(year,month))]
 q<-merge(q,cp,by="quarterdate");q[,mw_quarter_max_real_2016:=mw_quarter_max*100/cpi_quarter_mean]
 setorder(q,region,quarterdate);q[,increase:=mw_quarter_max-shift(mw_quarter_max),by=region]
 q[,quarter_id:=quarterdate+1960L*4L]
 q[,":="(quarters_before=quarter_id-2006L*4L,quarters_after=2024L*4L+3L-quarter_id)]
 put(q,O("data",paste0(country,"_policy_2005_2024.csv")));list(policy=q,regions=reg,daily=daily)
}

# Scale the shortfall and excess by pre-event employment. Divide their sum by the affected share.
float_cumsum<-function(x){a<-numeric(length(x));if(length(x)){a[1]<-x[1];if(length(x)>1)for(i in 2:length(x))a[i]<-f32(a[i-1]+x[i])};a}
float_panel_cumsum<-function(x){
 check(length(x)%%117==0,"Incomplete wage bins")
 m<-matrix(x,ncol=117,byrow=TRUE)
 for(j in 2:117)m[,j]<-f32(m[,j-1]+m[,j])
 as.vector(t(m))
}
normalizers<-function(d,hist=FALSE){
 wmmean<-function(x,w){i<-is.finite(x)&is.finite(w)&w>0;sum(x[i]*w[i])/sum(w[i])}
 d<-copy(d);setorder(d,statenum,wagebins,quarterdate)
 d[,event:=!(fedincrease%in%1)&gt0(overallcountgroup)]
 lead<-below<-rep(FALSE,nrow(d))
 for(k in 1:4){
  d[,evlead:=lagv(event,-k),by=.(statenum,wagebins)]
  d[,anchorlead:=lagv(MW_realM25,-k),by=.(statenum,wagebins)]
  good<-d$evlead%in%TRUE;lead<-lead|good;below<-below|(good&!is.na(d$anchorlead)&(d$wagebins+25)/100==d$anchorlead)
 }
 w<-d$wtoverall2006;E<-wmmean(d$overallcountpcall[lead],w[lead])
 mwc<-wmmean(d$DMW_real[d$event],w[d$event])
 d[,next_event:=lagv(event,-1),by=.(statenum,wagebins)]
 denkeep<-d$next_event%in%TRUE|(hist&is.na(d$next_event))
 g<-mwc/wmmean(d$MW_real[denkeep],w[denkeep])
 d[,prebelow:=below];setorder(d,statenum,quarterdate,wagebins)
 d[,":="(cp=f32(count/population),wb=f32(wagebins*count/(100*population)))]
 check(all(d[,.N,by=.(statenum,quarterdate)]$N==117),"Expected 117 bins")
 d[,":="(cumcp=float_panel_cumsum(cp),cumwb=float_panel_cumsum(wb))]
 Ebelow<-wmmean(d$cumcp[d$prebelow],d$wtoverall2006[d$prebelow])
 EWB<-wmmean(d$cumwb[d$prebelow],d$wtoverall2006[d$prebelow])
 wm<-wmmean(d$wagebins[d$treat_p0%in%1],d$wtoverall2006[d$treat_p0%in%1])/100
 c(E=E,B=Ebelow/E,EWB=EWB,wagemult=wm,mwpc=g)
}
contrast<-function(fit,terms,scale=1){
 c<-setNames(rep(0,length(fit$b)),names(fit$b));check(all(terms%in%names(c)),"Missing policy coefficient");c[terms]<-scale;c
}
linear_result<-function(fit,c){
 b<-sum(c*fit$b);se<-sqrt(as.numeric(crossprod(c,fit$V%*%c)));df<-fit$stats[statistic=="df_r",value];crit<-qt(.975,df)
 data.table(estimate=b,se=se,p=2*pt(-abs(b/se),df),lower=b-crit*se,upper=b+crit*se)
}
# Average years 0–4 and use the full covariance matrix for the resulting contrasts.
effects<-function(fit,norm,country,model){
 lo<-grep("^(L(4|8|12|16))?treat_m[1-4]$",names(fit$b),value=TRUE)
 hi<-grep("^(L(4|8|12|16))?treat_p[0-4]$",names(fit$b),value=TRUE)
 cb<-contrast(fit,lo,.8/norm["E"]);ca<-contrast(fit,hi,.8/norm["E"]);ce<-(cb+ca)/norm["B"]
 cmw<-(cb+ca)/norm["mwpc"];cwb<-(cb+ca)*0
 for(k in names(cwb)){
  if(k%in%c(lo,hi)){s<-sub("^.*treat_","",k);j<-as.numeric(sub("[mp]","",s));cwb[k]<-.8/norm["EWB"]*(norm["wagemult"]+if(substr(s,1,1)=="m")-j else j)}
 }
 emp<-sum(ce*fit$b);wb<-sum(cwb*fit$b);wage<-(wb-emp)/(1+emp)
 gw<-(cwb-ce)/(1+emp)-(wb-emp)*ce/(1+emp)^2
 labor<-emp/wage;gl<-ce/wage-emp*gw/wage^2
 rows<-lapply(c("missing","excess","affected_employment","mw_elasticity"),function(k){
  cc<-switch(k,missing=cb,excess=ca,affected_employment=ce,mw_elasticity=cmw);r<-linear_result(fit,cc);r[,metric:=k];r})
 for(k in c("wage","labor")){
  b<-if(k=="wage")wage else labor;grad<-if(k=="wage")gw else gl
  se<-sqrt(as.numeric(crossprod(grad,fit$V%*%grad)));df<-fit$stats[statistic=="df_r",value]
  rows[[length(rows)+1]]<-data.table(estimate=b,se=se,p=2*pt(-abs(b/se),df),lower=b-qt(.975,df)*se,upper=b+qt(.975,df)*se,metric=k)
 }
 out<-rbindlist(rows);out[,":="(country=country,model=model)]
 dynamics<-rbindlist(lapply(-3:4,function(t)rbindlist(lapply(c("missing","excess","net"),function(s){
  if(t==-1)r<-data.table(estimate=0,se=0,p=NA_real_,lower=0,upper=0)
  else{
   tag<-if(t<0)paste0("F",-4*t)else if(t==0)""else paste0("L",4*t)
   terms<-paste0(tag,"treat_",if(s=="missing")BINS[1:4]else if(s=="excess")BINS[5:9]else BINS)
   r<-linear_result(fit,contrast(fit,terms,4/norm["E"]))
  }
  r[,":="(country=country,model=model,event_year=t,series=s)];r
 }))))
 list(summary=out,dynamics=dynamics,contrasts=list(missing=cb,excess=ca,affected_employment=ce))
}

# Use a null-imposed wild cluster bootstrap with Webb weights for the ten Canadian provinces.
# Combine province-level restricted residuals and recompute the test statistic for each draw.
wild_test<-function(fit,c,draws){
 X<-fit$X;w<-fit$x$w;b<-as.numeric(fit$b);u<-fit$u;bread<-fit$bread
 ic<-as.vector(bread%*%c);variance<-sum(c*ic);observed<-sum(c*b)
 restricted<-u+as.vector(X%*%ic)/variance*observed
 cluster<-match(fit$x$statenum,sort(unique(fit$x$statenum)));G<-max(cluster)
 raw<-restricted*diag(G)[cluster,,drop=FALSE]
 delta<-bread%*%crossprod(X,w*raw)
 pr<-fixest::demean(raw,f=list(fit$x$wagebinstate,fit$x$wagequarterdate),weights=w,tol=1e-10,iter=100000,nthreads=settings$threads)
 residual_basis<-pr-X%*%delta
 influence<-rowsum((w*as.vector(X%*%ic))*residual_basis,cluster,reorder=TRUE)
 numer<-as.vector(crossprod(c,delta)%*%draws);denom<-sqrt(fit$q*colSums((influence%*%draws)^2))
 good<-is.finite(denom)&denom>1e-25;ts<-numer[good]/denom[good]
 se<-sqrt(as.numeric(crossprod(c,fit$V%*%c)));t<-observed/se
 p<-mean(abs(ts)>abs(t)+1e-10)
 list(estimate=observed,se=se,t=t,p=p,reps=ncol(draws),feasible=sum(good),MC_SE=sqrt(p*(1-p)/sum(good)),distribution=ts)
}
bootstrap_canada<-function(fit,e,model){
 RNGkind("Mersenne-Twister","Inversion","Rejection");set.seed(settings$seed+model)
 vals<-c(-sqrt(1.5),-1,-sqrt(.5),sqrt(.5),1,sqrt(1.5))
 draws<-matrix(sample(vals,10*settings$reps,replace=TRUE),nrow=10)
 saveRDS(draws,O("models",paste0("Canada_model",model,"_Webb_draws.rds")))
 rows<-lapply(names(e$contrasts),function(k){
  a<-wild_test(fit,e$contrasts[[k]],draws);b<-wild_test(fit,e$contrasts[[k]],draws)
  check(identical(a$p,b$p),"Bootstrap mismatch")
  a$distribution<-NULL;r<-as.data.table(a);r[,":="(model=model,metric=k,seed=settings$seed+model,clusters=10,weight_type="Webb six-point",null_imposed=TRUE)];r
 })
 ans<-rbindlist(rows)
 old<-fread(need("output/regression_eq1/four_models/Canada/wild_bootstrap.csv","Monte Carlo reference only"))
 selected_model<-model
 z<-merge(ans,old[model==selected_model,.(model,metric,old_p=p,old_mc=MC_SE)],by=c("model","metric"))
 z[,":="(p_difference=p-old_p,combined_3MC=3*sqrt(MC_SE^2+old_mc^2))]
 z[,within_MC_band:=abs(p_difference)<=combined_3MC+2/settings$reps]
 put(z,O("validation",paste0("Canada_model",model,"_bootstrap_MC_comparison.csv")));ans
}
# Build separate state and province panels with common event-time definitions.
prepare_extension_data <- function() {
 out <- list()
 for(country in c("US","Canada")){
  pr<-new_prices(country)
  raw<-if(country=="US")us_micro("nber",2005:2024,pr)else canada_micro(2005:2024,pr)
  base<-panel(raw,2005:2024);pol<-policy_extension(country,pr)
  d<-design(base,pr,pol$policy,FALSE,country);d<-calibrate(d,FALSE,country)
  ec<-data.table::fread(O("data",paste0(country,"_extension_events.csv")))
  flow<-merge(pol$policy[year>=2006&increase>1e-8],ec,by=c("statenum","quarterdate"),all.x=TRUE)
  flow[,included_primary:=gt0(overallcountgroup)&!(fedincrease%in%1)]
  flow[,exclusion_reason:=fcase(included_primary,"included_primary",fedincrease%in%1,"federal_increase_control",
    toosmall%in%1,"affected_share_below_2_percent",is.na(belowshare),"real_increase_not_above_0.25_or_unclassified",default="unclassified")]
  flow[,":="(available_pre_quarters=pmin(12L,pmax(0L,quarterdate-184L)),available_post_quarters=pmin(19L,pmax(0L,259L-quarterdate)))]
  put(flow,O("data",paste0(country,"_event_flow.csv")))
  edu<-if(country=="US")education_us()else rbindlist(lapply(2006:2024,function(y)readRDS(O("data/controls",paste0("Canada_",y,".rds")))))
  ctrl<-gdp_controls(country,edu);d<-merge(d,ctrl[,.(statenum,quarterdate,hs_share,postsecondary_share,university_share,log_real_gdp)],by=c("statenum","quarterdate"))
  check(nrow(d)==if(country=="US")453492 else 88920,"Unexpected panel size")
  check(all(d$year%in%2006:2024),"Use 2006–2024 only")
  rm(raw,base);gc()
  ref<-rdta(paste0("output/regression_eq1/four_models/",country,"/analysis_design.dta"),names(d)[names(d)%in%names(haven::read_dta(P(paste0("output/regression_eq1/four_models/",country,"/analysis_design.dta")),n_max=0))])
  cols<-intersect(c("count","countall","population","overallcountpc","overallcountpcall","wagebinstate","wagequarterdate",
    "MW_realM25","MW_real","DMW","DMW_real","overallcountgroup","fedincrease","belowshare","toosmall","alltreat","cleansample","wtoverall2006",
    PRE,POST,CAT,WINDOW,"hs_share","postsecondary_share","university_share","log_real_gdp"),names(ref))
  check(compare(ref,d,c("statenum","quarterdate","wagebins"),cols,paste0(country,"_extension_design")),"Panel mismatch")
  rm(ref);gc()
  norm<-normalizers(d);put(data.table(statistic=names(norm),value=as.numeric(norm)),O("models",paste0(country,"_normalization.csv")))
  refn<-fread(need(paste0("output/regression_eq1/four_models/",country,"/normalization.csv")))
  check(compare(refn[statistic%in%names(norm)],data.table(statistic=names(norm),value=as.numeric(norm)),"statistic","value",paste0(country,"_normalizers")),"Normalization mismatch")
  saveRDS(d,O("data",paste0(country,"_analysis_design.rds")),compress=FALSE)
  out[[country]]<-list(prices=pr,policy=pol,controls=ctrl,norm=norm,event_flow=flow)
  rm(d,edu);gc()
 }

 out
}

run_01 <- function() {

 preflight()
 selftest()
 historical()
 gate<-jsonlite::fromJSON(O("validation/historical_gate.json"))
 check(identical(gate$status,"PASS")&&isTRUE(gate$extension_allowed),"US benchmark failed")
 state<-prepare_extension_data()

 state
}

selftest<-function(){
 check(inherits(try(need("data/raw/__R_workflow_missing_source_test__.dta"),silent=TRUE),"try-error"),"Missing file check failed")
 precise<-c(pi,1e-20,1e20);put(data.table(value=precise),O("validation/numeric_roundtrip.csv"))
 check(identical(fread(O("validation/numeric_roundtrip.csv"))$value,precise),"Precision check failed")
 d<-data.table(statenum=1,year=2006,month=c(1,1,2,3,3,3),earnwt=c(10,20,40,5,5,5))
 check(identical(pop(d)$population,f32(145/6)),"Population check failed")
 check(!identical(pop(d)$population,f32(85/3)),"Incorrect monthly denominator")
 a<-data.table(id=1:2,x=c(0,NA_real_));check(compare(a,copy(a),"id","x","selftest_missing"),"Missing value mismatch")
 p<-need("output/regression_eq1/four_models/bootstrap_validation/toy.dta","retained common-weight numerical test")
 d<-as.data.table(haven::read_dta(p));w<-d$w/mean(d$w)
 f<-list(d$binstate,d$bintime)
 X<-fixest::demean(as.matrix(d[,.(x1,x2)]),f=f,weights=w,tol=1e-12)
 y<-as.vector(fixest::demean(d$y,f=f,weights=w,tol=1e-12))
 bread<-solve(crossprod(X,w*X));b<-as.vector(bread%*%crossprod(X,w*y));names(b)<-c("x1","x2")
 u<-y-as.vector(X%*%b);full<-model.matrix(~x1+x2+factor(binstate)+factor(bintime),d)
 q<-(nrow(d)-1)/(nrow(d)-qr(full)$rank)*4/3;scores<-rowsum(X*(w*u),d$statenum)
 V<-q*bread%*%crossprod(scores)%*%bread
 normalized_weights<-w
 d[,":="(w=normalized_weights,wagebinstate=binstate,wagequarterdate=bintime)]
 fit<-list(X=X,x=d,b=b,V=V,u=u,bread=bread,q=q)
 draws<-as.matrix(fread(need("output/regression_eq1/four_models/bootstrap_validation/native_weights.csv")))
 actual<-wild_test(fit,c(1,0),draws)
 ref<-fread(need("output/regression_eq1/four_models/bootstrap_validation/reference.csv"))
 native<-fread(need("output/regression_eq1/four_models/bootstrap_validation/native_distribution.csv"))[[1]]
 dif<-max(abs(sort(abs(actual$distribution))-sort(abs(native[is.finite(native)]))))
 put(data.table(actual_b=actual$estimate,reference_b=ref$b,actual_se=actual$se,reference_se=ref$se,actual_p=actual$p,reference_p=ref$p,max_t_difference=dif,q=q),O("validation/bootstrap_toy_diagnostic.csv"))
 check(abs(actual$estimate-ref$b)<1e-10&&abs(actual$se-ref$se)<1e-10&&actual$p==ref$p&&dif<1e-8,"Bootstrap check failed")
 jwrite(list(status="PASS",coefficient_difference=abs(actual$estimate-ref$b),se_difference=abs(actual$se-ref$se),maximum_t_difference=dif),O("validation/selftest.json"))

}

# Estimate employment and wage responses to minimum wage increases in each country.

html_table<-function(d,title,path,note=NULL){
 escape<-function(s){s<-gsub("&","&amp;",as.character(s),fixed=TRUE);s<-gsub("<","&lt;",s,fixed=TRUE);gsub(">","&gt;",s,fixed=TRUE)}
 heads<-paste0("<th>",escape(names(d)),"</th>",collapse="")
 rows<-apply(as.data.frame(d),1,function(x)paste0("<tr>",paste0("<td>",escape(x),"</td>",collapse=""),"</tr>"))
 body<-paste0('<!doctype html><html lang="en"><meta charset="utf-8"><title>',escape(title),
  '</title><style>body{font-family:Arial,"Microsoft JhengHei";margin:32px}table{border-collapse:collapse}td,th{border:1px solid #ddd;padding:8px;text-align:right}th{background:#eef1f4}h1{font-size:22px}</style><h1>',escape(title),'</h1><table><thead><tr>',heads,"</tr></thead><tbody>",paste(rows,collapse=""),"</tbody></table>",
  if(is.null(note))""else paste0("<p>",escape(note),"</p>"),"</html>")
 writeLines(body,path,useBytes=TRUE)
}
result_tables<-function(state){

              labels<-list(en=c(missing="Missing jobs",excess="Excess jobs",affected_employment="Affected employment",wage="Affected wages",mw_elasticity="Employment elasticity to MW",labor="Labor demand elasticity"))
 for(country in c("US","Canada"))for(lang in "en"){
  this_country<-country;d<-copy(state$summary[country==this_country])
  symbols<-c(missing="Δb\u1d3a",excess="Δa\u1d3a",affected_employment="Δe\u1d2c",wage="Δw\u1d2c",mw_elasticity="εE,MW",labor="εE,w")
  d[,label:=paste(labels[[lang]][metric],symbols[metric])]
  d[,value:=paste0(sprintf("%.6f",estimate),fcase(p<.01,"***",p<.05,"**",p<.10,"*",default="")," (",sprintf("%.6f",se),")")]
  wide<-dcast(d,metric+label~model,value.var="value")
  wide[,row_order:=match(metric,c("missing","excess","affected_employment","mw_elasticity","wage","labor"))]
  setorder(wide,row_order);wide[,row_order:=NULL]
  extra<-list();controls<-c("hs_share","postsecondary_share","university_share","log_real_gdp")
  cn<- c("High school share S(st,HS)","Other postsecondary S(st,PS)","University share S(st,U)","Log real GDP")
  for(i in seq_along(controls)){
   row<-list(metric=controls[i],label=cn[i])
   for(m in 1:4){
    cf<-data.table::fread(O("models",paste0(country,"_model",m,"_coefficients.csv")))
    v<-cf[term==controls[i]]
    row[[as.character(m)]]<-if(nrow(v))sprintf("%.6f (%.6f)",v$coefficient,v$se)else"—"
   }
   extra[[length(extra)+1]]<-as.data.table(row)
  }
  for(k in c("r2","r2_a","r2_within","N","N_clust")){
   row<-list(metric=k,label=k)
   for(m in 1:4){
    st<-data.table::fread(O("models",paste0(country,"_model",m,"_statistics.csv")))
    v<-st[statistic==k,value];row[[as.character(m)]]<-if(k%in%c("N","N_clust"))sprintf("%.0f",v)else sprintf("%.6f",v)
   }
   extra[[length(extra)+1]]<-as.data.table(row)
  }
  for(k in c("region_wage_FE","quarter_wage_FE","event_policy_controls")){
   row<-list(metric=k,label=k);for(m in 1:4)row[[as.character(m)]]<-"Y"
   extra[[length(extra)+1]]<-as.data.table(row)
  }
  row<-list(metric="primary_events",label="Primary events")
  ev<-data.table::fread(O("data",paste0(country,"_extension_events.csv")))
  nev<-sum(gt0(ev$overallcountgroup)&!(ev$fedincrease%in%1))
  for(m in 1:4)row[[as.character(m)]]<-as.character(nev)
  extra[[length(extra)+1]]<-as.data.table(row)
  if(country=="Canada")for(k in c("missing","excess","affected_employment")){
   row<-list(metric=paste0("bootstrap_",k),label=paste("Webb bootstrap p",labels[[lang]][k]))
   for(m in 1:4){v<-state$bootstrap[model==m&metric==k,p];row[[as.character(m)]]<-if(v==0)"<0.0001"else sprintf("%.4f",v)}
   extra[[length(extra)+1]]<-as.data.table(row)
  }
  wide<-rbind(wide,rbindlist(extra),fill=TRUE)
  put(wide,O("tables",paste0(country,"_four_models_",lang,".csv")))
  html_table(wide,paste(country,"2006–2024","Four models Proportions and elasticities Cluster SE in parentheses"),O("tables",paste0(country,"_four_models_",lang,".html")),
   note="Proportions are decimals; multiply by 100 for percent. Elasticities are unitless. Stars use conventional cluster t inference: * p<0.10, ** p<0.05, *** p<0.01. Canadian Webb p values are separate and do not cover wages or labor-demand elasticities. Education shares use 0–1 with below-HS omitted; annual log real GDP is repeated quarterly.")
 }
 for(lang in "en"){
  h<-readRDS(O("models/historical_estimates.rds"))
  d<-merge(data.table(term=names(h$author$b),author=h$author$b),data.table(term=names(h$nber$b),NBER=h$nber$b),by="term")
  put(d,O("tables",paste0("US_1979_2016_comparison_",lang,".csv")))
  html_table(d,paste("US 1979–2016","Author versus independent NBER"),O("tables",paste0("US_1979_2016_comparison_",lang,".html")))
 }
 for(f in list.files(O("proposal/appendix/tables"),pattern="statistics_en[.]csv$",full.names=TRUE)){
  d<-fread(f);html_table(d,basename(f),sub("[.]csv$",".html",f))
 }
 # Express proportional changes as percentages. Keep elasticities in their original units.
 d<-copy(state$summary);d[,unit:=fifelse(metric%in%c("labor","mw_elasticity"),"elasticity","proportion")]
 d[,percent:=fifelse(unit=="proportion",100*estimate,NA_real_)];put(d,O("tables/effects_units_and_interpretation.csv"))

}

# M1 is the baseline. M2 adds education, M3 adds real GDP and M4 includes both controls.
fit_models <- function(state) {

 all_summary<-all_dynamics<-all_boot<-list()
 for(country in c("US","Canada")){
  d<-readRDS(O("data",paste0(country,"_analysis_design.rds")))
  norm<-state[[country]]$norm
  for(m in 1:4){
   controls<-c(if(m%in%c(2,4))c("hs_share","postsecondary_share","university_share"),if(m%in%c(3,4))"log_real_gdp")
   fit<-regress(d,controls,FALSE);label<-paste0(country,"_model",m);export_fit(fit,label)
   check(check_fit(fit,paste0("output/regression_eq1/four_models/",country,"/model",m),label),"Coefficient or covariance mismatch")
   e<-effects(fit,norm,country,m);all_summary[[label]]<-e$summary;all_dynamics[[label]]<-e$dynamics
   if(country=="Canada")all_boot[[label]]<-bootstrap_canada(fit,e,m)
   rm(fit);gc()
  }
 }
 state$summary<-data.table::rbindlist(all_summary);state$dynamics<-data.table::rbindlist(all_dynamics);state$bootstrap<-data.table::rbindlist(all_boot)
 put(state$summary,O("models/all_model_summary.csv"));put(state$dynamics,O("models/event_dynamics.csv"));put(state$bootstrap,O("models/Canada_wild_bootstrap.csv"))

 result_tables(state)

 state
}
# M5 adds region-by-quarter effects to M1 to absorb shocks common to all local wage cells.
estimate_m5 <- function(cc) {
  x <- readRDS(O("data",paste0(cc,"_analysis_design.rds")))
  required <- c("statenum","quarterdate","wagebins","wagebinstate","wagequarterdate",
                "wtoverall2006","overallcountpc",PRE,POST,WINDOW,CAT)
  x <- x[,..required]
  gc()
  stopifnot(!anyDuplicated(x,by=c("statenum","quarterdate","wagebins")),
            nrow(x)==uniqueN(x$statenum)*uniqueN(x$quarterdate)*uniqueN(x$wagebins))
  x[, region_time := .GRP, by=.(statenum,quarterdate)]
  x[, w := wtoverall2006/mean(wtoverall2006)]
  rhs <- c(PRE,POST,WINDOW)
  for (v in CAT) {
    for (k in sort(unique(x[[v]]))[-1]) {
      key <- paste0("cat_",v,"_",k)
      x[,(key):=as.numeric(get(v)==k)]
      rhs <- c(rhs,key)
    }
  }
  stopifnot(all(complete.cases(x[,c(rhs,"w","overallcountpc"),with=FALSE])),all(x$w>0))
  f <- as.formula(paste("overallcountpc ~",paste(rhs,collapse="+"),
                        "| wagebinstate + wagequarterdate + region_time"))
  fit <- fixest::feols(f,data=x,weights=~w,fixef.rm="none",demeaned=TRUE,
    fixef.tol=1e-10,fixef.iter=100000,collin.tol=1e-12,nthreads=settings$threads,notes=FALSE)
  b <- coef(fit)
  X <- fit$X_demeaned
  if(!identical(colnames(X),names(b))) X <- X[,names(b),drop=FALSE]
  u <- residuals(fit)
  demeaned_y <- fit$y_demeaned
  omitted <- fit$collin.var
  rm(fit);gc()
  N <- nrow(x); G <- uniqueN(x$statenum); J <- uniqueN(x$wagebins); Tn <- uniqueN(x$quarterdate)
  # Account for the fixed effects nested within regional clusters when computing degrees of freedom.
  dfa <- uniqueN(x$wagequarterdate)-1L
  q <- G/(G-1)*(N-1)/(N-1-dfa-length(b))
  bread <- solve(crossprod(X,x$w*X))
  scores <- rowsum(X*(x$w*u),x$statenum)
  V <- q*bread%*%crossprod(scores)%*%bread
  dimnames(V) <- list(names(b),names(b))
  stopifnot(all(is.finite(V)),max(abs(V-t(V)))<1e-8)
  rss <- sum(x$w*u^2)
  tss <- sum(x$w*(x$overallcountpc-weighted.mean(x$overallcountpc,x$w))^2)
  stats <- c(N=N,N_clust=G,df_r=G-1,df_a=dfa,rank=length(b),rss=rss,tss=tss,
             r2=1-rss/tss,r2_within=1-rss/sum(x$w*demeaned_y^2),
             residual_df=(G-1)*(Tn-1)*(J-1)-length(b))
  export_fit(list(b=b,V=V,fit=list(collin.var=omitted),stats=data.table(statistic=names(stats),value=unname(stats))),paste0(cc,"_model5"))
}
# Compare the two units below the new minimum with the band three to five units above it.
contrast_m5 <- function(cc,m) {
  path <- function(n) O("models",paste0(cc,"_model",m,"_",n,".csv"))
  a <- fread(path("coefficients")); v <- fread(path("covariance"))
  st <- fread(path("statistics"))
  df <- st[statistic=="df_r",value]
  V <- matrix(NA_real_,nrow(a),nrow(a),dimnames=list(a$term,a$term))
  V[cbind(v$row_term,v$column_term)] <- v$value
  stopifnot(!anyNA(V),max(abs(diag(V)-a$se^2))<1e-10)
  L <- matrix(0,8,nrow(a),dimnames=list(c("-3","-2","0","1","2","3","4","avg04"),a$term))
  # Four cells per unit and a factor of 100 convert the contrast to percentage points.
  for (i in 1:7) {
    nm <- paste0(c("F12","F8","","L4","L8","L12","L16")[i],"treat_",c("m2","m1","p3","p4"))
    L[i,nm] <- c(400,400,-400,-400)
  }
  # Give equal weight to the five post-event years and retain covariance across years.
  L[8,] <- colMeans(L[3:7,])
  y <- drop(L%*%a$coefficient); S <- L%*%V%*%t(L)
  se <- sqrt(diag(S)); h <- qt(.975,df)*se
  # Jointly test the two pre-event coefficients against zero.
  F0 <- as.numeric(crossprod(y[1:2],solve(S[1:2,1:2],y[1:2])))/2
  data.table(country=cc,model=paste0("M",m),year=rownames(L),pp=y,se=se,lower=y-h,upper=y+h,
    pre_F=F0,pre_p=pf(F0,2,df,lower.tail=FALSE),N=st[statistic=="N",value],clusters=df+1)
}
# Apply the same wage-band contrast to all five specifications for comparison.
fit_m5 <- function(state) {
  say("02 | R M5 and matched M1–M5 contrasts")
  for(cc in c("Canada","US")) {estimate_m5(cc);gc();say(cc,"M5 complete")}
  d <- rbindlist(lapply(c("Canada","US"),function(cc)rbindlist(lapply(1:5,function(m)contrast_m5(cc,m)))))
  stopifnot(nrow(d)==80,!anyNA(d),all(d$lower<d$upper))
  put(d,O("models/M1_M5_comparison.csv"))
  baseline <- fread(file.path(ROOT,"code","validation","contrast_reference.csv"))
  stopifnot(identical(d[,1:3],baseline[,1:3]) || all(as.matrix(d[,1:3])==as.matrix(baseline[,1:3])))
  err <- rbindlist(lapply(names(d)[4:11],function(k){
    gap <- abs(d[[k]]-baseline[[k]])
    data.table(field=k,max_abs=max(gap),pass=all(gap<=settings$atol+settings$rtol*abs(baseline[[k]])))
  }))
  put(err,O("validation/M1_M5_checks.csv"))
  check(all(err$pass),"M1-M5 contrast mismatch")
  for(tag in c("model_means","M5_years")) {
    a <- if(tag=="model_means") d[year=="avg04"] else d[year!="avg04"&model=="M5"]
    put(a,O("tables",paste0(tag,".csv")))
    html_table(a,tag,O("tables",paste0(tag,".html")))
  }
  d
}

# Summarize the wage distribution, minimum wage exposure and employment in each country.

native_fonts <- .Platform$OS.type == "windows" && capabilities("cairo") && requireNamespace("systemfonts",quietly=TRUE) &&
  all(c("Arial","Consolas") %in% systemfonts::system_fonts()$family)

font_en <- if (native_fonts) "Arial" else "sans"

image_pdf <- function(image, file, width, height) {
  grDevices::pdf(file, width=width, height=height, paper="special", compress=TRUE)
  on.exit(grDevices::dev.off())
  grid::grid.raster(png::readPNG(image, native=TRUE), width=1, height=1)
}

figure_pdf <- function(file, width, height, bg="white", ...) {
  if (native_fonts) return(grDevices::cairo_pdf(file, width=width, height=height, bg=bg, ...))
  grDevices::pdf(file, width=width, height=height, bg=bg, paper="special")
}

save_figure <- function(filename, plot, device, width, height, ...) {
  if (identical(device, figure_pdf) && !native_fonts) {
    image <- tempfile(fileext=".png")
    on.exit(unlink(image))
    ggplot2::ggsave(image, plot, device=ragg::agg_png, width=width, height=height,
                    bg="white", dpi=180)
    image_pdf(image, filename, width, height)
  } else {
    ggplot2::ggsave(filename, plot, device=device, width=width, height=height, ...)
  }
}

prepare_appendix_data <- function(state) {
 oldwd <- getwd(); setwd(RUN); on.exit(setwd(oldwd),add=TRUE)
 resolve_input <- function(path) {
  if(file.exists(path)) return(path)
  if(grepl('^(data/raw/|data/interim/)',path)) return(need(path,'appendix raw/supplementary source'))
  stop("Missing derived input: ",path)
 }
 fread <- function(input,...,file=NULL) {
  if(!is.null(file)) return(data.table::fread(file=resolve_input(file),...))
  data.table::fread(resolve_input(input),...)
 }
 read_dta_input <- function(file,...) haven::read_dta(resolve_input(file),...)
 read_xlsx_input <- function(path,...) readxl::read_xlsx(resolve_input(path),...)
 YEARS <- 2006:2024; BASE_YEAR <- 2016L
 VARIABLE_DEFINITIONS <- data.table::fread(text=paste(c(
    "block,variable,label_local,unit,weighting,sd_definition,definition,missing_rule,country,language,label_en",
    "A,wage_nominal,,CAD/h,survey_weight,weighted_population_sd,Valid employee hourly pay: Canada HRLYEARN/100; US NBER author-rule hourly/weekly wage.,Missing stays missing; wages are never zero-imputed.,Canada,en,Nominal hourly wage",
    "A,wage_real_2016,,2016 CAD/h,survey_weight,weighted_population_sd,Nominal wage × mean 2016 CPI / monthly CPI.,Missing stays missing; wages are never zero-imputed.,Canada,en,Real hourly wage",
    "B,population,,persons,equal_observation_weight,sample_sd_n_minus_1,\"Monthly sum of study-population weights, averaged over three months.\",Missing stays missing; wages are never zero-imputed.,Canada,en,Study population",
    "B,employment,,persons,equal_observation_weight,sample_sd_n_minus_1,\"Monthly employed-person weights, averaged over three months.\",Missing stays missing; wages are never zero-imputed.,Canada,en,Employed population",
    "B,wage_population,,persons,equal_observation_weight,sample_sd_n_minus_1,\"Monthly valid-wage employee weights, averaged over three months.\",Missing stays missing; wages are never zero-imputed.,Canada,en,Valid-wage employees",
    "B,employment_rate,,%,equal_observation_weight,sample_sd_n_minus_1,Employed / study population × 100.,Missing stays missing; wages are never zero-imputed.,Canada,en,Employment rate",
    "B,unemployment_rate,,%,equal_observation_weight,sample_sd_n_minus_1,Unemployed / (employed + unemployed) × 100.,Missing stays missing; wages are never zero-imputed.,Canada,en,Unemployment rate",
    "B,less_hs_share,,%,equal_observation_weight,sample_sd_n_minus_1,\"Below-high-school weights / valid-education population weights × 100, including nonworkers.\",Missing stays missing; wages are never zero-imputed.,Canada,en,Below high school",
    "B,hs_share,,%,equal_observation_weight,sample_sd_n_minus_1,High-school weights / valid-education population weights × 100.,Missing stays missing; wages are never zero-imputed.,Canada,en,High school",
    "B,postsecondary_share,,%,equal_observation_weight,sample_sd_n_minus_1,Some postsecondary or non-university certificate weights / valid-education population weights × 100.,Missing stays missing; wages are never zero-imputed.,Canada,en,Some postsecondary or certificate",
    "B,university_share,,%,equal_observation_weight,sample_sd_n_minus_1,Bachelor-or-higher weights / valid-education population weights × 100.,Missing stays missing; wages are never zero-imputed.,Canada,en,University or higher",
    "B,near_mw_share,,%,equal_observation_weight,sample_sd_n_minus_1,Weights of valid employees at or below 110% of the monthly 15th-day general rate / valid-wage weights × 100.,Missing stays missing; wages are never zero-imputed.,Canada,en,At or below 110% of minimum",
    "B,mw_midmonth_nominal,,CAD/h,equal_observation_weight,sample_sd_n_minus_1,Quarterly valid-wage-employee-weighted average of state/province month 15th-day general rates.,Missing stays missing; wages are never zero-imputed.,Canada,en,Employee-weighted midmonth minimum",
    "B,mw_midmonth_real,,2016 CAD/h,equal_observation_weight,sample_sd_n_minus_1,\"Monthly 15th-day rate deflated with monthly CPI to 2016 prices, then averaged using valid-wage employee weights.\",Missing stays missing; wages are never zero-imputed.,Canada,en,Real weighted midmonth minimum",
    "B,mw_quarter_max,,CAD/h,equal_observation_weight,sample_sd_n_minus_1,\"Highest general rate effective on any day of the quarter, including month-end changes.\",Missing stays missing; wages are never zero-imputed.,Canada,en,Quarter maximum minimum wage",
    "B,mw_quarter_max_real_2016,,2016 CAD/h,equal_observation_weight,sample_sd_n_minus_1,Quarter maximum nominal rate × mean 2016 CPI / three-month mean CPI.,Missing stays missing; wages are never zero-imputed.,Canada,en,Real quarter maximum minimum",
    "B,real_gdp,,2017 CAD million,equal_observation_weight,sample_sd_n_minus_1,Annual regional chained-2017 real GDP in millions of domestic currency; repeated in four quarters.,Missing stays missing; wages are never zero-imputed.,Canada,en,Annual real GDP repeated quarterly",
    "B,log_real_gdp,,log,equal_observation_weight,sample_sd_n_minus_1,Natural log of real GDP measured in millions.,Missing stays missing; wages are never zero-imputed.,Canada,en,Natural log of annual real GDP",
    "A,wage_nominal,,USD/h,survey_weight,weighted_population_sd,Valid employee hourly pay: Canada HRLYEARN/100; US NBER author-rule hourly/weekly wage.,Missing stays missing; wages are never zero-imputed.,US,en,Nominal hourly wage",
    "A,wage_real_2016,,2016 USD/h,survey_weight,weighted_population_sd,Nominal wage × mean 2016 CPI / monthly CPI.,Missing stays missing; wages are never zero-imputed.,US,en,Real hourly wage",
    "B,population,,persons,equal_observation_weight,sample_sd_n_minus_1,\"Monthly sum of study-population weights, averaged over three months.\",Missing stays missing; wages are never zero-imputed.,US,en,Study population",
    "B,employment,,persons,equal_observation_weight,sample_sd_n_minus_1,\"Monthly employed-person weights, averaged over three months.\",Missing stays missing; wages are never zero-imputed.,US,en,Employed population",
    "B,wage_population,,persons,equal_observation_weight,sample_sd_n_minus_1,\"Monthly valid-wage employee weights, averaged over three months.\",Missing stays missing; wages are never zero-imputed.,US,en,Valid-wage employees",
    "B,employment_rate,,%,equal_observation_weight,sample_sd_n_minus_1,Employed / study population × 100.,Missing stays missing; wages are never zero-imputed.,US,en,Employment rate",
    "B,unemployment_rate,,%,equal_observation_weight,sample_sd_n_minus_1,Unemployed / (employed + unemployed) × 100.,Missing stays missing; wages are never zero-imputed.,US,en,Unemployment rate",
    "B,less_hs_share,,%,equal_observation_weight,sample_sd_n_minus_1,\"Below-high-school weights / valid-education population weights × 100, including nonworkers.\",Missing stays missing; wages are never zero-imputed.,US,en,Below high school",
    "B,hs_share,,%,equal_observation_weight,sample_sd_n_minus_1,High-school weights / valid-education population weights × 100.,Missing stays missing; wages are never zero-imputed.,US,en,High school",
    "B,postsecondary_share,,%,equal_observation_weight,sample_sd_n_minus_1,Some postsecondary or non-university certificate weights / valid-education population weights × 100.,Missing stays missing; wages are never zero-imputed.,US,en,Some postsecondary or certificate",
    "B,university_share,,%,equal_observation_weight,sample_sd_n_minus_1,Bachelor-or-higher weights / valid-education population weights × 100.,Missing stays missing; wages are never zero-imputed.,US,en,University or higher",
    "B,near_mw_share,,%,equal_observation_weight,sample_sd_n_minus_1,Weights of valid employees at or below 110% of the monthly 15th-day general rate / valid-wage weights × 100.,Missing stays missing; wages are never zero-imputed.,US,en,At or below 110% of minimum",
    "B,mw_midmonth_nominal,,USD/h,equal_observation_weight,sample_sd_n_minus_1,Quarterly valid-wage-employee-weighted average of state/province month 15th-day general rates.,Missing stays missing; wages are never zero-imputed.,US,en,Employee-weighted midmonth minimum",
    "B,mw_midmonth_real,,2016 USD/h,equal_observation_weight,sample_sd_n_minus_1,\"Monthly 15th-day rate deflated with monthly CPI to 2016 prices, then averaged using valid-wage employee weights.\",Missing stays missing; wages are never zero-imputed.,US,en,Real weighted midmonth minimum",
    "B,mw_quarter_max,,USD/h,equal_observation_weight,sample_sd_n_minus_1,\"Highest general rate effective on any day of the quarter, including month-end changes.\",Missing stays missing; wages are never zero-imputed.,US,en,Quarter maximum minimum wage",
    "B,mw_quarter_max_real_2016,,2016 USD/h,equal_observation_weight,sample_sd_n_minus_1,Quarter maximum nominal rate × mean 2016 CPI / three-month mean CPI.,Missing stays missing; wages are never zero-imputed.,US,en,Real quarter maximum minimum",
    "B,real_gdp,,2017 USD million,equal_observation_weight,sample_sd_n_minus_1,Annual regional chained-2017 real GDP in millions of domestic currency; repeated in four quarters.,Missing stays missing; wages are never zero-imputed.,US,en,Annual real GDP repeated quarterly",
    "B,log_real_gdp,,log,equal_observation_weight,sample_sd_n_minus_1,Natural log of real GDP measured in millions.,Missing stays missing; wages are never zero-imputed.,US,en,Natural log of annual real GDP"),collapse="\n"))
 for(y in YEARS) normalize_us(y)
 dir.create('data/normalized',recursive=TRUE,showWarnings=FALSE)
 uscp <- state$US$prices[year>=2006,.(date=sprintf('%04d-%02d-01',year,month),CPI=raw)]
 put(uscp,'data/normalized/US_CPI_U_RS.csv')

if (.Platform$OS.type == 'windows') invisible(Sys.setlocale('LC_CTYPE','.UTF-8'))
suppressPackageStartupMessages({library(data.table);library(ggplot2)})
setDTthreads(4)
WAGE_TOLERANCE <- 1e-5
RESULTS <- 'data/processed/descriptive'
dir.create(RESULTS,recursive=TRUE,showWarnings=FALSE)
write_table <- function(d,path) fwrite(d,path,bom=TRUE,na='')

# Include ten Canadian provinces and all US states plus the District of Columbia.
regions <- function(country) {
  if(country=='Canada') return(data.table(region=c(10,11,12,13,24,35,46,47,48,59),
    abbr=c('NL','PE','NS','NB','QC','ON','MB','SK','AB','BC'),
    name=c('Newfoundland and Labrador','Prince Edward Island','Nova Scotia','New Brunswick',
      'Quebec','Ontario','Manitoba','Saskatchewan','Alberta','British Columbia')))
  z<-as.data.table(read_xlsx_input('data/raw/minimum_wage/US/mw_state_monthly.xlsx'))
  unique(z[,.(region=as.integer(`State FIPS Code`),abbr=`State Abbreviation`,name=Name)])
}

minimum_wages <- function(country,reg) {
  grid<-CJ(region=reg$region,date=as.IDate(seq(as.Date('2006-01-01'),as.Date('2024-12-01'),by='month')))
  grid[,reference_date:=date+14L]
  if(country=='Canada') {
    z<-fread('data/interim/supplementary/canada_minimum_wage_corrected.csv')
    # Use provincial records to fill four gaps and correct the postponed New Brunswick increase.
    fixes<-fread('data/interim/supplementary/canada_minimum_wage_audit_corrections.csv')
    for(j in seq_len(nrow(fixes))) {
      correction<-fixes[j]
      if(!is.na(correction$replaces_effective_date))
        z<-z[!(jurisdiction==correction$jurisdiction & effective_date==correction$replaces_effective_date)]
      z<-z[!(jurisdiction==correction$jurisdiction & effective_date==correction$effective_date)]
      z<-rbind(z,data.table(jurisdiction=correction$jurisdiction,effective_date=as.IDate(correction$effective_date),
        wage=correction$wage,note=paste(correction$reason,correction$source_url)),fill=TRUE)
    }
    z<-merge(z,reg,by.x='jurisdiction',by.y='name')
    z<-z[,.(region,effective=as.IDate(effective_date),MW=as.numeric(gsub('[$,]','',wage)))]
    prior<-z[effective<as.IDate('2006-01-01'),.(effective=max(effective)),by=region]
    z<-rbind(z[prior,on=.(region,effective)],z[effective>=as.IDate('2006-01-01')&effective<=as.IDate('2024-12-31')])
    stopifnot(!anyDuplicated(z[,.(region,effective)]));setkey(z,region,effective)
    grid[,MW:=z[grid[,.(region,effective=reference_date)],on=.(region,effective),roll=TRUE,MW]]
  } else {
    h<-as.data.table(read_xlsx_input('data/raw/minimum_wage/US/mw_state_monthly.xlsx'))
    h[,date:=as.IDate(paste0(sub('m','-',`Monthly Date`,fixed=TRUE),'-01'))]
    h<-h[,.(region=as.integer(`State FIPS Code`),date,lo=`Monthly State Minimum`,hi=`Monthly State Maximum`,fed=`Monthly Federal Minimum`)]
    # Recover the statutory rate in cents before comparing pay with the minimum.
    h[,c('lo','hi','fed'):=lapply(.SD,round,2),.SDcols=c('lo','hi','fed')]
    setorder(h,region,date);h[,previous:=shift(hi),by=region]
    ev<-as.data.table(read_xlsx_input('data/raw/minimum_wage/US/mw_state_changes.xlsx'))
    ev<-ev[,.(region=as.integer(`State FIPS Code`),effective=as.IDate(sprintf('%04d-%02d-%02d',year,month,day)),rate=mw)]
    ev<-ev[effective<=as.IDate('2022-12-31')]
    ext<-fread('data/interim/supplementary/us_minimum_wage_changes_2023_2025.csv')
    ext<-merge(ext,reg,by.x='state_abbr',by.y='abbr')[as.IDate(effective_date)<=as.IDate('2024-12-31'),
      .(region,effective=as.IDate(effective_date),rate=minimum_wage)]
    grid<-merge(grid,h,by=c('region','date'),all.x=TRUE)
    # Apply changes effective by the 15th to the preceding month-end rate.
    grid[,MW:=previous]
    for(i in seq_len(nrow(grid))) {
      r<-grid[i]
      if(r$date<as.IDate('2023-01-01')) {
        changes<-ev[region==r$region & effective>=r$date & effective<=r$reference_date][order(effective)]
        if(nrow(changes)) grid[i,MW:=tail(changes$rate,1)]
        grid[i,MW:=max(MW,fed)]
      } else {
        initial<-h[region==r$region & date==as.IDate('2022-12-01'),hi]
        changes<-ext[region==r$region & effective<=r$reference_date][order(effective)]
        grid[i,MW:=max(7.25,if(nrow(changes)) tail(changes$rate,1) else initial)]
      }
    }
    bad<-grid[date<as.IDate('2023-01-01') & (is.na(MW)|MW<lo-1e-8|MW>hi+1e-8)]
    if(nrow(bad)) {print(bad);stop('Minimum-wage reference-date check failed')}
  }
  stopifnot(!anyNA(grid$MW),nrow(grid)==nrow(reg)*length(YEARS)*12)
  grid[,.(region,date,reference_date,MW)]
}

weighted_quantile <- function(x,w,p=c(.1,.25,.5,.75,.9)) {
  # Compute quantiles from the pooled survey-weighted wage distribution.
  o<-order(x);s<-cumsum(as.double(w[o]))/sum(as.double(w));vapply(p,function(a)x[o][which(s>=a)[1]],numeric(1))
}

build_country <- function(country,rebuild=TRUE) {
  out<-file.path(RESULTS,country);dir.create(out,recursive=TRUE,showWarnings=FALSE)
  cache<-file.path(out,'statistics.rds')
  if(!rebuild && file.exists(cache)) return(readRDS(cache))
  reg<-regions(country);mw<-minimum_wages(country,reg)
  write_table(mw,file.path(out,'minimum_wage_reference_date.csv'))
  if(country=='Canada') {
    c<-fread('data/interim/supplementary/canada_cpi_monthly_2006_2025.csv')
    c<-c[,.(date=as.IDate(paste0(REF_DATE,'-01')),CPI=VALUE)]
    g<-fread('data/interim/supplementary/canada_province_real_gdp_basic_prices_2006_2025.csv')
    g<-g[,.(region=province_code,year=REF_DATE,real_gdp=VALUE)]
  } else {
    c<-fread('data/normalized/US_CPI_U_RS.csv')[,.(date=as.IDate(date),CPI=CPI)]
    g<-fread('data/interim/supplementary/us_state_real_gdp_annual_2006_2025.csv')[,.(region=as.integer(statefips),year,real_gdp)]
  }
  c<-c[year(date)%in%YEARS];g<-g[year%in%YEARS]
  stopifnot(nrow(c)==228L,!anyNA(c$CPI),nrow(g)==nrow(reg)*19L,!anyNA(g$real_gdp))
  base<-mean(c[year(date)==BASE_YEAR,CPI]);write_table(c,file.path(out,'cpi_2006_2024.csv'))
  monthly<-list();freq<-list();flow<-list();i<-0L
  for(y in YEARS) {
    if(country=='US') {
      us<-as.data.table(read_dta_input(sprintf('data/normalized/NBER_%d.dta',y),
        col_select=c('year','month','statefips','age','orgwgt','lfstat','cow1','educ','female',
          'wageotc_noadj','hoursu1','ftptstat','a_earnhour','a_weekpay','tc_earnhour','tc_weekpay')))
    }
    for(m in 1:12) {
      i<-i+1L;date<-as.IDate(sprintf('%d-%02d-01',y,m))
      if(country=='Canada') {
        f<-sprintf('data/raw/LFS/monthly/pub%02d%02d.csv',m,y%%100)
        hd<-names(fread(f,nrows=0));sex<-if('GENDER'%in%hd)'GENDER' else 'SEX'
        z<-fread(f,select=c('SURVYEAR','SURVMNTH','PROV','AGE_12','LFSSTAT','COWMAIN','HRLYEARN','FINALWT','EDUC','UHRSMAIN','FTPTMAIN',sex))
        stopifnot(all(z$SURVYEAR==y),all(z$SURVMNTH==m));raw_n<-nrow(z)
        z<-z[AGE_12%in%1:12 & PROV%in%reg$region]
        d<-z[,.(region=PROV,w=FINALWT,employed=LFSSTAT%in%1:2,unemployed=LFSSTAT==3,
          employee=LFSSTAT%in%1:2 & COWMAIN%in%1:2,wage=HRLYEARN/100,hours=UHRSMAIN/10,
          edu=fcase(EDUC%in%0:1,1L,EDUC==2,2L,EDUC%in%3:4,3L,EDUC%in%5:6,4L,default=NA_integer_),
          female=get(sex)==2,parttime=FTPTMAIN==2,allocated=NA,topcoded=NA)]
      } else {
        z<-us[month==m];raw_n<-nrow(z);stopifnot(all(z$year==y),raw_n>0)
        z<-z[age>=16 & statefips%in%reg$region]
        d<-z[,.(region=as.integer(statefips),w=as.numeric(orgwgt),employed=lfstat==1,unemployed=lfstat==2,
          employee=lfstat==1 & cow1%in%1:5,wage=as.numeric(wageotc_noadj),
          hours=fifelse(hoursu1>=0,as.numeric(hoursu1),NA_real_),
          edu=fcase(educ==1,1L,educ==2,2L,educ==3,3L,educ%in%4:5,4L,default=NA_integer_),
          female=as.numeric(female)==1,parttime=fcase(ftptstat%in%2:5,FALSE,ftptstat%in%6:10,TRUE,default=NA),
          allocated=a_earnhour==1|a_weekpay==1,topcoded=tc_earnhour==1|tc_weekpay==1)]
      }
      eligible<-nrow(d);badw<-d[is.na(w)|w<=0,.N];d<-d[!is.na(w)&w>0]
      this_date<-date
      rate<-mw[date==this_date,.(region,MW)]
      stopifnot(nrow(rate)==nrow(reg),!anyDuplicated(rate$region))
      d<-merge(d,rate,by='region',all.x=TRUE)
      cp<-c$CPI[match(date,c$date)];stopifnot(!anyNA(d$MW),is.finite(cp))
      d[,`:=`(valid=employee & is.finite(wage)&wage>0,real=wage*base/cp,real_mw=MW*base/cp)]
      # Calculate population denominators before selecting the wage sample.
      pop<-d[,.(population=sum(w),employment=sum(w[employed],na.rm=TRUE),unemployment=sum(w[unemployed],na.rm=TRUE),
        employees=sum(w[employee],na.rm=TRUE),n_population=.N,n_employee=sum(employee,na.rm=TRUE),
        female_n=sum(w[female],na.rm=TRUE),female_den=sum(w[!is.na(female)]),
        edu1=sum(w[edu==1],na.rm=TRUE),edu2=sum(w[edu==2],na.rm=TRUE),edu3=sum(w[edu==3],na.rm=TRUE),edu4=sum(w[edu==4],na.rm=TRUE),
        edu_den=sum(w[!is.na(edu)])),by=region]
      e<-d[valid==TRUE]
      pay<-e[,.(wage_pop=sum(w),n_wage=.N,wx=sum(w*wage),wx2=sum(w*wage^2),rx=sum(w*real),rx2=sum(w*real^2),
        wage_min=min(wage),wage_max=max(wage),real_min=min(real),real_max=max(real),
        hours_sum=sum(w*hours,na.rm=TRUE),hours_den=sum(w[!is.na(hours)]),
        part_n=sum(w[parttime],na.rm=TRUE),part_den=sum(w[!is.na(parttime)]),
        near=sum(w[wage<=1.1*MW+WAGE_TOLERANCE]),below=sum(w[wage<MW-WAGE_TOLERANCE]),mw_sum=sum(w*MW),real_mw_sum=sum(w*real_mw),
        allocated_n=sum(allocated,na.rm=TRUE),allocated_den=sum(!is.na(allocated)),
        topcoded_n=sum(topcoded,na.rm=TRUE),topcoded_den=sum(!is.na(topcoded))),by=region]
      a<-merge(pop,pay,by='region',all.x=TRUE);a[,`:=`(year=y,month=m)]
      stopifnot(nrow(a)==nrow(reg),!anyNA(a$wage_pop));monthly[[i]]<-a
      fr<-e[,.(weight=sum(w)),by=.(region,wage,real,MW)];fr[,`:=`(year=y,month=m)];freq[[i]]<-fr
      flow[[i]]<-data.table(year=y,month=m,raw_records=raw_n,age_region_eligible=eligible,invalid_weight=badw,
        population_records=nrow(d),employee_records=sum(d$employee,na.rm=TRUE),valid_wage_records=nrow(e),
        excluded_wage_records=sum(d$employee,na.rm=TRUE)-nrow(e),missing_education=sum(is.na(d$edu)))
    }
    cat(country,y,'completed\n')
  }
  monthly<-rbindlist(monthly);freq<-rbindlist(freq);flow<-rbindlist(flow)
  sumcols<-setdiff(names(monthly),c('region','year','month','wage_min','wage_max','real_min','real_max'))
  summarize<-function(groups) {
    a<-monthly[,lapply(.SD,sum),by=groups,.SDcols=sumcols]
    q<-freq[,{
      wn<-weighted_quantile(wage,weight);wr<-weighted_quantile(real,weight)
      .(wage_p10=wn[1],wage_p25=wn[2],wage_median=wn[3],wage_p75=wn[4],wage_p90=wn[5],
        real_p10=wr[1],real_p25=wr[2],real_median=wr[3],real_p75=wr[4],real_p90=wr[5])
    },by=groups]
    a<-merge(a,q,by=groups)
    extremes<-monthly[,.(wage_min=min(wage_min),wage_max=max(wage_max),real_min=min(real_min),real_max=max(real_max)),by=groups]
    a<-merge(a,extremes,by=groups)
    a[,`:=`(mean_wage=wx/wage_pop,mean_real_wage=rx/wage_pop,
      sd_wage=sqrt(pmax(0,wx2/wage_pop-(wx/wage_pop)^2)),sd_real_wage=sqrt(pmax(0,rx2/wage_pop-(rx/wage_pop)^2)),
      mean_hours=hours_sum/hours_den,employment_rate=employment/population,unemployment_rate=unemployment/(employment+unemployment),
      female_share=female_n/female_den,parttime_share=part_n/part_den,less_hs_share=edu1/edu_den,hs_share=edu2/edu_den,
      postsecondary_share=edu3/edu_den,university_share=edu4/edu_den,
      near_mw_share=near/wage_pop,below_mw_share=below/wage_pop,mean_MW=mw_sum/wage_pop,mean_real_MW=real_mw_sum/wage_pop,
      population_monthly_average=population/12,employment_monthly_average=employment/12,employees_monthly_average=employees/12,
      wage_population_monthly_average=wage_pop/12,n_months=12L,base_year=BASE_YEAR)]
    a[,`:=`(p90_p10=real_p90/real_p10,minimum_to_median=mean_MW/wage_median)]
    keep<-c(groups,'base_year','n_months','n_population','n_employee','n_wage',
      grep('_monthly_average$|^mean_|^sd_|^wage_p|^real_p|median$|_share$|_rate$|_min$|_max$|p90_p10',names(a),value=TRUE))
    unique(a[,..keep])
  }
  annual<-summarize('year');regional<-merge(merge(summarize(c('region','year')),reg,by='region'),g,by=c('region','year'))
  setorder(annual,year);setorder(regional,region,year)
  regional[,gdp_index:=100*real_gdp/real_gdp[year==2006],by=region]
  annual[,`:=`(mean_index=100*mean_real_wage/mean_real_wage[year==2006],median_index=100*real_median/real_median[year==2006])]
  for(v in c('real_p10','real_p90')) set(annual,j=paste0(v,'_index'),value=100*annual[[v]]/annual[year==2006,get(v)])
  dist<-freq[year%in%c(2006,2024),.(weight=sum(weight)),by=.(year,bin=floor(real/2)*2)]
  dist[,share:=weight/sum(weight),by=year]
  rel<-merge(freq[year%in%c(2006,2024)],annual[,.(year,real_median)],by='year')
  rel<-rel[,.(weight=sum(weight)),by=.(year,bin=floor(real/real_median/.1)*.1)];rel[,share:=weight/sum(weight),by=year]
  stopifnot(nrow(annual)==19,nrow(regional)==nrow(reg)*19,nrow(monthly)==nrow(reg)*228,
    all(abs(annual$less_hs_share+annual$hs_share+annual$postsecondary_share+annual$university_share-1)<1e-8),
    all(annual$real_p10<=annual$real_p25 & annual$real_p25<=annual$real_median & annual$real_median<=annual$real_p75 & annual$real_p75<=annual$real_p90),
    all(annual$employment_rate>=0 & annual$employment_rate<=1),all(annual$unemployment_rate>=0 & annual$unemployment_rate<=1))
  write_table(annual,file.path(out,'annual_statistics.csv'));write_table(regional,file.path(out,'regional_statistics.csv'))
  write_table(flow,file.path(out,'sample_flow.csv'));write_table(monthly,file.path(out,'monthly_components.csv'))
  write_table(dist,file.path(out,'wage_distribution.csv'));write_table(rel,file.path(out,'relative_wage_distribution.csv'))
  result<-list(country=country,annual=annual,regional=regional,monthly=monthly,flow=flow,dist=dist,relative=rel,
    settings=list(years=YEARS,base_year=BASE_YEAR,cpi_base=base,min_age=if(country=='Canada')15 else 16))
  saveRDS(result,cache);result
}

for(country in c("Canada","US")) build_country(country,TRUE)

if (.Platform$OS.type=='windows') invisible(Sys.setlocale('LC_CTYPE','.UTF-8'))
out <- 'data/processed/quarterly'
dir.create(out,recursive=TRUE,showWarnings=FALSE)
checks <- list()
for (country in c('Canada','US')) {
  x <- build_country(country,FALSE)
  m <- copy(x$monthly)
  m[,quarter:=(month-1L)%/%3L+1L]
  # Average monthly population and pool weighted person-month counts for education shares.
  p <- m[,.(months=uniqueN(month),population=sum(population)/3,
    employment=sum(employment)/3,wage_population=sum(wage_pop)/3,
    n_wage=sum(n_wage),less_hs_share=sum(edu1)/sum(edu_den),
    hs_share=sum(edu2)/sum(edu_den),postsecondary_share=sum(edu3)/sum(edu_den),
    university_share=sum(edu4)/sum(edu_den)),by=.(region,year,quarter)]
  g <- x$regional[,.(region,year,real_gdp)]
  stopifnot(!anyDuplicated(g[,.(region,year)]))
  p <- merge(p,g,by=c('region','year'),all.x=TRUE)
  p[,`:=`(country=country,quarter_id=4L*year+quarter-1L,
    log_real_gdp=log(real_gdp),gdp_frequency='annual_repeated_across_four_quarters')]
  setorder(p,region,year,quarter)
  # Omit the share with less than high school because the four education shares sum to one.
  controls <- c('hs_share','postsecondary_share','university_share','log_real_gdp')
  stopifnot(nrow(p)==nrow(regions(country))*76L,all(p$months==3),
    !anyDuplicated(p[,.(region,quarter_id)]),!anyNA(p),
    all(abs(p$less_hs_share+p$hs_share+p$postsecondary_share+p$university_share-1)<1e-8))
  residuals <- sapply(controls,function(v) {
    p[[v]]-ave(p[[v]],p$region)-ave(p[[v]],p$quarter_id)+mean(p[[v]])
  })
  rank <- qr(scale(residuals))$rank
  stopifnot(rank==length(controls))
  write_table(p,file.path(out,paste0(country,'_quarterly_controls.csv')))
  mw <- fread(file.path(RESULTS,country,'minimum_wage_reference_date.csv'))
  mw[,date:=as.IDate(date)];setorder(mw,region,date)
  mw[,previous_MW:=shift(MW),by=region]
  e <- mw[!is.na(previous_MW)&MW>previous_MW+WAGE_TOLERANCE]
  e[,`:=`(year=year(date),quarter=(month(date)-1L)%/%3L+1L)]
  e[,quarter_id:=year*4L+quarter-1L]
  # Track all changes in the mid-month minimum before classifying policy events.
  e[,`:=`(increase=MW-previous_MW,
    complete_event_window=quarter_id-12L>=2006L*4L & quarter_id+19L<=2024L*4L+3L,
    event_status='descriptive_candidate_not_regression_event')]
  write_table(e,file.path(out,paste0(country,'_minimum_wage_candidates.csv')))
  checks[[country]] <- data.table(country,quarters=76,region_quarters=nrow(p),
    missing_controls=sum(is.na(p)),control_rank=rank,monthly_rate_increases=nrow(e),
    candidates_with_full_window=sum(e$complete_event_window),
    status='DESCRIPTIVE_CONTROLS_READY_FORMAL_MODELS_SEPARATE')
}
write_table(rbindlist(checks),file.path(out,'quarterly_readiness.csv'))
print(rbindlist(checks))

 for(country in c('Canada','US')) {
  dir.create('data/processed/research/data/controls',recursive=TRUE,showWarnings=FALSE)
  dir.create('data/processed/research/data/policy',recursive=TRUE,showWarnings=FALSE)
  dir.create('data/processed/research/data/reference',recursive=TRUE,showWarnings=FALSE)
  ctrl<-fread(paste0('data/processed/quarterly/',country,'_quarterly_controls.csv'))
  put(ctrl,paste0('data/processed/research/data/controls/',country,'_quarterly_controls.csv'))
  pp<-copy(state[[country]]$policy$policy[year>=2006])
  put(pp,paste0('data/processed/research/data/policy/',country,'_quarterly_policy.csv'))
  put(pp[increase>1e-8],paste0('data/processed/research/data/policy/',country,'_event_candidates.csv'))
  dd<-as.data.table(readRDS(O('data',paste0(country,'_analysis_design.rds'))))
  cal<-unique(dd[,.(region=statenum,quarter_id=quarterdate+1960L*4L,population,calibration)])
  put(cal,paste0('data/normalized/',country,'_event_calibration.csv'))
  put(state[[country]]$policy$regions,paste0('data/processed/research/data/reference/',country,'_regions.csv'))
 }

if (.Platform$OS.type=='windows') invisible(Sys.setlocale('LC_CTYPE','.UTF-8'))
suppressPackageStartupMessages({library(data.table);library(haven)})
setDTthreads(4)
out <- 'data/processed/research'
dir.create(file.path(out,'data/microdata'),recursive=TRUE,showWarnings=FALSE)
dir.create(file.path(out,'validation'),recursive=TRUE,showWarnings=FALSE)
audits <- list()
for (country in c('Canada','US')) {
  ref <- file.path('data/processed/descriptive',country)
  cpi <- fread(file.path(ref,'cpi_2006_2024.csv'))
  cpi[,`:=`(year=year(as.IDate(date)),month=month(as.IDate(date)))]
  base <- mean(cpi[year==2016,CPI])
  mw <- fread(file.path(ref,'minimum_wage_reference_date.csv'))
  mw[,`:=`(year=year(as.IDate(date)),month=month(as.IDate(date)))]
  expected <- fread(file.path(ref,'monthly_components.csv'))
  for (yr in 2006:2024) {
    if (country=='Canada') {
      z <- rbindlist(lapply(1:12,function(mo) {
        f <- sprintf('data/raw/LFS/monthly/pub%02d%02d.csv',mo,yr%%100)
        fread(f,select=c('SURVYEAR','SURVMNTH','PROV','AGE_12','LFSSTAT','COWMAIN','FINALWT','EDUC','HRLYEARN'))
      }))
      z <- z[PROV%in%c(10,11,12,13,24,35,46,47,48,59)&AGE_12%in%1:12]
      d <- z[,.(year=SURVYEAR,month=SURVMNTH,region=PROV,weight=FINALWT,
        age_years=NA_integer_,age_group_source=AGE_12,education_source=EDUC,
        education_group=fcase(EDUC%in%0:1,1L,EDUC==2,2L,EDUC%in%3:4,3L,EDUC%in%5:6,4L),
        labour_status_source=LFSSTAT,worker_class_source=COWMAIN,
        employed=LFSSTAT%in%1:2,unemployed=LFSSTAT==3,
        employee=LFSSTAT%in%1:2&COWMAIN%in%1:2,wage_source=HRLYEARN,
        wage_nominal=HRLYEARN/100,allocated_hourly=NA_integer_,allocated_weekly=NA_integer_,
        topcoded_hourly=NA_integer_,topcoded_weekly=NA_integer_)]
    } else {
      z <- as.data.table(read_dta(sprintf('data/normalized/NBER_%d.dta',yr),
        col_select=c('year','month','statefips','age','orgwgt','educ','lfstat','cow1','wageotc_noadj',
          'a_earnhour','a_weekpay','tc_earnhour','tc_weekpay')))
      z <- z[age>=16&statefips%in%unique(expected$region)&is.finite(orgwgt)&orgwgt>0]
      d <- z[,.(year=as.integer(year),month=as.integer(month),region=as.integer(statefips),weight=as.numeric(orgwgt),
        age_years=as.integer(age),age_group_source=NA_integer_,education_source=as.integer(educ),
        education_group=fcase(educ==1,1L,educ==2,2L,educ==3,3L,educ%in%4:5,4L),
        labour_status_source=as.integer(lfstat),worker_class_source=as.integer(cow1),
        employed=lfstat==1,unemployed=lfstat==2,employee=lfstat==1&cow1%in%1:5,
        wage_source=as.numeric(wageotc_noadj),wage_nominal=as.numeric(wageotc_noadj),
        allocated_hourly=as.integer(a_earnhour),allocated_weekly=as.integer(a_weekpay),
        topcoded_hourly=as.integer(tc_earnhour),topcoded_weekly=as.integer(tc_weekpay))]
    }
    stopifnot(all(d$year==yr),all(is.finite(d$weight)&d$weight>0),!anyNA(d$education_group))
    d <- merge(d,cpi[,.(year,month,cpi=CPI)],by=c('year','month'),all.x=TRUE)
    d <- merge(d,mw[,.(year,month,region,mw_midmonth=MW)],by=c('year','month','region'),all.x=TRUE)
    d[,`:=`(country=country,quarter=(month-1L)%/%3L+1L,cpi_base_2016=base,
      valid_wage=employee&is.finite(wage_nominal)&wage_nominal>0)]
    d[,`:=`(quarter_id=4L*year+quarter-1L,wage_real_2016=wage_nominal*base/cpi)]
    # Retain nonworkers for population counts and use valid wages for the pay distribution.
    obs <- d[,.(population=sum(weight),employment=sum(weight[employed]),
      employees=sum(weight[employee]),wage_pop=sum(weight[valid_wage]),
      n_population=.N,n_wage=sum(valid_wage),wx=sum(weight[valid_wage]*wage_nominal[valid_wage]),
      rx=sum(weight[valid_wage]*wage_real_2016[valid_wage]),
      edu1=sum(weight[education_group==1]),edu2=sum(weight[education_group==2]),
      edu3=sum(weight[education_group==3]),edu4=sum(weight[education_group==4])),by=.(region,year,month)]
    cols <- setdiff(names(obs),c('region','year','month'))
    test <- merge(obs,expected[year==yr,c('region','year','month',cols),with=FALSE],by=c('region','year','month'),suffixes=c('_actual','_expected'))
    err <- vapply(cols,function(v) max(abs(test[[paste0(v,'_actual')]]-test[[paste0(v,'_expected')]])/pmax(1,abs(test[[paste0(v,'_expected')]]))),numeric(1))
    stopifnot(nrow(test)==12L*uniqueN(expected$region),all(err<1e-10),!anyNA(d$cpi),!anyNA(d$mw_midmonth))
    fwrite(d,file.path(out,'data/microdata',sprintf('%s_%d.csv.gz',country,yr)),na='',compress='gzip',logical01=TRUE)
    audits[[length(audits)+1L]] <- data.table(country,year=yr,records=nrow(d),valid_wage_records=sum(d$valid_wage),
      months=uniqueN(d$month),regions=uniqueN(d$region),max_relative_error=max(err),status='PASS')
    cat(country,yr,nrow(d),'exported\n')
  }
}
fwrite(rbindlist(audits),file.path(out,'validation/microdata_reconciliation.csv'))
writeLines(capture.output(sessionInfo()),file.path(out,'validation/R_sessionInfo.txt'))

if(.Platform$OS.type=='windows') invisible(Sys.setlocale('LC_CTYPE','.UTF-8'))
BASE <- 'data/processed/appendix'
HAND <- 'data/processed/research'
for(p in c('data','tables','validation','tmp'))
  dir.create(file.path(BASE,p),recursive=TRUE,showWarnings=FALSE)

# Group states by Census region for the descriptive figures and include DC in the South.
groups <- list(Northeast=c('CT','ME','MA','NH','RI','VT','NJ','NY','PA'),
 Midwest=c('IN','IL','MI','OH','WI','IA','KS','MN','MO','NE','ND','SD'),
 South=c('DE','DC','FL','GA','MD','NC','SC','VA','WV','AL','KY','MS','TN','AR','LA','OK','TX'),
 West=c('AZ','CO','ID','MT','NV','NM','UT','WY','AK','CA','HI','OR','WA'))
map <- rbindlist(lapply(names(groups),function(g)data.table(abbr=groups[[g]],census_region=g)))
map <- merge(regions('US'),map,by='abbr')
stopifnot(nrow(map)==51,!anyDuplicated(map$region))
write_table(map,file.path(BASE,'data/us_census_regions.csv'))

stat <- function(x,block,variable,label_en,label_local,unit,w=NULL,n_override=NULL,missing_override=NULL) {
  ok<-is.finite(x);miss<-sum(!ok);x<-x[ok]
  if(is.null(w)) {mu<-mean(x);s<-sd(x);qs<-quantile(x,c(.1,.5,.9),names=FALSE,type=7);nn<-length(x)}
  else {w<-w[ok];mu<-sum(x*w)/sum(w);s<-sqrt(sum(w*(x-mu)^2)/sum(w));qs<-weighted_quantile(x,w,c(.1,.5,.9));nn<-length(x)}
  data.table(block,variable,label_en,label_local,unit,N=if(is.null(n_override))nn else n_override,
    missing=if(is.null(missing_override))miss else missing_override,mean=mu,sd=s,min=min(x),p10=qs[1],median=qs[2],p90=qs[3],max=max(x),
    weighting=if(is.null(w))'equal_observation_weight' else 'survey_weight',
    sd_definition=if(is.null(w))'sample_sd_n_minus_1' else 'weighted_population_sd')
}
checks<-list();all_tables<-list();event_means<-list()
for(country in c('Canada','US')) {
  x<-build_country(country,FALSE);monthly<-copy(x$monthly)
  controls<-fread(file.path(HAND,'data/controls',paste0(country,'_quarterly_controls.csv')))
  policy<-fread(file.path(HAND,'data/policy',paste0(country,'_quarterly_policy.csv')))
  cand<-fread(file.path(HAND,'data/policy',paste0(country,'_event_candidates.csv')))
  events<-cand[quarters_before>=4 & quarters_after>=4]
  setorder(events,region,quarter_id);events[,event_id:=sprintf('%s_%02d_%dQ%d',country,region,year,quarter)]
  events[,anchor_bin:=floor(mw_quarter_max_real_2016*4+1e-10)]
  events[,anchor_real:=anchor_bin/4]
  stopifnot(all(events$mw_quarter_max_real_2016-events$anchor_real>=-1e-9),
    all(events$mw_quarter_max_real_2016-events$anchor_real<.25+1e-9))
  write_table(events,file.path(BASE,'data',paste0(country,'_events_used.csv')))
  # Retain exact wage frequencies for the weighted percentiles.
  freqs<-list();bins<-list();validn<-0L;missingn<-0L
  for(yr in 2006:2024) {
    d<-fread(file.path(HAND,'data/microdata',sprintf('%s_%d.csv.gz',country,yr)),
      select=c('region','year','quarter','weight','valid_wage','employee','wage_nominal','wage_real_2016'),tmpdir=file.path(BASE,'tmp'))
    missingn<-missingn+d[employee==1 & valid_wage==0,.N]
    d<-d[valid_wage==1];validn<-validn+nrow(d)
    freqs[[as.character(yr)]]<-d[,.(weight=sum(weight),n=.N),by=.(wage_nominal,wage_real_2016)]
    d[,bin_id:=floor(wage_real_2016*4+1e-10)]
    bins[[as.character(yr)]]<-d[,.(E=sum(weight)/3,n_bin=.N),by=.(region,quarter_id=4L*year+quarter-1L,bin_id)]
    cat(country,yr,'quarter bins built\n')
  }
  b<-rbindlist(bins);freq<-rbindlist(freqs)
  event_inputs<-fread(paste0('data/normalized/',country,'_event_calibration.csv'))
  b<-merge(b,event_inputs[,.(region,quarter_id,calibration)],by=c('region','quarter_id'),all.x=TRUE)
  stopifnot(!anyNA(b$calibration))

  # Reconcile total employment across wage cells before selecting the ranges for Figure 4.
  total<-merge(b[,.(total_E=sum(E)),by=.(region,quarter_id)],controls[,.(region,quarter_id,wage_population)],by=c('region','quarter_id'))
  stopifnot(nrow(total)==nrow(controls),all(abs(total$total_E-total$wage_population)/total$wage_population<1e-10))
  b[,E:=E*calibration]
  grid<-events[,.(tau=rep(-4:4,each=88),relative_bin=rep(-16:71,times=9)),by=.(event_id,region,event_q=quarter_id,anchor_bin)]
  grid[,`:=`(quarter_id=event_q+tau,bin_id=anchor_bin+relative_bin)]
  grid<-merge(grid,event_inputs[,.(region,quarter_id,N_population=population)],by=c('region','quarter_id'),all.x=TRUE)
  stopifnot(!anyNA(grid$N_population))
  grid<-merge(grid,b,by=c('region','quarter_id','bin_id'),all.x=TRUE)
  # Assign zero employment to empty cells only in quarters with observed survey data.
  grid[is.na(E),`:=`(E=0,n_bin=0L)]
  grid[,y:=E/N_population]
  reference<-grid[tau== -1,.(event_id,relative_bin,y_baseline=y)]
  grid<-merge(grid,reference,by=c('event_id','relative_bin'),all.x=TRUE)
  grid[,`:=`(change_pp=100*(y-y_baseline),relative_wage_lower=relative_bin/4,
    absolute_wage_lower=bin_id/4)]
  stopifnot(nrow(grid)==nrow(events)*9*88,!anyNA(grid$change_pp),all(grid[tau== -1,change_pp]==0),
    all(grid[,uniqueN(tau),by=event_id]$V1==9))
  agg<-grid[,.(change_pp=mean(change_pp),mean_y=mean(y),events=uniqueN(event_id)),by=.(tau,relative_bin,relative_wage_lower)]
  stopifnot(all(agg$events==nrow(events)))
  fwrite(grid,file.path(BASE,'data',paste0(country,'_event_bin_panel.csv.gz')),compress='gzip',na='')

  monthly[,quarter:=(month-1L)%/%3L+1L]
  additions<-monthly[,.(unemployment_rate=100*sum(unemployment)/sum(employment+unemployment),
    near_mw_share=100*sum(near)/sum(wage_pop),mw_midmonth_nominal=sum(mw_sum)/sum(wage_pop),
    mw_midmonth_real=sum(real_mw_sum)/sum(wage_pop)),by=.(region,year,quarter)]
  q<-merge(controls,additions,by=c('region','year','quarter'))
  q<-merge(q,policy[,.(region,year,quarter,mw_quarter_max,mw_quarter_max_real_2016)],by=c('region','year','quarter'))
  q[,employment_rate:=100*employment/population]
  write_table(q,file.path(BASE,'data',paste0(country,'_quarterly_variables.csv')))
  write_table(x$annual,file.path(BASE,'data',paste0(country,'_annual_statistics.csv')))
  write_table(x$regional,file.path(BASE,'data',paste0(country,'_regional_statistics.csv')))
  rows<-list();i<-0L
  add<-function(...) {i<<-i+1L;rows[[i]]<<-stat(...)}
  currency<-if(country=='Canada')'CAD' else 'USD'
  add(freq$wage_nominal,'A','wage_nominal','Nominal hourly wage','Nominal hourly wage',paste0(currency,'/h'),freq$weight,validn,missingn)
  add(freq$wage_real_2016,'A','wage_real_2016','Real hourly wage','Real hourly wage',paste0('2016 ',currency,'/h'),freq$weight,validn,missingn)
  specs<-list(
    c('population','Study population','Study population','persons'),c('employment','Employed population','Employed population','persons'),
    c('wage_population','Valid-wage employees','Valid-wage employees','persons'),c('employment_rate','Employment rate','Employment rate','%'),
    c('unemployment_rate','Unemployment rate','Unemployment rate','%'),c('less_hs_share','Below high school','Below high school','%'),
    c('hs_share','High school','High school','%'),c('postsecondary_share','Some postsecondary or certificate','Some postsecondary or certificate','%'),
    c('university_share','University or higher','University or higher','%'),c('near_mw_share','At or below 110% of minimum','At or below 110% of minimum','%'),
    c('mw_midmonth_nominal','Employee-weighted midmonth minimum','Employee-weighted midmonth minimum',paste0(currency,'/h')),
    c('mw_midmonth_real','Real weighted midmonth minimum','Real weighted midmonth minimum',paste0('2016 ',currency,'/h')),
    c('mw_quarter_max','Quarter maximum minimum wage','Quarter maximum minimum wage',paste0(currency,'/h')),
    c('mw_quarter_max_real_2016','Real quarter maximum minimum','Real quarter maximum minimum',paste0('2016 ',currency,'/h')),
    c('real_gdp','Annual real GDP repeated quarterly','Annual real GDP repeated quarterly',paste0('2017 ',currency,' million')),
    c('log_real_gdp','Natural log of annual real GDP','Natural log of annual real GDP','log'))
  for(s in specs) {v<-q[[s[1]]];if(s[1]%in%c('less_hs_share','hs_share','postsecondary_share','university_share'))v<-v*100;add(v,'B',s[1],s[2],s[3],s[4])}
  cp<-fread(file.path(RESULTS,country,'cpi_2006_2024.csv'));base<-mean(cp[substr(date,1,4)=='2016',CPI])
  table<-rbindlist(rows);table[,country:=country]
  stopifnot(all(is.finite(as.matrix(table[,.(mean,sd,min,p10,median,p90,max)]))),all(table$p10<=table$median),all(table$median<=table$p90))
  write_table(table,file.path(BASE,'tables',paste0(country,'_statistics.csv')))
  for(lang in 'en') {
    localized<-table[,.(block,variable,label=label_en,unit,N,missing,mean,sd,min,p10,median,p90,max,weighting,sd_definition)]
    write_table(localized,file.path(BASE,'tables',paste0(country,'_statistics_',lang,'.csv')))
  }
  all_tables[[country]]<-table
  checks[[country]]<-data.table(country,quarters=nrow(q),all_candidates=nrow(cand),plotted_events=nrow(events),
    event_regions=uniqueN(events$region),cells=nrow(grid),max_anchor_shift=max(events$mw_quarter_max_real_2016-events$anchor_real),
    baseline_max_abs=max(abs(grid[tau== -1,change_pp])),valid_wage_records=validn,excluded_wage_records=missingn,cpi_base_2016=base,status='PASS')
  if(country=='US') {
    r<-merge(copy(x$regional),map[,.(region,census_region)],by='region')
    initial<-r[year==2006,.(region,initial_gdp=real_gdp)]
    r<-merge(r,initial,by='region')
    r[,gdp_weight:=initial_gdp/sum(initial_gdp),by=.(census_region,year)]
    stopifnot(all(abs(r[,sum(gdp_weight),by=.(census_region,year)]$V1-1)<1e-12))
    growth<-r[,.(gdp_index=sum(gdp_index*gdp_weight)),by=.(census_region,year)]
    mm<-merge(monthly,map[,.(region,census_region)],by='region')
    mwagg<-mm[,.(real_MW=sum(real_mw_sum)/sum(wage_pop),nominal_MW=sum(mw_sum)/sum(wage_pop),employee_weight=sum(wage_pop)),by=.(census_region,year)]
    summary<-merge(growth,mwagg,by=c('census_region','year'))
    stopifnot(all(abs(summary[year==2006,gdp_index]-100)<1e-10))
    write_table(summary,file.path(BASE,'data/US_four_region_trends.csv'))
    write_table(r[,.(region,abbr,census_region,year,gdp_weight)],file.path(BASE,'data/US_gdp_region_weights.csv'))
  }
}
write_table(rbindlist(checks),file.path(BASE,'validation/data_checks.csv'))
writeLines(capture.output(sessionInfo()),file.path(BASE,'validation/R_sessionInfo.txt'))
print(rbindlist(checks))

  invisible(list(VARIABLE_DEFINITIONS=VARIABLE_DEFINITIONS))
}
render_appendix_tables <- function() {
 oldwd<-getwd();setwd(RUN);on.exit(setwd(oldwd),add=TRUE)
if(.Platform$OS.type=='windows')invisible(Sys.setlocale('LC_CTYPE','.UTF-8'))
library(data.table);library(grid)
BASE<-'proposal/appendix'
dir.create(file.path(BASE,'tables/figures'),recursive=TRUE,showWarnings=FALSE)
widths<-c(1.7,.8,1.15,.85,rep(.77,7));TW<-sum(widths);TH<-6.6

fmt<-function(v,n=FALSE) {
  if(n)return(formatC(v,format='f',digits=0,big.mark=','))
  if(v==0)return('0')
  if(abs(v)>=1e6 || abs(v)<.001)return(gsub('e([+-]?)0+','e\\1',gsub('e\\+','e',formatC(v,format='e',digits=3))))
  format(signif(v,4),scientific=FALSE,trim=TRUE,big.mark=',')
}
wrap_w<-function(text,width,size=12,family=font_en) {
  tokens<-if(grepl('[\u4e00-\u9fff]',text))strsplit(text,'')[[1]] else strsplit(text,' ')[[1]]
  sep<-if(grepl('[\u4e00-\u9fff]',text))'' else ' '
  lines<-character();line<-''
  for(token in tokens) {
    test<-if(line=='')token else paste(line,token,sep=sep)
    wi<-convertWidth(grobWidth(textGrob(test,gp=gpar(fontsize=size,fontfamily=family))),'in',valueOnly=TRUE)
    if(wi>width && line!='') {lines<-c(lines,line);line<-token} else line<-test
  }
  paste(c(lines,line),collapse='\n')
}
manifest<-list()
for(lang in 'en')for(country in c('Canada','US')) {
  family<-font_en
  ragg::agg_png(file.path(BASE,'tmp/table_measure.png'),width=10,height=7,units='in',res=100)
  d<-fread(file.path(BASE,'tables',paste0(country,'_statistics_',lang,'.csv')))
  labelcol<-if('label'%in%names(d))'label' else paste0('label_',lang)

  head<-c('Variable / level','Unit','Valid N','Missing N','Mean','SD','Minimum','P10','Median','P90','Maximum')
  head<-mapply(wrap_w,head,widths-.08,MoreArgs=list(size=12,family=family),USE.NAMES=FALSE)
  note<-

    paste0('Notes: 2006–2024; ',if(country=='Canada')'ten Canadian provinces, ages 15+, LFS FINALWT.' else '50 US states and DC, ages 16+, NBER MORG earnwt.',
      ' A uses survey weights; N is unweighted and missing N counts employees failing valid-pay criteria. Weighted SD divides by total weight. B gives region-quarters equal weight, with sample SD (N−1). Population averages three monthly weighted counts; education retains nonworkers. Midmonth and quarter-maximum rates are separate. GDP is millions of chained-2017 domestic currency, repeated quarterly. Real pay/minima use mean 2016 CPI. Sources: LFS/NBER MORG, domestic CPI/CPI-U-RS, ESDC/state rates, Statistics Canada/BEA GDP. Four significant digits are displayed; CSVs retain full precision.')
  note<-wrap_w(note,TW-.1,10,family)
  nh<-length(strsplit(note,'\n')[[1]])*12/72+.12
  hh<-max(lengths(strsplit(head,'\n')))*14.4/72+.13
  rows<-list();last<-''
  for(i in seq_len(nrow(d))) {
    row<-d[i]
    if(row$block!=last) {
      rows[[length(rows)+1]]<-list(block=TRUE,text=if(row$block=='A')'A  Individual wages' else 'B  Region-quarter variables',height=.27)
      last<-row$block
    }
    unit<-gsub(' ','\n',row$unit,fixed=TRUE)
    values<-c(row[[labelcol]],unit,fmt(row$N,TRUE),fmt(row$missing,TRUE),vapply(c('mean','sd','min','p10','median','p90','max'),function(k)fmt(row[[k]]),character(1)))
    values[1]<-wrap_w(values[1],widths[1]-.1,12,family)
    nlines<-max(lengths(strsplit(values,'\n')))
    rows[[length(rows)+1]]<-list(block=FALSE,text=values,height=nlines*14.4/72+.1)
  }
  available<-TH-.42-hh-nh-.13;pages<-list();chunk<-list();used<-0
  for(i in seq_along(rows)) {
    row<-rows[[i]];need<-row$height
    if(row$block && i<length(rows))need<-need+rows[[i+1]]$height
    if(length(chunk)>0 && used+need>available) {
      pages[[length(pages)+1]]<-chunk;chunk<-list();used<-0
      if(!row$block) {cont<-list(block=TRUE,text='B  Region-quarter variables continued',height=.27);chunk<-list(cont);used<-.27}
    }
    chunk[[length(chunk)+1]]<-row;used<-used+row$height
  }
  if(length(chunk))pages[[length(pages)+1]]<-chunk
  dev.off()
  draw<-function(part) {
    grid.newpage();pushViewport(viewport(width=unit(TW,'in'),height=unit(TH,'in'),angle=-90))
    title<-paste('Table',if(country=='Canada')'A1' else 'A2',paste(country,'variable descriptive statistics'),paste0('(',part,'/',length(pages),')'))
    grid.text(title,x=unit(.04,'in'),y=unit(TH-.12,'in'),just=c('left','top'),gp=gpar(fontfamily=family,fontface='bold',fontsize=12))
    yy<-TH-.42;xs<-c(0,cumsum(widths))
    rowdraw<-function(txt,h,bg,header=FALSE,block=FALSE) {
      if(block) {
        grid.rect(x=unit(TW/2,'in'),y=unit(yy-h/2,'in'),width=unit(TW,'in'),height=unit(h,'in'),gp=gpar(fill='#EDF1F5',col='#D9D9D9',lwd=.5))
        grid.text(txt,x=unit(.05,'in'),y=unit(yy-h/2,'in'),just='left',gp=gpar(fontfamily=family,fontsize=12,fontface='bold'))
      } else for(j in seq_along(widths)) {
        grid.rect(x=unit(xs[j]+widths[j]/2,'in'),y=unit(yy-h/2,'in'),width=unit(widths[j],'in'),height=unit(h,'in'),gp=gpar(fill=bg,col='#D9D9D9',lwd=.5))
        grid.text(txt[j],x=unit(if(j==1)xs[j]+.05 else xs[j]+widths[j]/2,'in'),y=unit(yy-h/2,'in'),just=if(j==1)'left' else 'centre',gp=gpar(fontfamily=family,fontsize=12,lineheight=1.2,fontface=if(header)'bold' else 'plain'))
      }
      yy<<-yy-h
    }
    rowdraw(head,hh,'#DCE8F2',TRUE)
    for(i in seq_along(pages[[part]])) {row<-pages[[part]][[i]];rowdraw(row$text,row$height,if(i%%2)'white' else '#F5F7FA',block=row$block)}
    grid.text(note,x=unit(.04,'in'),y=unit(yy-.1,'in'),just=c('left','top'),gp=gpar(fontfamily=family,fontsize=10,lineheight=1.2))
    popViewport()
  }
  for(part in seq_along(pages)) {
    stem<-file.path(BASE,'tables/figures',sprintf('%s_table_A_part%d_%s',country,part,lang))
    svglite::svglite(paste0(stem,'.svg'),width=TH,height=TW);draw(part);dev.off()
    if(native_fonts) {
      grDevices::cairo_pdf(paste0(stem,'.pdf'),width=TH,height=TW)
      draw(part)
      dev.off()
    }
    ragg::agg_png(paste0(stem,'.png'),width=TH,height=TW,units='in',res=170);draw(part);dev.off()
    if(!native_fonts) image_pdf(paste0(stem,'.png'),paste0(stem,'.pdf'),TH,TW)
    manifest[[length(manifest)+1]]<-data.table(country,language=lang,part,parts=length(pages),width=TH,height=TW,file=basename(stem))
  }
}
fwrite(rbindlist(manifest),file.path(BASE,'tables/table_pages.csv'),bom=TRUE)
print(rbindlist(manifest))

}

make_tables <- function(state) {

 prepared<-prepare_appendix_data(state)
 oldwd<-getwd();setwd(RUN);on.exit(setwd(oldwd),add=TRUE)
 OUT<-"proposal/appendix";dir.create(file.path(OUT,"tables"),recursive=TRUE,showWarnings=FALSE)
 write_table_local<-function(d,path)data.table::fwrite(d,path,bom=TRUE,na="")
 for(country in c("Canada","US"))for(lang in "en"){
  src<-file.path("data/processed/appendix/tables",paste0(country,"_statistics_",lang,".csv"))
  dst<-file.path(OUT,"tables",basename(src));check(file.exists(src),paste("Missing descriptive data",src))
  file.copy(src,dst,overwrite=TRUE)
  defs<-data.table::copy(prepared$VARIABLE_DEFINITIONS)
  t<-defs[defs$country==country & language==lang & block%in%c("A","B")]
  t[,c("country","language"):=NULL]
  t<-t[,which(!vapply(t,function(v)all(is.na(v)|v==""),logical(1))),with=FALSE]
  write_table_local(t,file.path(OUT,"tables",paste0(country,"_variable_definitions_",lang,".csv")))
 }
 render_appendix_tables()

 invisible(state)
}
make_education_a4 <- function(canada_csv, us_csv, output_dir) {
  suppressPackageStartupMessages({library(ggplot2);library(data.table)})
  fields<-c('university_share','postsecondary_share','hs_share','less_hs_share')

  labels<-list(en=c('University','Postsecondary study or non-university certificate','High school','Below high school'))
  datasets<-lapply(c(Canada=canada_csv,US=us_csv),function(p){
    a<-fread(p);stopifnot(all(c('year',fields)%in%names(a)),identical(as.integer(a$year),2006:2024))
    stopifnot(!anyNA(a[,..fields]),all(as.matrix(a[,..fields])>=0),all(as.matrix(a[,..fields])<=1),max(abs(rowSums(a[,..fields])-1))<1e-8)
    melt(a[,c('year',fields),with=FALSE],id.vars='year',variable.name='education',value.name='share')
  })
  all<-rbindlist(datasets,idcol='country');all[,education:=factor(education,levels=fields)]
  ymax<-max(.4,ceiling(max(all$share)*10)/10)
  cols<-c(Canada='#195A94',US='#181818');lines<-c(Canada='solid',US='dashed')
  wrap<-function(text,lang,width=94){
    if(lang=='en')return(paste(strwrap(text,width=width),collapse='\n'))

  }
  for(lang in 'en')for(group in c('Canada','US','paired')){
d<-if(group=='paired')all else all[country==group]
    sample<-if(group=='Canada')'Canada: ten provinces, ages 15+; LFS FINALWT weights.' else if(group=='US')'US: 50 states and DC, ages 16+; NBER MORG earnwt weights.' else 'Canada: ten provinces, ages 15+, LFS FINALWT weights; US: 50 states and DC, ages 16+, NBER MORG earnwt weights.'
    detail<-'Shares include nonworkers. Postsecondary includes incomplete study and non-university certificates or diplomas; university means bachelor or higher. All panels use the same vertical scale.'
    source<-if(group=='Canada')'Source: Statistics Canada LFS.' else if(group=='US')'Source: NBER CPS MORG.' else 'Sources: Statistics Canada LFS; NBER CPS MORG.'
    key<-if(group=='paired')'Canada corresponds to a; US corresponds to b.' else ''
    nt<-wrap(paste('Note: 2006–2024.',sample,detail,key,source),lang)
    title<-paste(if(group=='paired')'Figure A4' else if(group=='Canada')'Figure A4-a' else 'Figure A4-b','Educational attainment of the study population')
    p<-ggplot(d,aes(year,share,color=country,linetype=country))+geom_line(linewidth=.85)+
      facet_wrap(~education,ncol=1,scales='fixed',labeller=as_labeller(setNames(labels[[lang]],fields)))+
      scale_color_manual(values=cols,breaks=c('Canada','US'),labels=c('Canada','United States'))+
      scale_linetype_manual(values=lines,breaks=c('Canada','US'),labels=c('Canada','United States'))+
      scale_x_continuous(breaks=c(2006,2010,2015,2020,2024),limits=c(2006,2024),expand=expansion(mult=.015))+
      scale_y_continuous(limits=c(0,ymax),breaks=seq(0,ymax,.1),labels=scales::label_percent(accuracy=1),expand=expansion(mult=c(.02,.04)))+
      labs(title=title,x=NULL,y='Share of study population',color=NULL,linetype=NULL,caption=nt)+
      theme_minimal(base_size=10,base_family=font_en)+
      theme(text=element_text(color='#181818'),plot.title=element_text(size=12,face='bold',margin=margin(b=10)),
        strip.text=element_text(hjust=0,size=10,face='bold'),panel.spacing.y=grid::unit(.2,'cm'),
        panel.grid.minor=element_blank(),panel.grid.major=element_line(color='#E8E8E8',linewidth=.3),
        axis.text=element_text(color='#181818',size=9),legend.position=if(group=='paired')'bottom' else 'none',
        legend.key.width=grid::unit(1.1,'cm'),plot.caption=element_text(hjust=0,size=9,lineheight=1.12,margin=margin(t=8)),
        plot.caption.position='plot',plot.margin=margin(7,9,7,7))
    stem<-file.path(output_dir,'figures',group,paste0('figure_A04_',lang));dir.create(dirname(stem),recursive=TRUE,showWarnings=FALSE)
    height<-6.15+.14*length(strsplit(nt,'\n')[[1]])
    save_figure(paste0(stem,'.svg'),p,device=svglite::svglite,width=170/25.4,height=height,bg='white')
    save_figure(paste0(stem,'.pdf'),p,device=figure_pdf,width=170/25.4,height=height,bg='white')
    save_figure(paste0(stem,'.png'),p,device=ragg::agg_png,width=170/25.4,height=height,dpi=170,bg='white')
  }
  invisible(all)
}
make_a3_a9 <- function(canada_csv,us_csv,canada_events,us_events,output_dir) {
 suppressPackageStartupMessages({library(ggplot2);library(data.table);library(patchwork)})
 annual<-rbindlist(lapply(c(Canada=canada_csv,US=us_csv),function(p){a<-fread(p);stopifnot(identical(as.integer(a$year),2006:2024),!anyNA(a$near_mw_share),all(a$near_mw_share>=0 & a$near_mw_share<=.2));a[,.(year,near_mw_share)]}),idcol='country')
 events<-rbindlist(lapply(c(Canada=canada_events,US=us_events),function(p){a<-fread(p);stopifnot(nrow(a)==18,all(sort(unique(a$tau))== -4:4),setequal(a$range,c('below','above')),!anyNA(a$change_pp),!anyDuplicated(a[,.(tau,range)]),max(abs(a[tau== -1,change_pp]))<1e-12);a}),idcol='country')
 events[,range:=factor(range,levels=c('below','above'))]
 limit<-ceiling(max(abs(events$change_pp))*10)/10;stopifnot(limit>0)
 wrap<-function(s,lang,width=94){
  if(lang=='en')return(paste(strwrap(s,width=width),collapse='\n'))

 }
 theme_for<-function(lang)theme_minimal(base_size=10,base_family=font_en)+
  theme(text=element_text(color='#181818'),axis.text=element_text(color='#181818',size=9),axis.title=element_text(size=10),
   plot.title=element_text(size=12,face='bold',margin=margin(b=9)),panel.grid.minor=element_blank(),panel.grid.major=element_line(color='#E8E8E8',linewidth=.3),
   plot.caption=element_text(hjust=0,size=9,lineheight=1.13,margin=margin(t=8)),plot.caption.position='plot',
   legend.position='bottom',legend.title=element_blank(),legend.key.width=grid::unit(.9,'cm'),legend.text=element_text(size=9),plot.margin=margin(6,8,6,6))
 checks<-list()
 save_plot<-function(p,stem,height,id,group,lang){
  dir.create(dirname(stem),recursive=TRUE,showWarnings=FALSE)
  save_figure(paste0(stem,'.svg'),p,device=svglite::svglite,width=170/25.4,height=height,bg='white')
  save_figure(paste0(stem,'.pdf'),p,device=figure_pdf,width=170/25.4,height=height,bg='white')
  save_figure(paste0(stem,'.png'),p,device=ragg::agg_png,width=170/25.4,height=height,dpi=170,bg='white')
 }
 for(lang in 'en')for(id in c(3,9)){
countries<-c(Canada='Canada',US='United States')
  title<-if(id==3)'Employees near the general minimum wage' else 'Employment shares around minimum-wage increases'
  range_labels<-c(below='Below [-4,0)',above='Above [0,18)')
  make_panel<-function(country=NULL){
   wanted<-country
   if(id==3){
    d<-annual
    if(!is.null(country))d<-annual[get('country')==wanted]
    p<-ggplot(d,aes(year,near_mw_share,color=country,linetype=country))+geom_line(linewidth=.85)+
     scale_color_manual(values=c(Canada='#195A94',US='#181818'),breaks=c('Canada','US'),labels=unname(countries))+
     scale_linetype_manual(values=c(Canada='solid',US='dashed'),breaks=c('Canada','US'),labels=unname(countries))+
     scale_x_continuous(breaks=c(2006,2010,2015,2020,2024),limits=c(2006,2024),expand=expansion(mult=.015))+
     scale_y_continuous(limits=c(0,.2),breaks=seq(0,.2,.05),labels=scales::label_percent(accuracy=1),expand=expansion(mult=c(.01,.025)))+
     labs(x=NULL,y='Share of valid-wage employees',color=NULL,linetype=NULL)
    b<-as.data.table(ggplot_build(p)$data[[1]]);b[,`:=`(year=as.integer(x),country=ifelse(colour=='#195A94','Canada','US'))]
    m<-merge(b[,.(year,country,plotted=y)],d,by=c('year','country'));error<-max(abs(m$plotted-m$near_mw_share));stopifnot(nrow(m)==nrow(d),error<1e-12)
   }else{
    d<-events[get('country')==wanted]
    p<-ggplot(d,aes(tau,change_pp,color=range,linetype=range,shape=range,group=range))+
     geom_hline(yintercept=0,color='#888888',linewidth=.35)+geom_vline(xintercept=0,color='#888888',linetype='dashed',linewidth=.35)+
     geom_line(linewidth=.8)+geom_point(size=1.9)+
     scale_color_manual(values=c(below='#195A94',above='#181818'),labels=range_labels)+
     scale_linetype_manual(values=c(below='solid',above='dashed'),labels=range_labels)+scale_shape_manual(values=c(below=16,above=17),labels=range_labels)+
     scale_x_continuous(breaks=-4:4,limits=c(-4,4),expand=expansion(mult=.025))+
     scale_y_continuous(limits=c(-limit,limit),breaks=pretty(c(-limit,limit),n=7),expand=expansion(mult=.02))+
     labs(x='Quarter relative to increase',y='Change (percentage points)',color=NULL,linetype=NULL,shape=NULL)
    b<-as.data.table(ggplot_build(p)$data[[3]]);b[,`:=`(tau=as.integer(x),range=ifelse(colour=='#195A94','below','above'))]
    m<-merge(b[,.(tau,range,plotted=y)],d,by=c('tau','range'));error<-max(abs(m$plotted-m$change_pp));stopifnot(nrow(m)==nrow(d),error<1e-12)
   }
   checks[[length(checks)+1]]<<-data.table(figure=id,language=lang,country=if(is.null(country))'paired' else country,points=nrow(m),max_error=error,status='PASS')
   p+theme_for(lang)
  }
  for(group in c('Canada','US','paired')){
   both<-group=='paired';cc<-if(both)c('Canada','US') else group
   sample<-paste('2006–2024.',if('Canada'%in%cc)'Canada: ten provinces, ages 15+, LFS FINALWT weights.' else '',if('US'%in%cc)'US: 50 states and DC, ages 16+, NBER MORG earnwt weights.' else '')
   detail<-if(id==3)'The numerator counts valid-wage employees earning at or below 110% of the general minimum effective on each month’s 15th, including earnings below the minimum. This is not a legal non-compliance rate. Country-specific regression wage eligibility and survey weights are retained.' else paste0('Blue solid lines and circles show below [-4,0); black dashed lines and triangles show above [0,18). The real event threshold is rounded down to 0.25 and fixed, in 2016 domestic prices. Monthly weighted employee totals are averaged within quarters, with US QCEW calibration; population follows the author repeated-month-total quarterly mean. Changes are relative to quarter -1, then averaged equally over events. ',paste(vapply(cc,function(c)paste0(countries[c],': ',unique(events[get('country')==c,get('events')]),' events'),character(1)),collapse='; '),'. Small, federal and overlapping increases remain, without a 2% screen. Horizontal zero and dashed event-quarter lines are retained; countries share symmetric vertical scales. Descriptive only; no control group or confidence intervals.')
   src<-'Sources as applicable: Statistics Canada LFS/CPI, ESDC/BC rates; NBER CPS MORG, BLS CPI-U-RS, QCEW and Vaghul–Zipperer/EPI/state rates.'
   if(id==3)src<-gsub("QCEW and ","",src,fixed=TRUE)
   nt<-wrap(paste('Note:',sample,detail,src),lang)
   prefix<-paste0('Figure A',id,if(!both)if(group=='Canada')'-a' else '-b' else '')
   if(id==9 && both){
    panels<-lapply(c('Canada','US'),function(c)make_panel(c)+labs(title=paste(if(c=='Canada')'a' else 'b',countries[c])))
    p<-wrap_plots(panels,ncol=2,guides='collect')+plot_annotation(title=paste(prefix,title),caption=nt,theme=theme_for(lang));p<-p&theme(legend.position='bottom')
   }else {
    heading<-paste(prefix,if(!both)countries[group] else '',title)
    if(id==9 && !both && lang=='en')heading<-paste(prefix,countries[group],'\n',title)
    p<-make_panel(if(both)NULL else group)+labs(title=heading,caption=nt)
   }
   height<-3.35+.15*length(strsplit(nt,'\n')[[1]])+.5+if(id==9 && !both && lang=='en').25 else 0
   save_plot(p,file.path(output_dir,'figures',group,sprintf('figure_A%02d_%s',id,lang)),height,id,group,lang)
  }
 }
 dir.create(file.path(output_dir,'validation'),recursive=TRUE,showWarnings=FALSE)
 fwrite(rbindlist(checks),file.path(output_dir,'validation/A03_A09_coordinates.csv'))
 invisible(list(limit=limit,checks=rbindlist(checks)))
}
# Plot descriptive changes separately from the event-study estimates in M1–M4.

make_appendix_figures <- function(state) {
 oldwd<-getwd();setwd(RUN);on.exit(setwd(oldwd),add=TRUE)
 suppressPackageStartupMessages({library(ggplot2);library(patchwork);library(grid);library(scales)})
 fread<-data.table::fread
 write_table<-function(d,path)data.table::fwrite(d,path,bom=TRUE,na="")
INK <- '#181818'; BLUE <- '#195A94'
FILL_ALPHA <- .75
EDU_COLORS <- c(less_hs_share='#242424',hs_share='#173F66',postsecondary_share='#4D86B8',university_share='#B7D3EA')
COUNTRY_COLORS <- c(Canada=BLUE,US=INK)
COUNTRY_LINES <- c(Canada='solid',US='dashed')
FIGURE_TITLES <- list(
 en=c('Real hourly wages','Employment and unemployment rates','Employees near the general minimum wage',
      'Educational attainment of the study population','Regional median hourly wages in 2024','Real regional GDP growth',
      'Real general minimum wages','Real hourly wage distributions'))

EDU_LABELS <- list(en=c('Below high school','High school','Postsecondary','University'))

country_label <- function(x,lang) ifelse(x=="US","United States","Canada")

make_base_plots <- function() {
BASE <- 'data/processed/appendix'
map <- fread(file.path(BASE,'data/us_census_regions.csv'))
group_order <- c('Northeast','Midwest','South','West')

region_colors <- c(Northeast='#181818',Midwest='#686868',South='#195A94',West='#6C9DC6')
region_lines <- c(Northeast='solid',Midwest='dashed',South='dotdash',West='longdash')
plots <- list()
finish <- function(p,country,id,lang,detail,...) {plots[[paste(country,lang,id,sep='_')]] <<- p}
for(country in c('Canada','US')) {
  x<-list(annual=fread(file.path("data/processed/descriptive",country,"annual_statistics.csv")),regional=fread(file.path("data/processed/descriptive",country,"regional_statistics.csv")),dist=fread(file.path("data/processed/descriptive",country,"wage_distribution.csv")));a<-copy(x$annual);r<-copy(x$regional)
  if(country=='US')r<-merge(r,map[,.(region,census_region)],by='region')
  for(lang in 'en') {
    currency<-if(country=='Canada')'CAD' else 'USD'
    money<-paste('2016',currency,'per hour')
    finish(ggplot(a,aes(year))+geom_ribbon(aes(ymin=real_p10,ymax=real_p90),fill='#B7D3EA',alpha=.75)+
      geom_line(aes(y=mean_real_wage,color='Mean'),linewidth=.9)+geom_line(aes(y=real_median,color='Median'),linewidth=.9)+
      scale_color_manual(values=c(Mean=INK,Median=BLUE),labels=c('Mean','Median'))+
      scale_x_continuous(breaks=c(2006,2010,2015,2020,2024))+labs(x=NULL,y=money),country,1,lang,
      'Lines show the weighted mean and median. Shading is P10–P90, not a confidence interval. Monthly CPI converts wages to 2016 average prices.'
)
    z<-melt(a,id.vars='year',measure.vars=c('employment_rate','unemployment_rate'),variable.name='metric')
    labels<-setNames(c('Employment / population','Unemployment / labour force'),c('employment_rate','unemployment_rate'))
    finish(ggplot(z,aes(year,value,color=metric))+geom_line(linewidth=.9)+facet_wrap(~metric,ncol=1,scales='free_y',labeller=as_labeller(labels))+
      scale_color_manual(values=c(employment_rate=BLUE,unemployment_rate=INK))+guides(color='none')+
      scale_y_continuous(labels=scales::label_percent(accuracy=.1))+scale_x_continuous(breaks=c(2006,2010,2015,2020,2024))+labs(x=NULL,y=NULL),country,2,lang,
      'Employment uses the study population as denominator; unemployment uses the labour force. The two panels have different vertical scales.'
)
    finish(ggplot(a,aes(year,near_mw_share))+geom_line(color=BLUE,linewidth=.9)+scale_y_continuous(labels=scales::label_percent(accuracy=.1))+
      scale_x_continuous(breaks=c(2006,2010,2015,2020,2024))+labs(x=NULL,y='Share of valid-wage employees'),country,3,lang,
      'The share earns at or below 110% of the general rate effective on each month’s 15th. It includes pay below that rate and is not a measure of legal non-compliance.'
)
    s<-r[year==2024][order(real_median)];s[,abbr_order:=factor(abbr,levels=abbr)]
    p<-ggplot(s,aes(real_median,abbr_order))+geom_col(fill=BLUE)+labs(x=money,y=NULL)
    if(country=='US') {s[,census_region:=factor(census_region,levels=group_order)];p<-ggplot(s,aes(real_median,abbr_order))+geom_col(fill=BLUE)+
      facet_wrap(~census_region,ncol=2,scales='free_y',labeller=as_labeller(setNames(group_order,group_order)))+
      labs(x=money,y=NULL)+theme(axis.text.y=element_text(size=8.5))}
    finish(p,country,5,lang,'Bars show 2024 employee-weighted median wages. All regions are included; US bars are grouped by Census region. Values are domestic currency, not purchasing-power-adjusted comparisons.'
)
    for(id in 6:7) {
      y<-if(id==6)'gdp_index' else 'mean_real_MW'
      if(country=='Canada') {
        ab<-sort(unique(r$abbr));cols<-setNames(colorRampPalette(c('#181818','#195A94','#A2C6E0'))(10),ab)
        p<-ggplot(r,aes(year,.data[[y]],color=abbr,linetype=abbr))+geom_line(linewidth=.7)+
          scale_color_manual(values=cols)+scale_linetype_manual(values=setNames(rep(c('solid','dashed','dotdash','longdash'),length.out=10),ab))+
          guides(color=guide_legend(ncol=5),linetype=guide_legend(ncol=5))
      } else {
        gr<-fread(file.path(BASE,'data/US_four_region_trends.csv'));gr[,census_region:=factor(census_region,levels=group_order)]
        p<-ggplot(gr,aes(year,.data[[if(id==6)'gdp_index' else 'real_MW']],color=census_region,linetype=census_region))+
          geom_line(linewidth=.9)+scale_color_manual(values=region_colors,labels=waiver())+
          scale_linetype_manual(values=region_lines,labels=waiver())+
          guides(color=guide_legend(ncol=2),linetype=guide_legend(ncol=2))
      }
      p<-p+scale_x_continuous(breaks=c(2006,2010,2015,2020,2024))+labs(x=NULL,y=if(id==6)'2006 = 100' else money)
      detail<-if(id==6) if(country=='Canada')'Each province’s all-industry real GDP at basic prices is indexed to 2006 = 100. Lines describe provinces; the US main panel describes four regional aggregates.'
 else 
        'State GDP indices (2006 = 100) are combined using fixed 2006 state GDP weights within each Census region. These are constructed regional growth indices, not official regional GDP totals. All 51 areas are included.'
 else if(country=='Canada')
        'Province lines average monthly 15th-day general rates using valid-wage employee weights and monthly CPI. These are general rates, not every worker’s legal entitlement.'
 else 
        'Four Census-region lines pool state-month general rates using valid-wage employee weights and monthly CPI. Canada shows provinces; these US lines show regional aggregates, including all 51 areas.'

      finish(p,country,id,lang,detail)
    }
    finish(ggplot(x$dist[bin<100],aes(bin,share,color=factor(year)))+geom_step(linewidth=.85)+scale_color_manual(values=c('2006'=INK,'2024'=BLUE))+
      scale_y_continuous(labels=scales::label_percent())+labs(x=money,y='Employee share per 2-unit bin'),country,8,lang,
      'Lines compare 2006 and 2024 in 2-unit real-wage bins. The display stops at 100; higher wages remain in the denominator. No additional trimming is applied.'
)
  }
}
return(plots)
}

if(.Platform$OS.type=='windows')invisible(Sys.setlocale('LC_CTYPE','.UTF-8'))
library(patchwork);library(grid)
OLD<-'data/processed/appendix';OUT<-ILLUSTRATE_RUN
for(p in c('data','tables','figures/paired','figures/Canada','figures/US','reports','validation','tmp'))dir.create(file.path(OUT,p),recursive=TRUE,showWarnings=FALSE)
previous<-make_base_plots()
captions<-list();plots<-list();panels<-list();eventmeans<-list();checks<-list()
W<-170/25.4
wrap_text<-function(s,lang,width=91) {
  s<-gsub('\u2212','-',s,fixed=TRUE)

  if(lang=='en')return(paste(strwrap(gsub('\n',' ',s),width=width),collapse='\n'))

}
th<-function(lang)theme_minimal(base_size=10,base_family=font_en)+
  theme(text=element_text(color=INK),axis.text=element_text(size=10,color=INK),axis.title=element_text(size=10),
    plot.title=element_text(size=12,face='bold',margin=margin(b=7)),plot.subtitle=element_blank(),
    plot.caption=element_text(size=10,hjust=0,lineheight=1.15,margin=margin(t=10)),
    plot.caption.position='plot',legend.position='bottom',legend.title=element_blank(),legend.text=element_text(size=10),
    legend.key.width=unit(.4,'cm'),legend.spacing.x=unit(.04,'cm'),legend.margin=margin(0,0,0,0),
    strip.text=element_text(size=10),panel.grid.minor=element_blank(),panel.grid.major=element_line(color='#E8E8E8'),
    plot.margin=margin(5,5,5,5))
save_p<-function(p,stem,height) {
  save_figure(paste0(stem,'.svg'),p,device=svglite::svglite,width=W,height=height,bg='white')
  save_figure(paste0(stem,'.pdf'),p,device=figure_pdf,width=W,height=height,bg='white')
  save_figure(paste0(stem,'.png'),p,device=ragg::agg_png,width=W,height=height,dpi=170,bg='white')
}

# Sum employment within each event and divide by the regional population once.
for(country in c('Canada','US')) {
  g<-fread(file.path(OLD,'data',paste0(country,'_event_bin_panel.csv.gz')),tmpdir=file.path(OUT,'tmp'))
  g[,range:=ifelse(relative_bin<0,'below','above')]
  stopifnot(all(g[,uniqueN(N_population),by=.(event_id,tau,range)]$V1==1))
  e<-g[,.(E=sum(E),N_population=N_population[1],bins=.N),by=.(event_id,region,event_q,tau,range)]
  e[,y:=E/N_population]
  e<-merge(e,e[tau== -1,.(event_id,range,y_baseline=y)],by=c('event_id','range'))
  e[,change_pp:=100*(y-y_baseline)]
  a<-e[,.(change_pp=mean(change_pp),events=uniqueN(event_id)),by=.(tau,range)]
  check<-g[,.(change_pp=sum(change_pp)),by=.(event_id,tau,range)]
  check<-merge(check,e[,.(event_id,tau,range,recomputed=change_pp)],by=c('event_id','tau','range'))
  stopifnot(max(abs(check$change_pp-check$recomputed))<1e-10,all(e[tau== -1,change_pp]==0),
    all(a$events==uniqueN(e$event_id)),all(e[range=='below',bins]==16),all(e[range=='above',bins]==72))
  write_table(e,file.path(OUT,'data',paste0(country,'_event_ranges.csv')))
  write_table(a,file.path(OUT,'data',paste0(country,'_event_range_means.csv')))
  eventmeans[[country]]<-a
  checks[[country]]<-data.table(country,events=uniqueN(e$event_id),rows=nrow(e),baseline_max_abs=max(abs(e[tau== -1,change_pp])),aggregation_max_error=max(abs(check$change_pp-check$recomputed)))
}
lim<-ceiling(max(abs(rbindlist(eventmeans)$change_pp))*10)/10
write_table(data.table(symmetric_limit_pp=lim),file.path(OUT,'data/event_axis.csv'))
write_table(rbindlist(checks),file.path(OUT,'validation/event_checks.csv'))

details<-list(
 en=c('Lines show survey-weighted mean and median real hourly wages; shading is P10–P90 at 75% opacity, not a confidence interval.',
 'Employment divides employed people by the study population; unemployment divides unemployed people by the labour force. Panel scales differ.',
 'The numerator includes valid-wage employees earning at or below 110% of the general minimum effective on each month’s 15th. It is not a non-compliance rate.',
 'Four vertical panels, top to bottom: university, postsecondary study or non-university certificate, high school, below high school. Canada is a blue solid line; the US is a black dashed line. Common percentage scale; definitions, population and weights are unchanged.',
 'Bars show survey-weighted regional median real hourly wages in 2024. All ten provinces and 51 US jurisdictions appear; US bars are grouped by Census region.',
 'Each province/state starts at 2006 = 100. Canadian lines are ten provinces; US lines average state indices within four Census regions using fixed 2006 state GDP weights. These are not official regional GDP totals.',
 'General minimum rates on each month’s 15th are deflated with monthly CPI and averaged using valid-wage employee weights. Canada shows ten provinces; the US pools state-months into four Census regions, including all 51 jurisdictions.',
 'Lines compare 2006 and 2024 weighted wage distributions in 2-unit bins. The display stops at 100; higher wages remain in the denominator. No additional trimming is applied.',
 'Top: wage range [−4,0); bottom: [0,18), relative to the event’s fixed real minimum rounded down to 0.25. Bin counts are monthly survey totals divided by three; US counts use QCEW calibration. Population uses the author repeated-month-total quarterly mean, unlike Figure A2. Range ratios are differenced from quarter −1, then averaged equally across 170 Canadian and 404 US events in 2007Q1–2023Q4. Gray precedes the event; blue starts at quarter 0. Lines mark zero change and event quarter. Small, federal and overlapping increases remain; no 2% screen is applied. This is descriptive, with no controls or confidence intervals.'))

note<-function(id,lang,country=NULL) {
  both<-is.null(country)
  if(id==6) {
    sample<-'Annual GDP, 2006–2024; GDP does not use survey weights.'
    src<-'Sources: Statistics Canada 36-10-0711 (basic-price industry GDP); BEA SAGDP1 (state GDP), both chained 2017 domestic currency.'
  } else {
    sample<-if(both)'2006–2024. Canada: ten provinces, ages 15+, LFS FINALWT weights. US: 50 states and DC, ages 16+, NBER MORG earnwt weights.'
 else if(country=='Canada')'Canada: ten provinces, ages 15+, 2006–2024; LFS FINALWT weights.' else 'US: 50 states and DC, ages 16+, 2006–2024; NBER MORG earnwt weights.'
    if(id%in%c(1,3,5,7,8,9))sample<-paste(sample,'Wages use regression eligibility and survey weights; US allocation/self-employment exclusions apply; real amounts use domestic 2016 average CPI prices (CAD/US dollars).'
)
    src<-if(both)'Sources: Statistics Canada LFS/CPI and ESDC/BC rates; NBER CPS MORG, BLS CPI-U-RS and Vaghul–Zipperer/EPI/state rates.'
 else if(country=='Canada')'Sources: Statistics Canada LFS/CPI; ESDC/BC rates.' else 'Sources: NBER CPS MORG; BLS CPI-U-RS; Vaghul–Zipperer/EPI/state rates.'
  }
  paste('Note:',sample,details[[lang]][id],src)
}
titles<-FIGURE_TITLES
titles$en<-c(titles$en,'Employment shares around minimum-wage increases')

heights<-c(3.25,4,3.25,3.6,6.1,3.7,3.7,3.25,4.5)
for(lang in 'en')for(id in 1:9) {
  if(id%in%c(3,4,9))next
  pair<-list()
  for(country in c('Canada','US')) {
    if(id<9) {
      p<-previous[[paste(country,lang,id,sep='_')]]+labs(title=NULL,subtitle=NULL,caption=NULL)+th(lang)
      p<-p+scale_x_continuous(breaks=if(id==5)waiver() else if(id==8)c(0,50,100) else c(2006,2015,2024))
      if(id==1)p<-p+labs(y='Real hourly wage')
      if(id%in%c(3,4))p<-p+labs(y='Share')
      if(id==5)p<-p+labs(x='Real hourly wage')+theme(axis.text.y=element_text(size=10))
      if(id==7)p<-p+labs(y='Real minimum / hour')
      if(id==8)p<-p+labs(x='Real hourly wage',y='Share per 2-unit bin')
      if(id%in%c(6,7))p<-p+guides(color=guide_legend(ncol=if(country=="Canada")5 else 2),linetype=guide_legend(ncol=if(country=="Canada")5 else 2))
    } else {
      a<-copy(eventmeans[[country]]);a[,range:=factor(range,levels=c('below','above'))]
      labels<-setNames(c('Below: [-4, 0)','Above: [0, 18)'),c('below','above'))
      p<-ggplot(a,aes(tau,change_pp))+geom_hline(yintercept=0,color='#888888',linewidth=.4)+
        geom_vline(xintercept=0,color='#888888',linetype='dashed',linewidth=.4)+
        geom_line(data=a[tau<0],color='#777777',linewidth=.6)+geom_line(data=a[tau>= -1],color=BLUE,linewidth=.6)+
        geom_point(aes(color=tau>=0),size=1.9)+scale_color_manual(values=c('FALSE'='#777777','TRUE'=BLUE),guide='none')+
        facet_wrap(~range,ncol=1,labeller=as_labeller(labels))+scale_x_continuous(breaks=-4:4)+
        scale_y_continuous(limits=c(-lim,lim),breaks=pretty(c(-lim,lim),n=5))+
        labs(x='Quarter relative to increase',y='Change (percentage points)')+th(lang)
    }
    letter<-if(country=='Canada')'a' else 'b'
    panel<-p+labs(title=paste0(letter,'  ',country_label(country,lang)))
    pair[[country]]<-panel
    single_note<-wrap_text(note(id,lang,country),lang)
    single<-p+labs(title=wrap_text(paste('Figure',paste0('A',id,'-',letter),country_label(country,lang),titles[[lang]][id]),lang,52),caption=single_note)
    hh<-heights[id]+.55+.16*length(strsplit(single_note,'\n')[[1]])
    save_p(single,file.path(OUT,'figures',country,sprintf('figure_A%02d_%s',id,lang)),hh)
  }
  common<-wrap_text(note(id,lang),lang)
  combined<-wrap_plots(pair,ncol=2)+plot_annotation(title=wrap_text(paste('Figure',paste0('A',id),titles[[lang]][id]),lang,60),caption=common,theme=th(lang))
  hh<-heights[id]+.5+.16*length(strsplit(common,'\n')[[1]])
  stopifnot(hh<10)
  stem<-file.path(OUT,'figures/paired',sprintf('figure_A%02d_%s',id,lang))
  save_p(combined,stem,hh)
  captions[[paste(lang,id)]]<-data.table(language=lang,figure=id,note=note(id,lang),height=hh)
}
make_a3_a9('data/processed/descriptive/Canada/annual_statistics.csv','data/processed/descriptive/US/annual_statistics.csv',file.path(OUT,'data/Canada_event_range_means.csv'),file.path(OUT,'data/US_event_range_means.csv'),OUT)
for(lang in 'en')for(id in c(3,9))captions[[paste(lang,id)]]<-data.table(language=lang,figure=id,note=if(id==3)'Both countries share one set of axes: Canada blue solid, US black dashed; vertical scale 0–20%. Population, valid-wage eligibility and survey weights are unchanged.' else 'Canada left, US right. Within each country blue solid circles show below [-4,0), black dashed triangles show above [0,18). Countries share symmetric scales. Events, denominators, weights and descriptive interpretation are unchanged; no control group or confidence intervals.',height=6)
make_education_a4('data/processed/descriptive/Canada/annual_statistics.csv',
  'data/processed/descriptive/US/annual_statistics.csv',OUT)
for(lang in 'en')captions[[paste(lang,4)]]<-data.table(language=lang,figure=4,
  note='Top to bottom: university, postsecondary, high school, below high school. Canada solid; US dashed. Common percentage scale.',height=7)

group_order<-c('Northeast','Midwest','South','West')
map<-fread(file.path(OLD,'data/us_census_regions.csv'))
r<-merge(fread(file.path(OLD,'data/US_regional_statistics.csv')),map[,.(region,census_region)],by='region')
for(lang in 'en')for(id in 10:11)for(part in 1:2) {
  pp<-list();y<-if(id==10)'gdp_index' else 'mean_real_MW'
  for(j in ((part-1)*2+1):(part*2)) {
    d<-r[census_region==group_order[j]];ab<-sort(unique(d$abbr));n<-length(ab)
    cols<-setNames(colorRampPalette(c('#181818','#506171','#195A94','#9BBFD9'))(n),ab)
    lt<-setNames(rep(c('solid','dashed','dotdash','longdash'),length.out=n),ab)
    pp[[length(pp)+1]]<-ggplot(d,aes(year,.data[[y]],color=abbr,linetype=abbr))+geom_line(linewidth=.55)+
      scale_color_manual(values=cols)+scale_linetype_manual(values=lt)+scale_x_continuous(breaks=c(2006,2010,2015,2020,2024))+
      scale_y_continuous(limits=range(r[[y]])*c(.98,1.02))+guides(color=guide_legend(ncol=6),linetype=guide_legend(ncol=6))+
      labs(title=group_order[j],x=NULL,y=if(id==10)'2006 = 100' else '2016 USD/h')+th(lang)
  }
  title<-paste('Figure',paste0('A',id),if(id==10)'US state real GDP' else 'US state real minimum wages',paste0('(',part,'/2)'))
  detail<-'Each line is one state/DC; the two pages retain all 51 jurisdictions once, with common vertical scales.'
  nt<-wrap_text(paste(if(id==10)
    'Note: 50 US states and DC, 2006–2024. Each state’s real GDP, measured in chained 2017 USD, is indexed to its own 2006 value = 100. No labour-survey weights are applied. Source: BEA SAGDP1.'
 else 
    'Note: 50 US states and DC, ages 16+, 2006–2024. Each state’s general rate effective on each month’s 15th is deflated to 2016 average CPI prices, then averaged using NBER MORG earnwt weights of public/private employees with valid positive wages. Units are 2016 USD per hour. Sources: NBER CPS MORG; BLS CPI-U-RS; Vaghul–Zipperer/EPI/state rates.'
,detail),lang)
  p<-wrap_plots(pp,ncol=1)+plot_annotation(title=title,caption=nt,theme=th(lang))
  save_p(p,file.path(OUT,'figures/US',sprintf('figure_A%02d_part%d_%s',id,part,lang)),7.8)
}
write_table(rbindlist(captions),file.path(OUT,'data/paired_captions.csv'))
cat('A4 figures complete; symmetric event axis:',lim,'pp\n')

 for(country in c('Canada','US')) {
  this_country<-country;dyn<-state$dynamics[country==this_country]
  put(dyn,paste0('data/processed/appendix/data/',country,'_regression_event_dynamics.csv'))
 }

library(patchwork)
BASE<-ILLUSTRATE_RUN
modelen<-c('Baseline','Education controls','GDP control','Education and GDP controls')

for(lang in 'en')for(model_id in 1:4) {
  all<-rbindlist(lapply(c('Canada','US'),function(c){
    d<-fread(paste0('data/processed/appendix/data/',c,'_regression_event_dynamics.csv'))
    d[,country:=c];d[model==model_id]
  }))
  lim<-ceiling(max(abs(c(all$lower,all$upper)))*100*10)/10
  wrap<-function(x) {
    if(lang=='en')return(paste(strwrap(x,91),collapse='\n'))
    wrap_text(x,lang,72)
  }
  panels<-list()
  for(country in c('Canada','US')) {
    region_country<-country
    z<-all[country==region_country]
    stopifnot(nrow(z)==24,uniqueN(z$country)==1)
    letter<-if(country=='Canada')'a' else 'b';id<-11+model_id
    lab<-c(missing='Missing',excess='Excess',net='Net')
    p<-ggplot(z,aes(event_year,estimate*100,color=series,fill=series))+
      geom_hline(yintercept=0,color='grey50',linewidth=.3)+
      geom_vline(xintercept=-.5,color='grey65',linetype=3)+
      geom_ribbon(aes(ymin=100*lower,ymax=100*upper),alpha=.12,color=NA)+
      geom_line(linewidth=.6)+geom_point(size=1.5)+
      scale_color_manual(values=c(missing='#B44B46',excess='#3471A3',net='#258369'),labels=lab)+
      scale_fill_manual(values=c(missing='#B44B46',excess='#3471A3',net='#258369'),labels=lab)+
      scale_x_continuous(breaks=-3:4)+coord_cartesian(ylim=c(-lim,lim))+
      labs(x='Years relative to increase',
        y='Jobs / pre-policy employment (%)',color=NULL,fill=NULL)+
      theme_minimal(base_size=10,base_family=font_en)+
      theme(legend.position='bottom',panel.grid.minor=element_blank(),
        plot.title=element_text(size=12,face='bold'),axis.text=element_text(size=10),
        plot.caption=element_text(size=10,hjust=0,family=font_en))
    panels[[country]]<-p+labs(title=paste(letter,country))
    note<-paste0('2006–2024 regression observations only; 2016 domestic prices. Base year -1. 95% ',
      if(country=='US')'state-clustered t(50)' else 'province-clustered t(9)',' intervals. ',
      if(country=='US')'186 primary events; NBER/QCEW.' else '104 primary events; LFS. Canadian bootstrap p concerns computed linear post-event aggregates only, not dynamic intervals.')

    single<-p+labs(title=wrap(paste0('Figure A',id,'-',letter,' ',country,' ',modelen[model_id])),caption=wrap(note))
    stem<-file.path(BASE,'figures',country,sprintf('figure_A%02d_%s',id,lang))
    for(ext in c('svg','pdf','png'))save_figure(paste0(stem,'.',ext),single,width=170/25.4,height=5.8,device=switch(ext,svg=svglite::svglite,pdf=figure_pdf,png=ragg::agg_png),bg='white')
  }
  nt<-
    '2006–2024 observations only; 2016 domestic prices. Base year -1. Shading: conventional 95% cluster t intervals (Canada: ten provinces, t9; US: 51 jurisdictions, t50). Canada has 104 primary events and the US 186. Canadian Webb bootstrap results concern computed linear post-event aggregates only, not dynamic intervals. Sources: newly computed separate-country R estimates; NBER/QCEW and LFS.'

  p<-wrap_plots(panels,ncol=2,guides='collect')+
    plot_annotation(title=paste0('Figure A',11+model_id,' ',modelen[model_id]),
      caption=wrap(nt),theme=theme(text=element_text(family=font_en),plot.title=element_text(size=12,face='bold',family=font_en),
        plot.caption=element_text(size=10,hjust=0,family=font_en)))&theme(legend.position='bottom')
  stem<-file.path(BASE,'figures/paired',sprintf('figure_A%02d_%s',11+model_id,lang))
  for(ext in c('svg','pdf','png'))save_figure(paste0(stem,'.',ext),p,width=170/25.4,height=6,device=switch(ext,svg=svglite::svglite,pdf=figure_pdf,png=ragg::agg_png),bg='white')
}
}
validate_figures<-function(){
 stems<-character()
 for(lang in "en"){
  for(country in c("Canada","US","paired"))for(id in c(1:9,12:15))
   stems<-c(stems,file.path("figures",country,sprintf("figure_A%02d_%s",id,lang)))
  for(id in 10:11)for(part in 1:2)
   stems<-c(stems,file.path("figures/US",sprintf("figure_A%02d_part%d_%s",id,part,lang)))
 }
 expected<-unlist(lapply(stems,function(s)paste0(s,c(".svg",".pdf",".png"))))
 base<-ILLUSTRATE_RUN;paths<-file.path(base,expected)
 missing<-paths[!file.exists(paths)|file.info(paths)$size==0]
 put(data.table(expected=paths,present=file.exists(paths),bytes=file.info(paths)$size),O("validation/expected_figures.csv"))
 check(!length(missing),paste("Missing figures",paste(missing,collapse=", ")))
 pages<-data.table::fread(O("proposal/appendix/tables/table_pages.csv"))
 for(i in seq_len(nrow(pages)))for(ext in c("svg","pdf","png"))
  check(file.exists(O("proposal/appendix/tables/figures",paste0(pages$file[i],".",ext))),"Missing descriptive table")
 paths
}
make_figures <- function(state) {

 make_appendix_figures(state)
 paths<-validate_figures()
 put(data.table::data.table(path=paths,bytes=file.info(paths)$size,sha256=vapply(paths,sha,character(1))),O("validation/figure_manifest.csv"))

 invisible(paths)
}
code_listing <- function(base) {
  src <- "replicate.R"
  latin <- if(native_fonts) "Consolas" else "mono"
  han <- "sans"
  chars <- unique(strsplit(paste(unlist(lapply(file.path(ROOT,"code",src),readLines,
    encoding="UTF-8",warn=FALSE)),collapse=""),"")[[1]])
  chars <- setdiff(chars,"\t")
  missing <- function(f) systemfonts::glyph_info(chars,family=f)$index==0L
  if (any(missing(latin)&missing(han))) {
    latin <- "sans"
  }
  stopifnot(!any(missing(latin)&missing(han)))
  use_han <- chars[missing(latin)]
  draw_source <- function(x,y,line,size){
    if(!nzchar(line))return(invisible(NULL))
    v <- strsplit(line,"")[[1]]
    groups <- rle(v %in% use_han)
    at <- 1L
    for(k in seq_along(groups$lengths)){
      last <- at+groups$lengths[k]-1L
      fragment <- substr(line,at,last)
      fam <- if(groups$values[k])han else latin
      text(x,y,fragment,adj=c(0,0),cex=size,family=fam)
      x <- x+strwidth(fragment,cex=size,family=fam)
      at <- last+1L
    }
    if(x>1)stop("Code overflow: ",line)
  }
  out <- file.path(base,"R_listing.pdf")
  dir.create(file.path(base,"R"),showWarnings=FALSE)
  if(native_fonts) {
    grDevices::cairo_pdf(out,width=7.15,height=9.72,pointsize=9,onefile=TRUE,family=latin)
    par(mar=rep(0,4),xaxs="i",yaxs="i")
  } else {
    grDevices::pdf(out,width=7.15,height=9.72,paper="special",onefile=TRUE,compress=TRUE)
    image <- tempfile(fileext=".png")
    on.exit(unlink(image),add=TRUE)
  }
  on.exit(dev.off(),add=TRUE)
  page <- 0L
  for(n in src) {
    path <- file.path(ROOT,"code",n)
    stopifnot(file.copy(path,file.path(base,"R",basename(n)),overwrite=TRUE))
    x <- readLines(path,encoding="UTF-8",warn=FALSE)
    s <- character(); num <- character()
    for(i in seq_along(x)){
      txt <- gsub("\t","  ",x[i],fixed=TRUE)
      first <- TRUE
      repeat {
        k <- min(99L,nchar(txt))
        while(nchar(substr(txt,1,k),type="width")>99L) k <- k-1L
        s <- c(s,substr(txt,1,k)); num <- c(num,if(first)as.character(i) else "+")
        if(k==nchar(txt))break
        txt <- substring(txt,k+1L);first <- FALSE
      }
    }
    for(j in seq(1,length(s),by=66L)){
      page <- page+1L; idx <- j:min(j+65L,length(s)); y <- .938-seq_along(idx)*.014
      if(!native_fonts) {
        ragg::agg_png(image,width=7.15,height=9.72,units="in",res=200,pointsize=9)
        par(mar=rep(0,4),xaxs="i",yaxs="i")
      }
      plot.new();plot.window(c(0,1),c(0,1))
      draw_source(0,.968,paste("Appendix B   /   R source code   /   ",n),1.08)
      segments(0,.948,1,.948)
      text(.047,y,num[idx],adj=1,cex=.78,col="#676767")
      for(k in seq_along(idx)) draw_source(.059,y[k]-.004,s[idx[k]],.82)
      if(!native_fonts) {
        dev.off()
        grid::grid.newpage()
        grid::grid.raster(png::readPNG(image,native=TRUE),width=1,height=1)
      }
    }
  }
  page
}
paper_numbers <- function(token,state,d,ncode){
  # Compare the reconstructed US estimates with Cengiz et al. (2019), Table I, column 1.
  key <- c("missing","excess","wage","affected_employment","mw_elasticity")
  ref <- c(-.018,.021,.068,.028,.024)
  h <- lapply(c("author","nber"),function(k){
    a <- fread(O("models",paste0(k,"_historical_effects.csv")))
    a[match(key,metric)]
  })
  stopifnot(all(round(h[[1]]$estimate,3)==ref),all(round(h[[2]]$estimate,3)==ref))

  labs <- c("Missing jobs","Excess jobs","Affected wages","Affected employment","Employment elasticity")
  row <- function(x) paste0(paste(x,collapse=" & ")," \\\\")
  token$replication <- paste(vapply(seq_along(key),function(i) row(c(labs[i],sprintf("%.3f",ref[i]),
    vapply(h,function(z)sprintf("%.4f (%.4f)",z$estimate[i],z$se[i]),""))),""),collapse="\n")
  token$histN <- format(fread(O("models/author_historical_statistics.csv"))[statistic=="N",value],big.mark=",",scientific=FALSE)
  token$histEvents <- fread(O("data/US_historical_events.csv"))[fedincrease==0&overallcountgroup>0,.N]
  token$histCI <- sprintf("[%.2f, %.2f]",100*h[[2]]$lower[4],100*h[[2]]$upper[4])
  token$histEmp <- sprintf("%.2f",100*h[[2]]$estimate[4])
  token$histW <- sprintf("%.2f",100*h[[2]]$estimate[3])
  token$histP <- sprintf("%.3f",h[[2]]$p[4])
  for(cc in c("Canada","US")){
    a <- state$summary[country==cc&model==1]
    for(k in key[1:4])token[[paste0(cc,k)]] <- sprintf("%.2f",100*a[metric==k,estimate])
    token[[paste0(cc,"net")]] <- sprintf("%.3f",100*a[metric%in%c("missing","excess"),sum(estimate)])
    token[[paste0(cc,"offset")]] <- sprintf("%.1f",-100*a[metric=="excess",estimate]/a[metric=="missing",estimate])
    token[[paste0(cc,"unfilled")]] <- sprintf("%.1f",100+100*a[metric=="excess",estimate]/a[metric=="missing",estimate])
    token[[paste0(cc,"B")]] <- sprintf("%.2f",100*fread(O("models",paste0(cc,"_normalization.csv")))[statistic=="B",value])
    token[[paste0(cc,"p")]] <- sprintf("%.3f",a[metric=="affected_employment",p])
    token[[paste0(cc,"pre3")]] <- sprintf("%.3f",d[country==cc&model=="M5"&year=="-3",pp])
    token[[paste0(cc,"pre2")]] <- sprintf("%.3f",d[country==cc&model=="M5"&year=="-2",pp])
  }
  token$webb <- sprintf("%.3f",state$bootstrap[model==1&metric=="affected_employment",p])
  token$listing <- paste(sprintf("\\clearpage\\noindent\\includegraphics[page=%d,width=\\linewidth,height=.957\\textheight,keepaspectratio]{R_listing.pdf}",seq_len(ncode)),collapse="\n")
  token
}
plot_m5 <- function(d) {
  suppressPackageStartupMessages(library(ggplot2))
  paths <- character()
  for(lang in "en") for(id in 16:17) {

    dynamic <- id==17
    x <- if(dynamic) copy(d[year!="avg04"&model=="M5"]) else copy(d[year=="avg04"])
    x[,band:=if(dynamic) year else model]
    x[,band:=factor(band,levels=rev(unique(band)))]
    x[,region:=factor(country,levels=c("Canada","US"),labels=c("Canada","United States"))]
    x[,kind:=if(dynamic) ifelse(as.numeric(year)<0,"pre","post") else ifelse(model=="M5","post","base")]
    for(key in c("Canada","US","paired")) {
      a <- if(key=="paired") x else x[country==key]
      p <- ggplot(a,aes(y=band,x=pp,colour=kind))+
        geom_vline(xintercept=0,linewidth=.4,colour="#53687b")+
        geom_segment(aes(x=lower,xend=upper,yend=band),linewidth=1.1)+
        geom_point(size=2.6)+
        geom_text(aes(label=sprintf("%.3f",pp)),nudge_y=.24,size=3,show.legend=FALSE)+
        facet_wrap(~region,nrow=1)+
        scale_colour_manual(values=c(base="#53687b",post="#006f69",pre="#ad491d"),guide="none")+
        scale_x_continuous(breaks=seq(-2,.5,.5),expand=expansion(mult=.12))+
        scale_y_discrete(expand=expansion(add=.65))+
        labs(x="Change in employment gap from year -1 (pp)",
             y=if(dynamic) "Event year" else NULL)+
        theme_minimal(base_size=11,base_family="sans")+
        theme(panel.grid.major.y=element_blank(),panel.grid.minor=element_blank(),
          panel.grid.major.x=element_line(colour="#e1e8ee"),panel.spacing=grid::unit(1.1,"lines"),
          strip.text=element_text(face="bold",size=12,colour="#14304b"),axis.text=element_text(colour="#263c51"),
          plot.margin=margin(8,12,6,8))
      for(ext in c("png","pdf","svg")) {
        fn <- file.path(ILLUSTRATE_RUN,"figures",key,sprintf("figure_A%02d_%s.%s",id,lang,ext))
        dir.create(dirname(fn),recursive=TRUE,showWarnings=FALSE)
        save_figure(fn,p,width=if(key=="paired")7.3 else 5,height=if(dynamic)4.5 else 3.6,
               device=switch(ext,png=ragg::agg_png,pdf=figure_pdf,svg=svglite::svglite),dpi=220,bg="white")
        paths <- c(paths,fn)
      }
    }
  }
  paths
}
# Report the estimated shortfall, excess and wage-band differences from the current run.
build_paper <- function(d,state) {
  check(requireNamespace("zip",quietly=TRUE),"Install R package zip")
  base <- O("final_paper")
  dir.create(base,recursive=TRUE,showWarnings=FALSE)
  ncode <- code_listing(base)
  fmt <- function(v) sprintf("%.3f",v)
  for(lang in "en") {

    dir <- file.path(base,lang)
    dir.create(file.path(dir,"fig"),recursive=TRUE,showWarnings=FALSE)
    rowtex <- function(...) paste0(paste(...,collapse=" & ")," \\\\")
    countries <- c("Canada","US")
    cname <- countries
    labels <-
                 c("Real hourly pay","Employment rate","Unemployment rate","Near minimum")
    desc <- effects <- avg <- dyn <- character()
    token <- list()
    for(i in 1:2) {
      cc <- countries[i]
      stats <- fread(O("proposal/appendix/tables",paste0(cc,"_statistics_en.csv")))
      token[[paste0(cc,"near")]] <- sprintf("%.2f",stats[variable=="near_mw_share",mean])
      tab <- fread(O("tables",paste0(cc,"_four_models_en.csv")),header=TRUE)
      vars <- c("wage_real_2016","employment_rate","unemployment_rate","near_mw_share")
      for(k in seq_along(vars)) {
        r <- stats[variable==vars[k]]
        stopifnot(nrow(r)==1)
        desc <- c(desc,rowtex(c(cname[i],labels[k],format(r$N,big.mark=",",scientific=FALSE),
                     sprintf("%.2f",c(r$mean,r$sd,r$p10,r$median,r$p90)))))
      }
      for(m in 1:4) {
        sm <- state$summary[country==cc&model==m]
        ep <- sm[metric=="affected_employment"]
        pp <- if(i==1) state$bootstrap[metric=="affected_employment"&model==m,p] else ep$p
        stopifnot(length(pp)==1L)
        effects <- c(effects,rowtex(c(cname[i],paste0("M",m),
                    fmt(100*c(sm[metric=="missing",estimate],sm[metric=="excess",estimate],
                    ep$estimate,sm[metric=="wage",estimate])),sprintf("%.4f",pp))))
      }
      a <- d[country==cc&year=="avg04"]
      token[[paste0(cc,"events")]] <- tab[metric=="primary_events",get("1")]
      token[[paste0(cc,"N")]] <- format(a$N[5],big.mark=",",scientific=FALSE)
      token[[paste0(cc,"mean")]] <- fmt(a$pp[5])
      token[[paste0(cc,"diff")]] <- fmt(a$pp[5]-a$pp[1])
      token[[paste0(cc,"pre")]] <- sprintf("%.4f",a$pre_p[5])
      token[[paste0(cc,"F")]] <- sprintf("%.2f",a$pre_F[5])
      token[[paste0(cc,"CI")]] <- sprintf("[%.3f, %.3f]",a$lower[5],a$upper[5])
      token[[paste0(cc,"first")]] <- fmt(d[country==cc&model=="M5"&year=="0",pp])
      token[[paste0(cc,"last")]] <- fmt(d[country==cc&model=="M5"&year=="4",pp])
    }
    for(m in paste0("M",1:5)){
      z <- d[year=="avg04"&model==m]
      avg <- c(avg,rowtex(c(m,unlist(lapply(1:2,function(j)c(fmt(z$pp[j]),fmt(z$se[j]),sprintf("%.4f",z$pre_p[j])))))))
    }
    for(t in c("-3","-2","0","1","2","3","4")){
      z <- d[model=="M5"&year==t]
      dyn <- c(dyn,rowtex(c(t,unlist(lapply(1:2,function(j)fmt(c(z$pp[j],z$lower[j],z$upper[j])))))))
    }
    token$desc <- paste(desc,collapse="\n");token$effects <- paste(effects,collapse="\n")
    token$means <- paste(avg,collapse="\n");token$dynamic <- paste(dyn,collapse="\n")
    appendix <- character()

    titles <- c("Real hourly wages","Employment and unemployment","Employees at or below 110\\% of the minimum",
        "Educational attainment","Regional median real wages in 2024","Real GDP growth","Real minimum wages",
        "Wage distribution in 2006 and 2024","Employment around increases","US regional real GDP",
        "US regional real minimum wages","M1 baseline","M2 education","M3 GDP","M4 education and GDP")
    for(id in 1:17) for(part in if(id %in% 10:11) c("_part1","_part2") else "") {
      stem <- sprintf("figure_A%02d%s_%s.png",id,part,lang)
      src <- file.path(ILLUSTRATE_RUN,"figures",if(nzchar(part))"US" else "paired",stem)
      dest <- paste0("fig/a",id,part,".png")
      check(file.copy(src,file.path(dir,dest),overwrite=TRUE),src)
      if(id<=15 && !id %in% c(2,3,7,9,12)) appendix <- c(appendix,paste0("\\clearpage\\section*{A",id,
        if(nzchar(part))paste0(".",substr(part,6,6)) else "","\\quad ",titles[id],"}"),
        paste0("\\begin{center}\\includegraphics[width=\\linewidth,height=.82\\textheight,keepaspectratio]{",
        dest,"}\\end{center}"))
    }
    token$appendix <- paste(appendix,collapse="\n")
    token <- paper_numbers(token,state,d,ncode)
    tx <- readLines(file.path(ROOT,"code","paper",paste0(lang,".tex")),encoding="UTF-8",warn=FALSE)
    for(k in names(token)) tx <- gsub(paste0("@@",k,"@@"),as.character(token[[k]]),tx,fixed=TRUE)
    check(!any(grepl("@@",tx,fixed=TRUE)),"incomplete manuscript")
    cut <- grep("\\endgroup\\clearpage\\appendix",tx,fixed=TRUE)
    stopifnot(length(cut)==1)
    body <- c(tx[seq_len(cut-1L)],"\\endgroup","\\end{document}")
    front <- tx[seq_len(grep("^\\\\byline$",tx))]
    extra <- c(front,"\\bigskip\\par{\\Large\\bfseries Appendix}\\end{center}",
      "\\section*{Appendix A. Supplementary figures}",
      "Figures 1--7 in the paper correspond to A2, A3, A7, A9, A12, A16 and A17. The remaining figures appear here.",
      "\\section*{Appendix B. R source code}",
      "\\url{https://github.com/changyiru0323/canada-us-minimum-wage-replication}",
      "\\appendix",tx[(cut+1L):length(tx)])
    for(kind in c("Paper","Appendix")){
      folder <- file.path(base,kind)
      dir.create(file.path(folder,"fig"),recursive=TRUE,showWarnings=FALSE)
      doc <- if(kind=="Paper")body else extra
      writeLines(enc2utf8(doc),file.path(folder,"main.tex"),useBytes=TRUE)
      writeLines("$pdf_mode = 5;",file.path(folder,"latexmkrc"))
      pics <- list.files(file.path(dir,"fig"),pattern="[.]png$",full.names=TRUE)
      main <- basename(pics)%in%paste0("a",c(2,3,7,9,12,16,17),".png")
      chosen <- if(kind=="Paper")pics[main] else pics[!main]
      stopifnot(length(chosen)==if(kind=="Paper")7 else 12,
                all(file.copy(chosen,file.path(folder,"fig"),overwrite=TRUE)))
      files <- c("main.tex","latexmkrc","fig")
      if(kind=="Appendix"){
        stopifnot(file.copy(file.path(base,"R_listing.pdf"),folder,overwrite=TRUE))
        files <- c(files,"R_listing.pdf")
      }
      zip::zipr(file.path(base,paste0(kind,"_EN.zip")),files=files,root=folder,mode="mirror")
      typeset(folder,base,kind)
    }
  }
}
typeset <- function(dir,base,lang) {
  engine <- find_xelatex()
  if(!nzchar(engine)) {
    message("XeLaTeX unavailable. Use the Overleaf archives.")
    return(invisible(FALSE))
  }
  old <- setwd(dir)
  on.exit(setwd(old))
  for(pass in 1:2) { status <- system2(engine,c("-no-shell-escape","-interaction=nonstopmode","-halt-on-error","main.tex"),
                    stdout="typeset.txt",stderr="typeset.txt")
  if(status!=0L || !file.exists("main.pdf")) stop("See the XeLaTeX log: ",file.path(dir,"main.log")) }
  stopifnot(file.copy("main.pdf",file.path(base,paste0(lang,"_EN.pdf")),overwrite=TRUE))
  invisible(TRUE)
}

master_main(analysis_only = "--analysis-only" %in% commandArgs(trailingOnly = TRUE))
