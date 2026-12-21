# Source from the extracted bundle. No publication, no changes to the current app.
local({
src=if(file.exists("app_core.R"))getwd() else dirname(normalizePath(sys.frame(1)$ofile))
stopifnot(all(file.exists(file.path(src,c("app_core.R","test_app_contract.R","app.R")))))
for(pkg in c("shiny","data.table","bslib","Matrix","xgboost","digest"))if(!requireNamespace(pkg,quietly=TRUE))stop("Install ",pkg)
project=Sys.getenv("SPINE_TRACT_PROJECT_DIR",".")
priv=file.path(project,"data","derived","spine6_v1")
stopifnot(startsWith(readLines(file.path(project,"outputs","spine6_v1_summary","STATUS.txt"))[1],"COMPLETE"))
dest=file.path(project,"outputs",paste0("spine6_candidate_",format(Sys.time(),"%Y%m%d_%H%M%S")))
if(dir.exists(dest))stop("Choose a fresh candidate path")
assets=file.path(dest,"data","spine6_v1")
dir.create(assets,recursive=TRUE)
stopifnot(all(file.copy(file.path(src,c("app.R","app_core.R")),dest)))
logo=file.path(src,"..","www","ohsu_logo.png")
if(file.exists(logo)){dir.create(file.path(dest,"www"));stopifnot(file.copy(logo,file.path(dest,"www")))}
ids=c(d6="discharge6_final",hosp="hlos3_final",icu="icu3_final",vent="vent3_final",op="operative_spine_intervention",qh="hospital_los",qi="icu_los_conditional",qv="ventilator_days_conditional")
for(task in names(ids)){
 stem=file.path(priv,paste0(task,"_all"))
 ck=readRDS(paste0(stem,"_done.rds"))
 paths=paste0(stem,c(".json","_encoder.rds"))
 stopifnot(identical(unname(tools::md5sum(paths)),ck$hash),ck$row$evaluation_n==0,
 ck$row$endpoint==ids[[task]],ck$row$reload_error<1e-5)
 stopifnot(all(file.copy(paths,file.path(assets,paste0(ids[[task]],c(".json",".rds"))))))
}
f=list.files(assets);stopifnot(length(f)==16)
data.table::fwrite(data.frame(file=f,sha256=vapply(file.path(assets,f),function(x)digest::digest(file=x,algo="sha256"),character(1))),file.path(assets,"artifacts.csv"))
test=function(){
 old=setwd(dest);on.exit(setwd(old))
 source(file.path(src,"test_app_contract.R"),local=TRUE)
}
test()
zipfile=paste0(dest,".zip")
if(requireNamespace("zip",quietly=TRUE)){
 zip::zipr(zipfile,files=list.files(dest),root=dest)
 message("Candidate bundle: ",zipfile)
}
message("Local test passed. Candidate app: ",dest)
})
