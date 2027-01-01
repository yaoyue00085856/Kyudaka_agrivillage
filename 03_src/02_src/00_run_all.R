#####################################
#
# 00_run_all.R  一括実行
#
# 2026/12/3 遙嶽(新規)
#
# 使い方:
#   1. 01_org/01_Rekihaku.csv を用意する(データベースれきはくから各自で作成)
#   2. 03_src.Rproj をダブルクリックして RStudio を開く
#   3. コンソールで次を実行
#        source("02_src/00_run_all.R", encoding = "UTF-8")
#
# v1(02_Base_Record_diff.csv)と v2(02_Base_Record_diff_v2.csv)の両方を作り、
#   03_result/v1, 03_result/v2
# に出力します(石高つき)。全体で30分ほどかかります。
#####################################

if(!dir.exists("01_org") || !dir.exists("02_src"))
 stop("作業フォルダが 03_src ではありません。03_src.Rproj から開いてください。")

if(!exists("REKI_FILE"))   REKI_FILE   <- "./01_org/01_Rekihaku.csv"
if(!exists("RESULT_ROOT")) RESULT_ROOT <- "03_result"   # 結果の出力先(作者は公開フォルダの外を指定)
if(!file.exists(REKI_FILE)) stop("01_Rekihaku.csv がありません: ", REKI_FILE,
  "\n  データベースれきはく（旧高旧領取調帳）から各自で用意してください。")

VERSIONS <- list(
 v1 = list(base = "./01_org/02_Base_Record_diff.csv"),
 v2 = list(base = "./01_org/02_Base_Record_diff_v2.csv"))
SCRIPTS <- c("01_JoinData_20261203.R", "02_VillagePoint_20261203.R",
             "03_PolygonField_20261203.R")

#進捗表示（5%ごとに、進捗・経過時間・残り時間の目安）
make_prog <- function(){
 t0 <- NULL; last <- -1; cur <- ""
 function(i, n, lab){
  if(i == 1 || lab != cur){ t0 <<- Sys.time(); last <<- -1; cur <<- lab }
  p <- floor(100 * i / n / 5) * 5
  if(p > last){
   last <<- p
   el  <- as.numeric(difftime(Sys.time(), t0, units = "mins"))
   rem <- if(i > 1) sprintf("%.1f分", el / i * (n - i)) else "-"
   message(sprintf("      %s %3d%%  (%s / %s)  経過 %.1f分  残り約 %s",
                   lab, p, format(i, big.mark = ","), format(n, big.mark = ","), el, rem))
  }
 }
}

t_all <- Sys.time()
step  <- 0
for(v in names(VERSIONS)){
 message("== ", v, " を作成 (", VERSIONS[[v]]$base, ")")
 e <- new.env(parent = globalenv())
 e$REKI_FILE  <- REKI_FILE
 e$BASE_FILE  <- VERSIONS[[v]]$base
 e$RESULT_DIR <- file.path(RESULT_ROOT, v)
 e$.prog      <- make_prog()
 for(s in SCRIPTS){
  step <- step + 1
  message(sprintf("  [%d/%d] %s を実行中 ...", step, length(VERSIONS) * length(SCRIPTS), s))
  t0 <- Sys.time()
  source(file.path("02_src", s), encoding = "UTF-8", local = e)
  message(sprintf("    完了 (%.1f分)", as.numeric(difftime(Sys.time(), t0, units = "mins"))))
 }
}
message(sprintf("すべて完了 (合計 %.1f分)。結果: %s/v1, %s/v2",
                as.numeric(difftime(Sys.time(), t_all, units = "mins")), RESULT_ROOT, RESULT_ROOT))
