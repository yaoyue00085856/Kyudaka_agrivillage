#####################################
#
# 01_データベースれきはくの整理
#
# 2024/7/7 遙嶽
# 2026/12/3 修正(処理内容は変更なし)
#   ・setwd をやめ、03_src を作業フォルダとする相対パスに変更
#     (03_src.Rproj から開けばそのまま動く)
#   ・入出力ファイルを変数で指定できるようにした(00_run_all.R から v1/v2 を切り替え)
#   ・CSV出力を、カンマや " を含む値を "" で囲む形式に変更し、
#     行末の余分なカンマもなくした(備考に , があっても列がずれない)
#   ・進捗表示の行を追加、新規追加村ごとの print を停止
#####################################

#①作業フォルダの確認（03_src であること）
if(!dir.exists("01_org")) stop("作業フォルダが 03_src ではありません。03_src.Rproj から開いてください。")

#入出力ファイル（00_run_all.R で指定されていなければ既定値）
if(!exists("REKI_FILE"))  REKI_FILE  <- "./01_org/01_Rekihaku.csv"
if(!exists("BASE_FILE"))  BASE_FILE  <- "./01_org/02_Base_Record_diff.csv"
if(!exists("RESULT_DIR")) RESULT_DIR <- "./03_result"
if(!file.exists(REKI_FILE)) stop("01_Rekihaku.csv がありません: ", REKI_FILE,
  "\n  データベースれきはく（旧高旧領取調帳）から各自で用意してください。")

#CSV1行の作成（カンマ・"を含む値は""で囲む）
csv_line <- function(x){
 v <- as.character(t(x))
 v[is.na(v)] <- "NA"
 q <- grepl("[,\"\n]", v)
 v[q] <- paste0("\"", gsub("\"", "\"\"", v[q]), "\"")
 paste(v, collapse=",")
}

#データベースれきはく
dBReki<-read.csv(REKI_FILE, fileEncoding="sjis")
#UID毎の緯度経度
UIDloc<-read.csv("./01_org/03_VID_latlon.csv", fileEncoding="sjis")
#基本形式
BaseRecord<-read.csv(BASE_FILE, fileEncoding="sjis")

#出力ファイル名
dir.create(RESULT_DIR, showWarnings=FALSE, recursive=TRUE)
out <- file(file.path(RESULT_DIR, "BaseRecord_Join.csv"), "w", encoding="SJIS")
writeLines("No,RekiID,国ID,郡ID,国郡,村ID,VID,旧国名,旧郡名,村名,ふりがな,旧領名取調帳,旧領名整理,石高,備考,longitude,latitude",out)

for(i in 1:length(BaseRecord[,1])){
 if(exists(".prog")) .prog(i, length(BaseRecord[,1]), "01_JoinData")
 #データベースれきはくの統合
 tmp<-BaseRecord[i,]
 tmp[1]<-i
 if(!is.na(tmp[15])){#れきはくと結合する場合
  tmpdB<-dBReki[dBReki[,1]==as.numeric(tmp[15]),]
  if(tmp[16]==0){#村名が更新されていなければ（Flag=0なら）コピー
  tmp[9]<-tmpdB[4]#村名
  tmp[10]<-tmpdB[5]#ふりがな
  }
  tmp[11]<-tmpdB[6]#取調帳
  if(tmp[17]==0){
    if(!is.na(as.numeric(tmpdB[9]))){
    tmp[13]<-as.numeric(tmpdB[9])#石高が更新されていなければ（Flag=0なら）コピー
   }else{tmp[13]<-0}
  }
  #文字列である場合は0とする
  if(is.na(tmp[13]))tmp[13]<-0

  if(sum(UIDloc[8]==as.character(tmp[6]))!=0){#位置がある場合にコピー
   ll<-UIDloc[UIDloc[8]==as.character(tmp[6]),9:10]
   }else{ll<-t(c(0,0))}

  #print(cbind(tmp[1:14],ll))
  writeLines(csv_line(cbind(i,tmp[,15],tmp[2:14],ll)),out)

 }else{#新規追加村
  ll<-UIDloc[UIDloc[8]==as.character(tmp[6]),9:10]
  if(is.na(tmp[13]))tmp[13]<-0
  #print(cbind(tmp[1:14],ll))
  writeLines(csv_line(cbind(i,0,tmp[2:14],ll)),out)
 }
}
close(out)
