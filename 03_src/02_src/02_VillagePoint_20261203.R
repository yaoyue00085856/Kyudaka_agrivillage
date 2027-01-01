#####################################
#
# ②	近世村ポイントデータの作成
#
# 2024/4/7 遙嶽
# 2026/12/3 修正(処理内容は変更なし)
#   ・setwd をやめ、03_src を作業フォルダとする相対パスに変更
#   ・入出力フォルダを変数で指定できるようにした
#   ・01_JoinData の出力から行末の余分なカンマがなくなったため、列番号を1つずつ後ろにずらした
#     (以前は余分なカンマのため read.csv が1列目を行名として読み、列番号が1つ前にずれていた)
#   ・CSV出力を、カンマや " を含む値を "" で囲む形式に変更し、行末の余分なカンマもなくした
#   ・進捗表示の行を追加、1村ごとの print を停止
#####################################

#作業フォルダの確認（03_src であること）
if(!dir.exists("01_org")) stop("作業フォルダが 03_src ではありません。03_src.Rproj から開いてください。")
if(!exists("RESULT_DIR")) RESULT_DIR <- "./03_result"

#CSV1行の作成（カンマ・"を含む値は""で囲む）
csv_line <- function(x){
 v <- as.character(t(x))
 v[is.na(v)] <- "NA"
 q <- grepl("[,\"\n]", v)
 v[q] <- paste0("\"", gsub("\"", "\"\"", v[q]), "\"")
 paste(v, collapse=",")
}

#読み込み
tmp<-read.csv(file.path(RESULT_DIR, "BaseRecord_Join.csv"), fileEncoding="sjis")

#明治の村ごとの石高（合計）と多い順の領分

#【列番号】1:No 2:RekiID 3:国ID 4:郡ID 5:国郡 6:村ID 7:VID 8:旧国名 9:旧郡名
#          10:村名 11:ふりがな 12:旧領名取調帳 13:旧領名整理 14:石高 15:備考 16:longitude 17:latitude
kokudaka_col<-14#石高1のフィールド（旧13）
ryobun_col<-13#旧領名整理のフィールド（旧12）

#VID
city<-unique(tmp[,7])#（旧6）
l<-length(city)


out <- file(file.path(RESULT_DIR, "近世村ポイントデータ.csv"), "w", encoding="SJIS")
writeLines("番号,相給,国ID,国名,郡ID,郡名,国郡,村ID,VID,村名,よみ,石高計,領分１,石高１,領分２,石高２,領分３,石高３,領分４,石高４,領分５,石高５,領分６,石高６,Longitude,Latitude",out)
for(i in 1:l){
 if(exists(".prog")) .prog(i, l, "02_VillagePoint")
 ss<-tmp[tmp[,7]==city[i],]#（旧6）
 kokudaka<-as.numeric(as.character(ss[,kokudaka_col]))
 meiji_city<-as.character(ss[,ryobun_col])

 t<-aggregate(kokudaka,by=list(meiji_city), FUN=sum)

#領分並び替え
if(length(t[,1])==1){
li<-rep(0,2)
li[1]<-t[,1]
li[2]<-t[,2]
}else{
	#並び替え
	t<-t[order(-(t[,2])),]
	j<-length(t[,1])
	li<-rep(0,2*j)
	for(k in 1:j){
		li[k*2-1]<-t[k,1]
		li[k*2]<-t[k,2]
	}
}

#相給カウント
if(length(t[,1])==1){ai<-1}else{ai<-length(t[,1])}

#（旧 c(2,7,3,8,4,5,6,9,10) と c(15:16)）
tl<-c(i,ai,as.character(ss[1,c(3,8,4,9,5,6,7,10,11)]),sum(kokudaka),li,rep("",12-length(t[,1])*2),as.character(ss[1,c(16:17)]))
#print(tl)
writeLines(csv_line(tl),out)

}

close(out)
