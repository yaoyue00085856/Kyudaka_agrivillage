#####################################
#
# ③	近世村ポリゴンデータの作成
#
# 2023/11/08 遙嶽
# 2026/12/3 修正(処理内容は変更なし)
#   ・setwd をやめ、03_src を作業フォルダとする相対パスに変更
#   ・入出力フォルダを変数で指定できるようにした
#   ・読み書きの文字コードを Shift_JIS に明示(R 4.2 以降でも同じ結果になるように)
#   ・02_VillagePoint の出力から行末の余分なカンマがなくなったため、列番号を1つずつ後ろにずらした
#   ・CSV出力を、カンマや " を含む値を "" で囲む形式に変更し、行末の余分なカンマもなくした
#   ・進捗表示の行を追加
# 2026/12/17 修正(処理内容は変更なし)
#   ・入力ファイル名を 04_RekihakuRecord_VID_AID.csv から 04_VID_AID.csv に変更(中身は同じ)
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

#出力ファイル名
output<-file.path(RESULT_DIR, "近世村ポリゴンデータ.csv")
filename<-file.path(RESULT_DIR, "近世村ポイントデータ.csv")
VID<-read.csv("./01_org/04_VID_AID.csv", fileEncoding="sjis")
tmp<-read.csv(filename, fileEncoding="sjis")

#【tmp の列番号】1:番号 2:相給 3:国ID 4:国名 5:郡ID 6:郡名 7:国郡 8:村ID 9:VID 10:村名 11:よみ
#   12:石高計 13:領分１ 14:石高１ … 23:領分６ 24:石高６ 25:Longitude 26:Latitude

#VIDをtmpに結合
UID<-rep("0",length(tmp[,1]))
for(i in 1:length(tmp[,1])){
 if(exists(".prog")) .prog(i, length(tmp[,1]), "03_PolygonField (1/2)")
 if(tmp[i,25]>0) UID[i]<-VID[VID[,2]==tmp[i,9],3]#（旧 tmp[i,24] と tmp[i,8]）
}

#明治の村ごとの石高（合計）と多い順の領分

kokudaka_col<-9#石高1（未使用）
ryobun_col<-7#旧領名（未使用）

#統合コード
Key<-VID[,3]
city<-unique(Key)
l<-length(city)


#IDの開始番号
id<-1

out <- file(output, "w", encoding="SJIS")
writeLines("番号,村数,国ID,国名,郡ID,郡名,国郡,村ID,AID,村名,よみ,石高計,領分１,石高１,領分２,石高２,領分３,石高３,領分４,石高４,領分５,石高５,領分６,石高６,領分７,石高７,領分８,石高８",out)

for(i in 1:l){
if(exists(".prog")) .prog(i, l, "03_PolygonField (2/2)")
ss<-tmp[UID==city[i],]

#石高（列番号はすべて旧+1）
meiji_city<-c(as.character(ss[,13]),as.character(ss[,15]),
as.character(ss[,17]),as.character(ss[,19]),
as.character(ss[,21]),as.character(ss[,23]))
kokudaka<-c(as.numeric(as.character(ss[,14])),
as.numeric(as.character(ss[,16])),
as.numeric(as.character(ss[,18])),
as.numeric(as.character(ss[,20])),
as.numeric(as.character(ss[,22])),
as.numeric(as.character(ss[,24])))


#領分と石高統合
t<-aggregate(kokudaka,by=list(meiji_city), FUN=sum)
#無名""の削除
t<-t[t[,1]!="",]

d<-length(ss[,1])
#村名の統合,村IDUID

if(d==1){#単一の場合
 vi<-as.character(ss[,10])
 viy<-as.character(ss[,11])
 sid<-as.character(ss[,8])
 uid<-as.character(ss[,9])
}else{
 vi<-as.character(ss[1,10])#名称の統合
 viy<-as.character(ss[1,11])#よみかたの統合
 for( j in 2:d){
  vi<-paste(vi,as.character(ss[j,10]),sep="・")
  viy<-paste(viy,as.character(ss[j,11]),sep="・")
  sid<-paste(as.character(ss[1,8]),"A",sep="")
#UIDに最小の番号を用いる（2021/12/19に変更なのでそれ以前のものは要修正）
  uid<-paste(sort(as.character(ss[,9]))[1],"A",sep="")
 }
}

#統合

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

li<-c(li,rep("",16-length(li)))

tl<-c(i,d,t(ss[1,3:7]),sid,uid,vi,viy,sum(ss[,12]),li)#（旧 ss[1,2:6] と ss[,11]）
#print(tl)
writeLines(csv_line(tl),out)
}

close(out)
