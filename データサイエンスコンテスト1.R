df1 = read.csv("データサイエンスコンテスト.csv",header = T)

rownames(df1) <- df1$都道府県
x = df1[,-c(1,315,316)]

library(ggplot2)

df2 = df1
df2$生徒活用ほぼ毎日 = df1$授業でのICT使用頻度_ほぼ毎日_1日複数授業+df1$授業でのICT使用頻度_ほぼ毎日_1日1回程度
df2$学校活用ほぼ毎日 = df1$機器活用_ほぼ毎日_1日複数授業+df1$機器活用_ほぼ毎日_1日1回程度
df2$研修機会 = df1$研修機会_ある + df1$研修機会_どちらかといえばある
ggplot(data = df2,aes(x= df2$生徒活用ほぼ毎日,y = df2$学校活用ほぼ毎日))+geom_point()+
  labs(x = "生徒側ICT活用頻度",y = "学校側ICT活用頻度")+
  theme(text = element_text(family = "Hiragino Sans"))+
  coord_cartesian(xlim = c(0, 100), ylim = c(0, 100))+
  geom_abline(intercept = 0, slope = 1, linetype = "dashed")
cor(df2$学校活用ほぼ毎日,df2$活用ほぼ毎日)

df2[df2$生徒活用ほぼ毎日<25,c(1,319)]
df2[df2$生徒活用ほぼ毎日>75,c(1,319)]
# 学校側の「ほぼ毎日」も2区分を合計
df2$学校活用ほぼ毎日 <-
  df2$機器活用_ほぼ毎日_1日複数授業 +
  df2$機器活用_ほぼ毎日_1日1回程度

# 差を計算（単位：パーセントポイント）
df2$回答割合の差 <-
  df2$学校活用ほぼ毎日 - df2$生徒活用ほぼ毎日

# 差の絶対値が大きい順に表示
df2[
  order(abs(df2$回答割合の差), decreasing = TRUE),
  c("都道府県", "生徒活用ほぼ毎日",
    "学校活用ほぼ毎日", "回答割合の差")
]
install.packages("car")
library(car)
#--------------------------------------------------------
cor(df2$学校活用ほぼ毎日,df2$文章作成上位２)
cor(df2$mati,df2$文章作成上位２)
res = lm(df2$学校活用ほぼ毎日~df2$文章作成上位２+df2$プレゼン上位２+df2$情報整理上位２+df2$情報検索上位２)
res1 =lm(df2$学校活用ほぼ毎日~df2$プレゼン上位２+df2$情報整理上位２+df2$情報検索上位２)
res2 = lm(df2$文章作成上位２~df2$プレゼン上位２+df2$情報整理上位２+df2$情報検索上位２)
res4 = lm(df2$学校活用ほぼ毎日~df2$文章作成上位２+df2$プレゼン上位２+df2$情報整理上位２)
res3 = lm
summary(res)
summary(res1)
summary(res2)
summary(res4)
vif(res)
vif(res1)
vif(res2)
vif(res4)
AIC(res,res1,res4)
#---res#--------------------------------------------------------
resb <- lm(文章作成上位２ ~ 学校活用ほぼ毎日, data = df2)
resp <- lm(プレゼン上位２ ~ 学校活用ほぼ毎日, data = df2)
ress <- lm(情報整理上位２ ~ 学校活用ほぼ毎日, data = df2)
resk <- lm(情報検索上位２ ~ 学校活用ほぼ毎日, data = df2)
summary(resb)
summary(resp)
summary(ress)
summary(resk)



#-----------------------------------------------------------
res = lm(df2$学校活用ほぼ毎日~df2$研修機会_ある+df2$サポート_そう思う+df2$令和７年度中にICT活用指導力の状況の各項目に関する研修を受講した教員の割合)
summary(res)
res = lm(df2$学校活用ほぼ毎日~df2$研修機会_ある+df2$サポート_そう思う)
res = lm(df2$学校活用ほぼ毎日~df2$研修機会_ある)
summary(res)
res5 = lm(df2$学校活用ほぼ毎日~df2$大項目Ａ.平.均+df2$大項目Ｂ.平.均+df2$大項目Ｃ.平.均+df2$大項目Ｄ.平.均)
res6 = lm(df2$機器活用_ほぼ毎日_1日複数授業~df2$大項目Ａ.平.均+df2$大項目Ｂ.平.均+df2$大項目Ｃ.平.均+df2$大項目Ｄ.平.均)
res7 = lm(df2$機器活用_ほぼ毎日_1日1回程度 ~df2$大項目Ａ.平.均+df2$大項目Ｂ.平.均+df2$大項目Ｃ.平.均+df2$大項目Ｄ.平.均)
summary(res5)
summary(res6)
summary(res7)
resA = lm(df2$学校活用ほぼ毎日~df2$大項目Ａ.平.均)
resB = lm(df2$学校活用ほぼ毎日~df2$大項目Ｂ.平.均)
resC = lm(df2$学校活用ほぼ毎日~df2$大項目Ｃ.平.均)
resD = lm(df2$学校活用ほぼ毎日~df2$大項目Ｄ.平.均)
summary(resA)
summary(resB)
summary(resC)
summary(resD)

cor(df2$学校活用ほぼ毎日,df2$サポート_そう思う)
cor(df2$学校活用ほぼ毎日,df2$研修機会)
cor(df2$令和７年度中にICT活用指導力の状況の各項目に関する研修を受講した教員の割合,df2$研修機会)
cor(df2$令和７年度中にICT活用指導力の状況の各項目に関する研修を受講した教員の割合,df2$学校活用ほぼ毎日)
cor(df2$学校活用ほぼ毎日,df2$研修機会_ある)
cor(df2$令和７年度中にICT活用指導力の状況の各項目に関する研修を受講した教員の割合,df2$研修機会_ある)


ggplot(data = df2,aes(x=令和７年度中にICT活用指導力の状況の各項目に関する研修を受講した教員の割合, y=学校活用ほぼ毎日))+
  theme(text = element_text(family = "Hiragino Sans"))+
  geom_point()
ggplot(data = df2,aes(x=令和７年度中にICT活用指導力の状況の各項目に関する研修を受講した教員の割合, y=研修機会))+
  theme(text = element_text(family = "Hiragino Sans"))+
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "red") +
  geom_point()

df_num <- df2[, sapply(df2, is.numeric)]
cor1 = cor(df2$機器活用_ほぼ毎日_1日複数授業,df_num)
cor(df2[, -1], use = "pairwise.complete.obs")

cor_df <- data.frame(
  項目 = colnames(cor1),
  相関係数 = as.numeric(cor1)
)
cor_df <- subset(cor_df, abs(相関係数) >= 0.3)
ggplot(cor_df, aes(x = reorder(項目, 相関係数), y = 相関係数)) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  labs(
    x = NULL,
    y = "相関係数",
    title = "機器活用頻度と各項目の相関"
  ) +
  theme_minimal() +
  theme(text = element_text(family = "Hiragino Sans"))
#--------------------------------------------------------
#描写
install.packages("tidyr")
install.packages("dplyr")
library(ggplot2)
library(tidyr)
library(dplyr)

items <- list(
  list(col = "情報整理上位２", file = "01_情報整理.png"),
  list(col = "文章作成上位２", file = "02_文章作成.png"),
  list(col = "プレゼン上位２", file = "03_プレゼン.png"),
  list(col = "情報検索上位２", file = "04_情報検索.png"),
  list(col = "大項目Ｂ.平.均", file = "05_大項目B.png"),
  list(col = "研修機会_ある", file = "研修機会あり.png")
)

for (item in items) {
  # 1. 各項目の単回帰を実行して、切片・傾き・R2値を自動取得
  f <- as.formula(paste0(item$col, " ~ 学校活用ほぼ毎日"))
  m <- lm(f, data = df2)
  b0 <- coef(m)[1]                 # 切片
  b1 <- coef(m)[2]                 # 傾き
  r2 <- summary(m)$r.squared       # 決定係数 R^2
  
  # グラフ内に表示するテキスト（例: y = 0.36x + 33.9 \n R² = 0.48）
  stat_label <- sprintf("y = %.2fx + %.1f\nR² = %.2f", b1, b0, r2)
  
  # 2. プロット作成
  p <- ggplot(df2, aes(x = 学校活用ほぼ毎日, y = .data[[item$col]])) +
    geom_smooth(method = "lm", color = "#1f77b4", fill = "#1f77b4", alpha = 0.15, linewidth = 1.2) +
    geom_point(color = "#2b5c8f", alpha = 0.8, size = 3.2) +
    # グラフ右下の空きスペース（x = Inf, y = -Inf）に枠付きボックスで回帰式とR2を配置
    annotate(
      "label",
      x = Inf, y = -Inf,
      hjust = 1.08, vjust = -0.25,
      label = stat_label,
      size = 4.8,
      fontface = "bold",
      color = "#1f77b4",
      fill = "white",
      alpha = 0.9,
      label.padding = unit(0.45, "lines"),
      label.r = unit(0.2, "lines")
    ) +
    scale_y_continuous(limits = c(30, 100), breaks = seq(30, 100, 10)) +
    theme_minimal(base_size = 15, base_family = "Hiragino Sans") + # Windowsの場合は "Yu Gothic"
    theme(
      plot.title = element_blank(),
      axis.title = element_blank(),
      panel.grid.minor = element_blank(),
      panel.border = element_rect(color = "gray80", fill = NA, linewidth = 0.8)
    )
  
  ggsave(filename = item$file, plot = p, width = 7.5, height = 5.5, dpi = 300, bg = "white")
}

#--------------------------------------------------------

rownames(df1) <- df1$都道府県
x = df1[,-c(1,315,316)]

一定の列 <- names(x)[vapply(x, function(z) sd(z) == 0, logical(1))]
一定の列
df2 <- x[, !(names(x) %in% 一定の列), drop = FALSE]

# 主成分分析
res1 <- prcomp(df2, center = TRUE, scale. = TRUE)
res1 = prcomp(df2,scale = T) 
summary(res1)
plot(res1)
biplot(res1) 

par(family = "Hiragino Sans")

# 第1・第2主成分の負荷量
loadings <- res1$rotation[, 1:2]

# 2つの主成分との関係が強い上位20項目を選ぶ
strength <- rowSums(loadings^2)
top <- order(strength, decreasing = TRUE)[1:20]
L <- loadings[top, ]

# 項目の矢印を描く
plot(
  L,
  type = "n",
  xlab = "第1主成分の負荷量",
  ylab = "第2主成分の負荷量",
  xlim = range(c(0, L[, 1])) * 1.3,
  ylim = range(c(0, L[, 2])) * 1.3
)
abline(h = 0, v = 0, col = "gray")
arrows(0, 0, L[, 1], L[, 2], length = 0.08, col = "tomato")
text(L[, 1], L[, 2], labels = rownames(L), cex = 0.7, pos = 3)



#--------------------------------------------
library(ggplot2)

target <- "授業でのICT使用頻度_ほぼ毎日_1日複数授業"


cor_values <- cor(df2, df2[[target]], use = "pairwise.complete.obs")[, 1]

threshold <- 0.3
selected <- cor_values[
  names(cor_values) != target &
    !is.na(cor_values) &
    abs(cor_values) >= threshold
]


selected <- selected[order(abs(selected), decreasing = TRUE)]
print(selected)

plot_data <- data.frame(
  項目 = names(selected),
  相関係数 = unname(selected)
)

ggplot(plot_data, aes(x = reorder(項目, 相関係数), y = 相関係数)) +
  geom_col(aes(fill = 相関係数 > 0)) +
  coord_flip() +
  scale_fill_manual(values = c("TRUE" = "tomato", "FALSE" = "steelblue")) +
  labs(
    title = "授業でのICT使用頻度との相関",
    subtitle = paste0("相関係数の絶対値が ", threshold, " 以上"),
    x = NULL,
    y = "相関係数"
  ) +
  theme_minimal(base_family = "Hiragino Sans") +
  theme(legend.position = "none")

