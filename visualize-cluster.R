library(rrstools)
library(tidyverse)

# 地図データの読み込み-----------------------------------------------------

# GitHubからGMLファイルをダウンロード
# あるいは、手元にあるGMLファイルを指定
url <- "https://raw.githubusercontent.com/roborescue/rcrs-server/refs/heads/master/maps/test/map/map.gml"
destfile <- "test.gml"
download.file(url,
              destfile,
              # バイナリデータとして読み込み
              mode= "wb"
              )

# RRSの地図データを読み込み
test_map <- read_rrs_map(destfile)


# 地図データの確認---------------------------------------------------------

# 地図をプロット
ggplot(data = test_map$faces) +
  geom_sf()

# クラスタデータの読み込みと結合-------------------------------------------

# クラスタデータを読み込み
# 1列目がID、2列目がクラスタ番号のCSVファイル「cluster.csv」を用意
clusters <- read_csv("clusters.csv",
                     # 1列目を文字列、2列目を因子として読み込み
                     col_types = "cf"
                     )

# 列「ID」で地図データとクラスタデータを結合
map_with_clusters <- test_map$faces %>%
  left_join(clusters, by = join_by("id"))


# クラスタごとの地図のプロット---------------------------------------------

ggplot(data = map_with_clusters,
       aes(fill = cluster)) +
  geom_sf()
