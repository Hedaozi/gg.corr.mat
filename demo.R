source('gg.corr.mat.R')

data(iris)
# 参数说明
#   data.corr 传入的数据，只包含需要的列
#   lbls 默认为NULL，使用列名；若设置，长度需与列数一致，且不重复。
#   smooth_method 平滑方法，默认为loess函数，使用`?ggplot2::geom_smooth`查看更多信息。
#   smooth_formula 平滑公式，默认为y ~ x，使用`?ggplot2::geom_smooth`查看更多信息。
gg.corr.mat(
  iris[,1:4],
  lbls = c('萼片长度', '萼片宽度', '花瓣长度', '花瓣宽度')
) -> ggmat.test
ggmat.test

ggsave("ggmat.png", ggmat.test, width = 7, height = 7, dpi = 400)
