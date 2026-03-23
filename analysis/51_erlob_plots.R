
# Plot ----

erlob_track <- read.csv("data/01_derived_data/50_erlob_trends/erlob_trends.csv") |>
  tidyr::separate(col = short_period, into = c("min_short", "max_short"), sep = "\\-") |>
  tidyr::separate(col = long_period, into = c("min_long", "max_long"), sep = "\\-")


plot_short <- ggplot(erlob_track, aes(y=population))+
  geom_linerange(aes(
    xmin=min_short,
    xmax=max_short,
    colour=short_trend),
    linetype=2)+
  geom_point(aes(x=min_short,colour=factor(short_trend)),size=2)+
  geom_point(aes(x=max_short,colour=factor(short_trend)),size=2)+
  xlab("") + ylab("Populations")+
  scale_color_manual(name = "Trends",values=c("#1a9641","#a6d96a","#f4a582","#ca0020","#999999"))+
  theme_bw()+
  theme(axis.text.y = element_text(size = 5,angle = 45),
        axis.text.x = element_text(angle = 45, size = 8,vjust = 1, hjust=1))

ggsave(
  filename = "figures/50_erlob_trends/short_ERLOB_trends.png",
  plot = plot_short,
  width = 6,
  height = 10,
  dpi = 500)


plot_long <- ggplot(erlob_track, aes(y=population))+
  geom_linerange(aes(
    xmin=min_long,
    xmax=max_long,
    colour=long_trend),
    linetype=2)+
  geom_point(aes(x=min_long,colour=factor(long_trend)),size=2)+
  geom_point(aes(x=max_long,colour=factor(long_trend)),size=2)+
  xlab("") + ylab("Populations")+
  scale_color_manual(name = "Trends",values=c("#1a9641","#a6d96a","#f4a582","#ca0020","#999999"))+
  theme_bw()+
  theme(axis.text.y = element_text(size = 5,angle = 45),
        axis.text.x = element_text(angle = 45, size = 8,vjust = 1, hjust=1))
  
ggsave(
  filename = "figures/50_erlob_trends/long_ERLOB_trends.png",
  plot = plot_long,
  width = 6,
  height = 10,
  dpi = 500)

