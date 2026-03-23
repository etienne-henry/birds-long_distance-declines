library(data.table)
library(EnvStats)
library(gdata)
library(stringr)
library(countrycode)
library(ggplot2)
library(ggpmisc)



{
  # Downlad Species national indices from Brlik et al. (2021)
  df <- fread('https://zenodo.org/record/4590199/files/national_indices2017.csv?download=1')
  
  # Pass from wide to long format
  
  df <- melt(df, id.vars=c("species","euring_code","scheme","type"))
  df <- dcast(df, species+euring_code+scheme+variable~type, fun.aggregate = sum)
  df <- df[,c("euring_code","species","scheme","variable","index","se")]
  names(df) <- c("Code","Species","CountryGroup","Year","Index","Index_SE")
  df <- droplevels(na.omit(df))
  df$Species[df$Species=="Delichon urbica"] <- "Delichon urbicum"

  #df$Species <- as.factor(df$Species)

  df$Year <- as.numeric(as.character(df$Year))
  
  
  sps_list <- read.csv2("./data/sps_list.csv") %>%
    dplyr::select(Code, Latin)

  sps_track <- sps_list$Latin
  
  df_t <- df %>%
    dplyr::filter(Species %in% sps_track) %>%
    dplyr::filter(CountryGroup != "Germany East" | Species != "Ciconia ciconia")
  
  df_t$CountryGroup[df_t$CountryGroup=="Germany West"] <- "Germany"
  df_t$CountryGroup[df_t$CountryGroup=="Germany East"] <- "Germany"

  df_t <- df_t %>%
    dplyr::group_by(Species, 
                    CountryGroup, 
                    Year) %>%
    dplyr::summarise(Index = mean(Index, na.rm= T), 
                     Index_SE = mean(Index_SE, na.rm=T)) %>%
    ungroup()
  
  
}

  
df_p <- df_t %>%
  tidyr::separate(col=Species, into=c('gender', 'sps'), sep=' ') %>%
  dplyr::mutate(gender = stringr::str_extract(gender, "^.{3}")) %>%
  dplyr::mutate(sps = stringr::str_extract(sps, "^.{3}"))

df_p$iso3 <- countrycode(df_p$CountryGroup, origin = 'country.name', destination = 'iso3c')


df_f <- df_p %>%
  dplyr::mutate( population = paste(gender, sps, iso3, sep= "_")) %>%
  dplyr::select(-c(gender, sps,CountryGroup, iso3))

length(unique(df_f$population))

pop_list <- read.csv("./data/pop_list.csv") 
pop_list <- pop_list$population

pec_pop <- df_f %>%
  dplyr::filter(population %in% pop_list)


pec_df <- data.frame()


for (i in unique(pec_pop$population)){
  
  #i <- "Mer_api_PRT"
  
  pec_one_pop <- pec_pop %>%
    dplyr::filter(population == i)
  
  model <- lm(Index~Year, data= pec_one_pop)
  
  coef_reg <- as.numeric(model$coefficients[2])
  
  pec_one_df <- data.frame(population = i, 
                           trend_pecbms = coef_reg) 
  
  
  pec_df <- bind_rows(pec_df, pec_one_df)
  
}

#write.csv(x = pec_df, file= "./data/PECBMS/Trends_PECBMS.csv", row.names = F)


ggplot(pec_one_pop, aes(x=Year, y=Index)) + 
  geom_pointrange(aes(ymin=Index-Index_SE, ymax=Index+Index_SE), color = "grey40", size = 0.8)+
  geom_hline(yintercept = 100, linetype="dashed") +
  labs(title=i, x="", y = "Index")+
  stat_poly_line(color= "black") +
  stat_poly_eq(use_label(c("eq", "p.value.label")))+
  theme_classic()

 