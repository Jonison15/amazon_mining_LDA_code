#Instalar apcotes
install.packages("readxl")
install.packages("tm")
install.packages("topicmodels")
install.packages("tidytext")
install.packages("dplyr")
install.packages ("stringr")
install.packages ("Snowballc")
install.packages ("Matrix")
install.packages ("tidyr")
install.packages ("ldatuning")
install.packages ("ggplot2")
install.packages ("wordcloud")
install.packages ("RColorBrewer")
install.packages ("writexl")
install.packages ("kableExtra")
install.packages ("slam")

# Carregar bibliotecas
library(readxl)
library(tm)
library(topicmodels)
library(tidytext)
library(dplyr)
library(stringr)
library(SnowballC)
library(Matrix)
library(tidyr)
library(ldatuning)
library(ggplot2)
library(wordcloud)
library(RColorBrewer)
library(writexl)
library(kableExtra)
library(slam)



# Ler os arquivo Excel

# Definir o diret?rio onde os arquivos Excel est?o localizados
diretorio <- "C:/Users/......."


# Listar todos os arquivos .xls e .xlsx no diret?rio
arquivos_excel <- list.files(path = diretorio, pattern = "\\.xls[x]?$", full.names = TRUE)

# Criar uma lista para armazenar os dados de todos os arquivos
dados <- lapply(arquivos_excel, read_excel)


# Se quiser combinar todos os dados em um ?nico data frame:
data <- do.call(rbind, dados)


# Verificar os dados combinados
head(data)

# Extrair e pr?-processar os textos
###essas duas priemiras fun??es "data$text" e "data$paperID", estou criando duas colunas "text" e "paperID" dentro da planilha data.

data$text <- paste(data$title, data$country, data$abstract, sep=" ")
data$paperID <-paste(data$Key,data$year , sep=" ")
data$year <- paste(data$year, sep=" ")
data<-as.data.frame(data)
head(data)
write.table(data, "data.csv", sep = ";")

##Novo arquivo/objeto eliminar as informa??es irrelevantes, para deixar apenas o "Text" e "paperID"
DF <- as.data.frame(cbind(data$paperID, data$text))
names(DF) <- c("doc_id", "text")
names(DF) <- c("doc_id", "text")
head(DF)

###transformar dataframe em corpus
CPmatrix <- VCorpus(DataframeSource(DF))


# Contagem de tokens antes do pr?-processamento
raw_tokens <- sum(sapply(CPmatrix, function(doc) {
  length(unlist(strsplit(content(doc), " ")))
}))
cat("Tokens before preprocessing:", raw_tokens, "\n")


###preprocessamento
CPmatrix <-tm_map(CPmatrix,content_transformer(tolower))
#remove potentially problematic symbols
toSpace <- content_transformer(function(x, pattern) { return (gsub(pattern, " ", x))})
CPmatrix <- tm_map(CPmatrix, toSpace, "_")
CPmatrix <- tm_map(CPmatrix, toSpace, "-")
CPmatrix <- tm_map(CPmatrix, toSpace, "'")
CPmatrix <- tm_map(CPmatrix, toSpace, "'")
CPmatrix <- tm_map(CPmatrix, toSpace, "/")
CPmatrix <- tm_map(CPmatrix, toSpace, "^")
CPmatrix <- tm_map(CPmatrix, toSpace, "~")
CPmatrix <- tm_map(CPmatrix, toSpace, ";")
CPmatrix <- tm_map(CPmatrix, toSpace, "=")
CPmatrix <- tm_map(CPmatrix, toSpace, "?")
CPmatrix <- tm_map(CPmatrix, toSpace, ",")
CPmatrix <- tm_map(CPmatrix, toSpace, "@")
CPmatrix <- tm_map(CPmatrix, toSpace, "`")
CPmatrix <- tm_map(CPmatrix, toSpace, "?")
CPmatrix <- tm_map(CPmatrix, toSpace, "?")


#remove punctuation
CPmatrix <- tm_map(CPmatrix, removePunctuation)

#Strip digits
CPmatrix <- tm_map(CPmatrix, removeNumbers)

#remove stopwords
CPmatrix <- tm_map(CPmatrix, removeWords, stopwords("english"))

#remove stopwords em portugues
CPmatrix <- tm_map(CPmatrix, removeWords, stopwords("portuguese"))

#remove stopwords em espanho
CPmatrix <- tm_map(CPmatrix, removeWords, stopwords("spanish"))

#remove whitespace
CPmatrix <- tm_map(CPmatrix, stripWhitespace)


#checar linha 2
writeLines(as.character(CPmatrix[[130]]))


##content <- data$text

text.processed <- data.frame(text=sapply(CPmatrix, identity),stringsAsFactors=F)
text.processed <- t(text.processed)
write.table(text.processed, 'text.processed.csv', sep = ";")


# create column names in excel
text.processed <- read.csv('text.processed.csv')

###Bigramas e Trigramas

install.packages ("ngram")
library(ngram)

# Manter apenas textos com 2+ palavras
text.processed <- text.processed %>%
  filter(sapply(strsplit(content, " "), length) >= 2)
ng <- ngram(text.processed$content, n=3)
get.phrasetable(ng)[1:50,]

changeWords <- content_transformer(function(x, pattern, sub) {
  pattern <- paste0("\\b", pattern, "\\b")
  return(gsub(pattern, sub, x))
})

#Tranformando as palavras bigramas
CPmatrix <- tm_map(CPmatrix, changeWords, 'gold mining', 'gold_mining')
CPmatrix <- tm_map(CPmatrix, changeWords, 'brazilian amazon', 'brazilian_amazon')
CPmatrix <- tm_map(CPmatrix, changeWords, 'mining activities', 'mining_activities')
CPmatrix <- tm_map(CPmatrix, changeWords, 'small scale', 'small_scale')
CPmatrix <- tm_map(CPmatrix, changeWords, 'amazon brazil', 'amazon_brazil')
CPmatrix <- tm_map(CPmatrix, changeWords, 'hg concentrations', 'hg_concentrations')
CPmatrix <- tm_map(CPmatrix, changeWords, 'scale gold', 'scale_gold')
CPmatrix <- tm_map(CPmatrix, changeWords, 'mu g', 'mu_g')
CPmatrix <- tm_map(CPmatrix, changeWords, 'mining areas', 'mining_areas')
CPmatrix <- tm_map(CPmatrix, changeWords, 'peruvian amazon', 'peruvian_amazon')
CPmatrix <- tm_map(CPmatrix, changeWords, 'amazon region', 'amazon_region')
CPmatrix <- tm_map(CPmatrix, changeWords, 'amazon basin', 'amazon_basin')
CPmatrix <- tm_map(CPmatrix, changeWords, 'land use', 'land_use')
CPmatrix <- tm_map(CPmatrix, changeWords, 'artisanal small', 'artisanal_small')
CPmatrix <- tm_map(CPmatrix, changeWords, 'human health', 'human_health')
CPmatrix <- tm_map(CPmatrix, changeWords, 'eastern amazon', 'eastern_amazon')
CPmatrix <- tm_map(CPmatrix, changeWords, 'river basin', 'river_basin')
CPmatrix <- tm_map(CPmatrix, changeWords, 'protected areas', 'protected_areas')
CPmatrix <- tm_map(CPmatrix, changeWords, 'fish consumption', 'fish_consumption')
CPmatrix <- tm_map(CPmatrix, changeWords, 'mercury hg', 'mercury_hg')
CPmatrix <- tm_map(CPmatrix, changeWords, 'mercury exposure', 'mercury_exposure')
CPmatrix <- tm_map(CPmatrix, changeWords, 'madeira river', 'madeira_river')
CPmatrix <- tm_map(CPmatrix, changeWords, 'environmental impacts', 'environmental_impacts')
CPmatrix <- tm_map(CPmatrix, changeWords, 'mercury concentrations', 'mercury_concentrations')
CPmatrix <- tm_map(CPmatrix, changeWords, 'g g', 'g_g')
CPmatrix <- tm_map(CPmatrix, changeWords, '?g g', '?g_g')
CPmatrix <- tm_map(CPmatrix, changeWords, 'mining activity', 'mining_activity')
CPmatrix <- tm_map(CPmatrix, changeWords, 'total hg', 'total_hg')
CPmatrix <- tm_map(CPmatrix, changeWords, 'total mercury', 'total_mercury')
CPmatrix <- tm_map(CPmatrix, changeWords, 'mercury pollution', 'mercury_pollution')
CPmatrix <- tm_map(CPmatrix, changeWords, 'mining operations', 'mining_operations')
CPmatrix <- tm_map(CPmatrix, changeWords, 'artisanal gold', 'artisanal_gold')
CPmatrix <- tm_map(CPmatrix, changeWords, 'hg levels', 'hg_levels')
CPmatrix <- tm_map(CPmatrix, changeWords, 'madre dios', 'madre_dios')
CPmatrix <- tm_map(CPmatrix, changeWords, 'fish species', 'fish_species')
CPmatrix <- tm_map(CPmatrix, changeWords, 'mercury contamination', 'mercury_contamination')
CPmatrix <- tm_map(CPmatrix, changeWords, 'mercury levels', 'mercury_levels')
CPmatrix <- tm_map(CPmatrix, changeWords, 'organic matter', 'organic_matter')
CPmatrix <- tm_map(CPmatrix, changeWords, 'bauxite mining', 'bauxite_mining')
CPmatrix <- tm_map(CPmatrix, changeWords, 'mining asgm', 'mining_asgm')
CPmatrix <- tm_map(CPmatrix, changeWords, 'indigenous peoples', 'indigenous_peoples')
CPmatrix <- tm_map(CPmatrix, changeWords, 'indigenous lands', 'indigenous_lands')
CPmatrix <- tm_map(CPmatrix, changeWords, 'mining area', 'mining_area')
CPmatrix <- tm_map(CPmatrix, changeWords, 'large scale', 'large_scale')
CPmatrix <- tm_map(CPmatrix, changeWords, 'long term', 'long_term')
CPmatrix <- tm_map(CPmatrix, changeWords, 'illegal mining', 'illegal_mining')
CPmatrix <- tm_map(CPmatrix, changeWords, 'forest cover', 'forest_cover')
CPmatrix <- tm_map(CPmatrix, changeWords, 'forest loss', 'forest_loss')
CPmatrix <- tm_map(CPmatrix, changeWords, 'south america', 'south_america')
CPmatrix <- tm_map(CPmatrix, changeWords, 'mug g', 'mug_g')
CPmatrix <- tm_map(CPmatrix, changeWords, 'water quality', 'water_quality')
CPmatrix <- tm_map(CPmatrix, changeWords, 'tapajos river', 'tapajos_river')
CPmatrix <- tm_map(CPmatrix, changeWords, 'french guiana', 'french_guiana')
CPmatrix <- tm_map(CPmatrix, changeWords, 'land cover', 'land_cover')
CPmatrix <- tm_map(CPmatrix, changeWords, 'hg concentration', 'hg_concentration')
CPmatrix <- tm_map(CPmatrix, changeWords, 'aquatic ecosystems', 'aquatic_ecosystems')
CPmatrix <- tm_map(CPmatrix, changeWords, 'ecuadorian amazon', 'ecuadorian_amazon')
CPmatrix <- tm_map(CPmatrix, changeWords, 'climate change', 'climate_change')
CPmatrix <- tm_map(CPmatrix, changeWords, 'tree species', 'tree_species')
CPmatrix <- tm_map(CPmatrix, changeWords, 'heavy metals', 'heavy_metals')
CPmatrix <- tm_map(CPmatrix, changeWords, 'hair mercury', 'hair_mercury')
CPmatrix <- tm_map(CPmatrix, changeWords, 'amazon river', 'amazon_river')
CPmatrix <- tm_map(CPmatrix, changeWords, 'amazon forest', 'amazon_forest')
CPmatrix <- tm_map(CPmatrix, changeWords, 'socio environmental', 'socio_environmental')
CPmatrix <- tm_map(CPmatrix, changeWords, 'heavy metal', 'heavy_metal')
CPmatrix <- tm_map(CPmatrix, changeWords, 'amazon rainforest', 'amazon_rainforest')
CPmatrix <- tm_map(CPmatrix, changeWords, 'samples collected', 'samples_collected')
CPmatrix <- tm_map(CPmatrix, changeWords, 'hg contamination', 'hg_contamination')
CPmatrix <- tm_map(CPmatrix, changeWords, 'hair samples', 'hair_samples')
CPmatrix <- tm_map(CPmatrix, changeWords, 'present study', 'present_study')
CPmatrix <- tm_map(CPmatrix, changeWords, 'amazon peru', 'amazon_peru')
CPmatrix <- tm_map(CPmatrix, changeWords, 'mining sites', 'mining_sites')
CPmatrix <- tm_map(CPmatrix, changeWords, 'natural regeneration', 'natural_regeneration')
CPmatrix <- tm_map(CPmatrix, changeWords, 'high levels', 'high_levels')
CPmatrix <- tm_map(CPmatrix, changeWords, 'hg exposure', 'hg_exposure')
CPmatrix <- tm_map(CPmatrix, changeWords, 'pan amazon', 'pan_amazon')
CPmatrix <- tm_map(CPmatrix, changeWords, 'degraded areas', 'degraded_areas')
CPmatrix <- tm_map(CPmatrix, changeWords, 'alluvial gold', 'alluvial_gold')
CPmatrix <- tm_map(CPmatrix, changeWords, 'risk assessment', 'risk_assessment')
CPmatrix <- tm_map(CPmatrix, changeWords, 'species richness', 'species_richness')
CPmatrix <- tm_map(CPmatrix, changeWords, 'health risk', 'health_risk')
CPmatrix <- tm_map(CPmatrix, changeWords, 'beta diversity', 'beta_diversity')
CPmatrix <- tm_map(CPmatrix, changeWords, 'environmental impact', 'environmental_impact')
CPmatrix <- tm_map(CPmatrix, changeWords, 'tropical forests', 'tropical_forests')
CPmatrix <- tm_map(CPmatrix, changeWords, 'results show', 'results_show')
CPmatrix <- tm_map(CPmatrix, changeWords, 'ecosystem services', 'ecosystem_services')
CPmatrix <- tm_map(CPmatrix, changeWords, 'dry season', 'dry_season')
CPmatrix <- tm_map(CPmatrix, changeWords, 'scale mining', 'scale_mining')
CPmatrix <- tm_map(CPmatrix, changeWords, 'case study', 'case_study')
CPmatrix <- tm_map(CPmatrix, changeWords, 'study aimed', 'study_aimed')
CPmatrix <- tm_map(CPmatrix, changeWords, 't hg', 't_hg')
CPmatrix <- tm_map(CPmatrix, changeWords, 'illegal gold', 'illegal_gold')
CPmatrix <- tm_map(CPmatrix, changeWords, 'environmental degradation', 'environmental_degradation')
CPmatrix <- tm_map(CPmatrix, changeWords, 'toxic elements', 'toxic_elements')
CPmatrix <- tm_map(CPmatrix, changeWords, 'remote sensing', 'remote_sensing')
CPmatrix <- tm_map(CPmatrix, changeWords, 'soil quality', 'soil_quality')
CPmatrix <- tm_map(CPmatrix, changeWords, 'health risks', 'health_risks')
CPmatrix <- tm_map(CPmatrix, changeWords, 'gold extraction', 'gold_extraction')
CPmatrix <- tm_map(CPmatrix, changeWords, 'impacted areas', 'impacted_areas')
CPmatrix <- tm_map(CPmatrix, changeWords, 'mining amazon', 'mining_amazon')
CPmatrix <- tm_map(CPmatrix, changeWords, 'brazil s', 'brazil_s')
CPmatrix <- tm_map(CPmatrix, changeWords, 'g l', 'g_l')
CPmatrix <- tm_map(CPmatrix, changeWords, 'mining deforestation', 'mining_deforestation')
CPmatrix <- tm_map(CPmatrix, changeWords, 'results showed', 'results_showed')
CPmatrix <- tm_map(CPmatrix, changeWords, 'brazil mining', 'brazil_mining')
CPmatrix <- tm_map(CPmatrix, changeWords, 'basin brazil', 'basin_brazil')
CPmatrix <- tm_map(CPmatrix, changeWords, 'mining peruvian', 'mining_peruvian')
CPmatrix <- tm_map(CPmatrix, changeWords, 'r p', 'r_p')
CPmatrix <- tm_map(CPmatrix, changeWords, 'results suggest', 'results_suggest')
CPmatrix <- tm_map(CPmatrix, changeWords, 'mercury concentration', 'mercury_concentration')
CPmatrix <- tm_map(CPmatrix, changeWords, 'national forest', 'national_forest')
CPmatrix <- tm_map(CPmatrix, changeWords, 'high hg', 'high_hg')
CPmatrix <- tm_map(CPmatrix, changeWords, 'natural resources', 'natural_resources')
CPmatrix <- tm_map(CPmatrix, changeWords, 'artisanal mining', 'artisanal_mining')
CPmatrix <- tm_map(CPmatrix, changeWords, 'urban areas', 'urban_areas')
CPmatrix <- tm_map(CPmatrix, changeWords, 'significantly higher', 'significantly_higher')
CPmatrix <- tm_map(CPmatrix, changeWords, 'objective study', 'objective_study')
CPmatrix <- tm_map(CPmatrix, changeWords, 'statistically significant', 'statistically_significant')
CPmatrix <- tm_map(CPmatrix, changeWords, 'social environmental', 'social_environmental')
CPmatrix <- tm_map(CPmatrix, changeWords, 'xingu river', 'xingu_river')
CPmatrix <- tm_map(CPmatrix, changeWords, 'human hair', 'human_hair')
CPmatrix <- tm_map(CPmatrix, changeWords, 'indigenous people', 'indigenous_people')
CPmatrix <- tm_map(CPmatrix, changeWords, 'gold mine', 'gold_mine')
CPmatrix <- tm_map(CPmatrix, changeWords, 'western amazon', 'western_amazon')
CPmatrix <- tm_map(CPmatrix, changeWords, 'levels mercury', 'levels_mercury')
CPmatrix <- tm_map(CPmatrix, changeWords, 'alta floresta', 'alta_floresta')
CPmatrix <- tm_map(CPmatrix, changeWords, 'potentially toxic', 'potentially_toxic')
CPmatrix <- tm_map(CPmatrix, changeWords, 'iron ore', 'iron_ore')
CPmatrix <- tm_map(CPmatrix, changeWords, 'significant differences', 'significant_differences')
CPmatrix <- tm_map(CPmatrix, changeWords, 'areas amazon', 'areas_amazon')
CPmatrix <- tm_map(CPmatrix, changeWords, 'plant growth', 'plant_growth')
CPmatrix <- tm_map(CPmatrix, changeWords, 'functional diversity', 'functional_diversity')
CPmatrix <- tm_map(CPmatrix, changeWords, 'indigenous territories', 'indigenous_territories')
CPmatrix <- tm_map(CPmatrix, changeWords, 'ng g', 'ng_g')
CPmatrix <- tm_map(CPmatrix, changeWords, 'human activities', 'human_activities')
CPmatrix <- tm_map(CPmatrix, changeWords, 'gold rush', 'gold_rush')
CPmatrix <- tm_map(CPmatrix, changeWords, 'legal amazon', 'legal_amazon')
CPmatrix <- tm_map(CPmatrix, changeWords, 'trace elements', 'trace_elements')
CPmatrix <- tm_map(CPmatrix, changeWords, 'mg kg', 'mg_kg')
CPmatrix <- tm_map(CPmatrix, changeWords, 'high water', 'high_water')
CPmatrix <- tm_map(CPmatrix, changeWords, 'amazonia brazil', 'amazonia_brazil')
CPmatrix <- tm_map(CPmatrix, changeWords, 'hair hg', 'hair_hg')
CPmatrix <- tm_map(CPmatrix, changeWords, 'areas degraded', 'areas_degraded')
CPmatrix <- tm_map(CPmatrix, changeWords, 'deforestation mining', 'deforestation_mining')
CPmatrix <- tm_map(CPmatrix, changeWords, 'aquatic systems', 'aquatic_systems')
CPmatrix <- tm_map(CPmatrix, changeWords, 'brazil mercury', 'brazil_mercury')
CPmatrix <- tm_map(CPmatrix, changeWords, 'ng l', 'ng_l')
CPmatrix <- tm_map(CPmatrix, changeWords, 'land uses', 'land_uses')
CPmatrix <- tm_map(CPmatrix, changeWords, 'high mercury', 'high_mercury')
CPmatrix <- tm_map(CPmatrix, changeWords, 'dios peru', 'dios_peru')
CPmatrix <- tm_map(CPmatrix, changeWords, 'trace element', 'trace_element')
CPmatrix <- tm_map(CPmatrix, changeWords, 'public health', 'public_health')
CPmatrix <- tm_map(CPmatrix, changeWords, 'environmental conditions', 'environmental_conditions')
CPmatrix <- tm_map(CPmatrix, changeWords, 'sp n', 'sp_n')
CPmatrix <- tm_map(CPmatrix, changeWords, 'gold miners', 'gold_miners')
CPmatrix <- tm_map(CPmatrix, changeWords, 'soil samples', 'soil_samples')
CPmatrix <- tm_map(CPmatrix, changeWords, 'study evaluate', 'study_evaluate')
CPmatrix <- tm_map(CPmatrix, changeWords, 'asgm affected', 'asgm_affected')
CPmatrix <- tm_map(CPmatrix, changeWords, 'water sediment', 'water_sediment')
CPmatrix <- tm_map(CPmatrix, changeWords, 'impact mining', 'impact_mining')
CPmatrix <- tm_map(CPmatrix, changeWords, 'deforestation forest', 'deforestation_forest')
CPmatrix <- tm_map(CPmatrix, changeWords, 'water bodies', 'water_bodies')
CPmatrix <- tm_map(CPmatrix, changeWords, 'suspended matter', 'suspended_matter')
CPmatrix <- tm_map(CPmatrix, changeWords, 'fish hg', 'fish_hg')
CPmatrix <- tm_map(CPmatrix, changeWords, 'cross sectional', 'cross_sectional')
CPmatrix <- tm_map(CPmatrix, changeWords, 'degraded soil', 'degraded_soil')
CPmatrix <- tm_map(CPmatrix, changeWords, 'elsevier science', 'elsevier_science')
CPmatrix <- tm_map(CPmatrix, changeWords, 'g kg', 'g_kg')
CPmatrix <- tm_map(CPmatrix, changeWords, 'colombian amazon', 'colombian_amazon')
CPmatrix <- tm_map(CPmatrix, changeWords, 'environmental quality', 'environmental_quality')
CPmatrix <- tm_map(CPmatrix, changeWords, 'impacts mining', 'impacts_mining')
CPmatrix <- tm_map(CPmatrix, changeWords, 'hg g', 'hg_g')
CPmatrix <- tm_map(CPmatrix, changeWords, 'environmental protection', 'environmental_protection')
CPmatrix <- tm_map(CPmatrix, changeWords, 'mining impacts', 'mining_impacts')
CPmatrix <- tm_map(CPmatrix, changeWords, 'hg emissions', 'hg_emissions')
CPmatrix <- tm_map(CPmatrix, changeWords, 'region brazil', 'region_brazil')
CPmatrix <- tm_map(CPmatrix, changeWords, 'per capita', 'per_capita')
CPmatrix <- tm_map(CPmatrix, changeWords, 'amazonian indigenous', 'amazonian_indigenous')
CPmatrix <- tm_map(CPmatrix, changeWords, 'reference values', 'reference_values')
CPmatrix <- tm_map(CPmatrix, changeWords, 'mining waste', 'mining_waste')
CPmatrix <- tm_map(CPmatrix, changeWords, 'anthropogenic activities', 'anthropogenic_activities')
CPmatrix <- tm_map(CPmatrix, changeWords, 'risk human', 'risk_human')
CPmatrix <- tm_map(CPmatrix, changeWords, 'mining brazil', 'mining_brazil')
CPmatrix <- tm_map(CPmatrix, changeWords, 'hg accumulation', 'hg_accumulation')
CPmatrix <- tm_map(CPmatrix, changeWords, 'mineral extraction', 'mineral_extraction')
CPmatrix <- tm_map(CPmatrix, changeWords, 'indigenous communities', 'indigenous_communities')
CPmatrix <- tm_map(CPmatrix, changeWords, 'health organization', 'health_organization')
CPmatrix <- tm_map(CPmatrix, changeWords, 'world health', 'world_health')
CPmatrix <- tm_map(CPmatrix, changeWords, 'mining projects', 'mining_projects')
CPmatrix <- tm_map(CPmatrix, changeWords, 'environmental threats', 'environmental_threats')
CPmatrix <- tm_map(CPmatrix, changeWords, 'mining eastern', 'mining_eastern')


#Tranformando as palavras Trigramas
CPmatrix <- tm_map(CPmatrix, changeWords, 'small scale gold', 'small_scale_gold')
CPmatrix <- tm_map(CPmatrix, changeWords, 'scale gold mining', 'scale_gold_mining')
CPmatrix <- tm_map(CPmatrix, changeWords, 'artisanal small scale', 'artisanal_small_scale')
CPmatrix <- tm_map(CPmatrix, changeWords, 'mu g g', 'mu_g_g')
CPmatrix <- tm_map(CPmatrix, changeWords, 'gold mining activities', 'gold_mining_activities')
CPmatrix <- tm_map(CPmatrix, changeWords, 'gold mining asgm', 'gold_mining_asgm')
CPmatrix <- tm_map(CPmatrix, changeWords, 'artisanal gold mining', 'artisanal_gold_mining')
CPmatrix <- tm_map(CPmatrix, changeWords, 'brazilian amazon brazil', 'brazilian_amazon_brazil')
CPmatrix <- tm_map(CPmatrix, changeWords, 'eastern amazon brazil', 'eastern_amazon_brazil')
CPmatrix <- tm_map(CPmatrix, changeWords, 'peruvian amazon peru', 'peruvian_amazon_peru')
CPmatrix <- tm_map(CPmatrix, changeWords, 'mu g l', 'mu_g_l')
CPmatrix <- tm_map(CPmatrix, changeWords, 'gold mining areas', 'gold_mining_areas')
CPmatrix <- tm_map(CPmatrix, changeWords, 'gold mining peruvian', 'gold_mining_peruvian')
CPmatrix <- tm_map(CPmatrix, changeWords, 'mining peruvian amazon', 'mining_peruvian_amazon')
CPmatrix <- tm_map(CPmatrix, changeWords, 'alluvial gold mining', 'alluvial_gold_mining')
CPmatrix <- tm_map(CPmatrix, changeWords, 'potentially toxic elements', 'potentially_toxic_elements')
CPmatrix <- tm_map(CPmatrix, changeWords, 'illegal gold mining', 'illegal_gold_mining')
CPmatrix <- tm_map(CPmatrix, changeWords, 'small scale mining', 'small_scale_mining')
CPmatrix <- tm_map(CPmatrix, changeWords, 'human health risks', 'human_health_risks')
CPmatrix <- tm_map(CPmatrix, changeWords, 'madre dios peru', 'madre_dios_peru')
CPmatrix <- tm_map(CPmatrix, changeWords, 'madeira river basin', 'madeira_river_basin')
CPmatrix <- tm_map(CPmatrix, changeWords, 'tapajos river basin', 'tapajos_river_basin')
CPmatrix <- tm_map(CPmatrix, changeWords, 'amazon brazil brazil', 'amazon_brazil_brazil')
CPmatrix <- tm_map(CPmatrix, changeWords, 'world health organization', 'world_health_organization')
CPmatrix <- tm_map(CPmatrix, changeWords, 'mu g kg', 'mu_g_kg')
CPmatrix <- tm_map(CPmatrix, changeWords, 'human health risk', 'human_health_risk')
CPmatrix <- tm_map(CPmatrix, changeWords, 'gold mining activity', 'gold_mining_activity')
CPmatrix <- tm_map(CPmatrix, changeWords, 'impacted gold mining', 'impacted_gold_mining')
CPmatrix <- tm_map(CPmatrix, changeWords, 'gold mining area', 'gold_mining_area')
CPmatrix <- tm_map(CPmatrix, changeWords, 'southeastern peruvian amazon', 'southeastern_peruvian_amazon')
CPmatrix <- tm_map(CPmatrix, changeWords, 'amazon basin brazil', 'amazon_basin_brazil')
CPmatrix <- tm_map(CPmatrix, changeWords, 'mercury exposure', 'mercury_exposure')
CPmatrix <- tm_map(CPmatrix, changeWords, 'risk human health', 'risk_human_health')
CPmatrix <- tm_map(CPmatrix, changeWords, 'mining eastern amazon', 'mining_eastern_amazon')
CPmatrix <- tm_map(CPmatrix, changeWords, 'gold mining amazon', 'gold_mining_amazon')
CPmatrix <- tm_map(CPmatrix, changeWords, 'cross sectional study', 'cross_sectional_study')
CPmatrix <- tm_map(CPmatrix, changeWords, 'total hg concentrations', 'total_hg_concentrations')
CPmatrix <- tm_map(CPmatrix, changeWords, 'land use change', 'land_use_change')
CPmatrix <- tm_map(CPmatrix, changeWords, 'basin brazilian amazon', 'basin_brazilian_amazon')
CPmatrix <- tm_map(CPmatrix, changeWords, 'deforestation forest degradation', 'deforestation_forest_degradation')
CPmatrix <- tm_map(CPmatrix, changeWords, 'land use land', 'land_use_land')
CPmatrix <- tm_map(CPmatrix, changeWords, 'peru artisanal small', 'peru_artisanal_small')
CPmatrix <- tm_map(CPmatrix, changeWords, 'use land cover', 'use_land_cover')
CPmatrix <- tm_map(CPmatrix, changeWords, 'gold mining operations', 'gold_mining_operations')
CPmatrix <- tm_map(CPmatrix, changeWords, 'reduced impact logging', 'reduced_impact_logging')
CPmatrix <- tm_map(CPmatrix, changeWords, 'social environmental impacts', 'social_environmental_impacts')



###Remover as stopwords personalizadas
remove_whole_words <- content_transformer(function(text, words) {
  pattern <- paste0("\\b(", paste(words, collapse = "|"), ")\\b")
  gsub(pattern, "", text)
})
#stopwords
myStopwords <- c(
  'elsevier',  'abstract', "ltda", 'background', 
  'objective', 'studi', 'document', 'report', 'survey', 
  'follow', 'reveal', 'access', 'articl', 'main', 'show', 
  'conduct', 'paper', 'able', 'achieve', 'across', 'additionally',
  'aim', 'although',  'among', 'another', 'apparently', 'along', 'also', 
  'ask', 'attempt', 'aware',  'away', 'based', 'besides', 'better', 'bit', 
  'can', 'come', 'completely', 'conclusion', 'consequently', 'currently', 
  'despite', 'draw',  'early', 'either', 'enough', 'entire', 
  'even', 'ever', 'etc', 'essentially', 'especially', 'far', 
  'first', 'firstly', 'found', 'furthermore', 'finally', 'generally', 
  'get', 'given', 'got', 'greatly', 'hence', 'herein', 'highly', 'however',
  'iii', 'increasingly', 'just', 'lack',  'last', 'lastly', "totally", 
  "very", "just", "still", "probably", "actually", "immediately", "surely",
  'elsevier',  'abstract', 'background', 'objective', 'studi', 
  'document', 'report', 'survey', 'follow', 'reveal', 'access', 'articl', 
  'main', 'show', 'conduct', 'paper', 'able', 'achieve', 'across',
  'additionally', 'aim', 'although',  'among', 'another', 'apparently', 
  'along', 'also', 'ask', 'attempt', 'aware',  'away', 'based', 'besides',
  'better', 'bit', 'can', 'come', 'completely', 'conclusion', 'consequently', 'currently', 
  'despite', 'draw',  'early', 'either', 'enough', 'entire', 'even', 'ever', 'etc', 'essentially', 'especially', 
  'far', 'first', 'firstly', 'found', 'furthermore', 'finally', 'generally', 'get', 'given', 'got', 'greatly',
  'hence', 'herein', 'highly', 'however', 'iii', 'increasingly', 'just', 'lack',  'last', 'lastly', "totally", "very",
  "just", "still", "probably", "actually", "immediately", "surely")


CPmatrix <- tm_map(CPmatrix, remove_whole_words, myStopwords)
CPmatrix <- tm_map(CPmatrix, stripWhitespace)


CPmatrix <- tm_map(CPmatrix, remove_whole_words, myNumbers)
CPmatrix <- tm_map(CPmatrix, stripWhitespace)

##palavras ? sua raiz
CPmatrix <- tm_map(CPmatrix,stemDocument)


##Contagem de Tokens ap?s o pre-processamento
processed_tokens <- sum(sapply(CPmatrix, function(doc) {
  length(unlist(strsplit(content(doc), " ")))
}))
cat("Tokens after preprocessing:", processed_tokens, "\n")


##Salvar para abir no fututo
saveRDS(CPmatrix, 'CPmatrix.rds')

###Comando para abrir a modelagem sem precisar refazer tudo novamente

CPmatrix <- readRDS('CPmatrix.rds')

###Criando DTM
DTMmatrix <- DocumentTermMatrix(CPmatrix)
dim(DTMmatrix)

#filtrar palavras com baixa e alta frequencias

table(col_sums(DTMmatrix))
which(col_sums(DTMmatrix)==617)


DTMmatrix <- DTMmatrix[,col_sums(DTMmatrix)>10]
DTMmatrix <- DTMmatrix[,col_sums(DTMmatrix)<617]

#checar
col_sums(DTMmatrix)[order(names((col_sums(DTMmatrix))))]


# Limiares a testar- pra verificar se esse thresholds ? recomendado
rare_thresholds <- c(1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17)
freq_thresholds <- c(617,581,428,403,387)

# Criar lista para armazenar resultados
results <- data.frame(rare=integer(), freq=integer(), terms=integer(), tokens=integer())

for(r in rare_thresholds){
  for(f in freq_thresholds){
    DTM_test <- DTMmatrix[, col_sums(DTMmatrix) > r]
    DTM_test <- DTM_test[, col_sums(DTM_test) < f]
    
    n_terms <- ncol(DTM_test)
    n_tokens <- sum(DTM_test)
    
    results <- rbind(results, data.frame(rare=r, freq=f, terms=n_terms, tokens=n_tokens))
  }
}

print(results)
write.table(results, "analise de sensibilidade dos thresholds_12.csv", sep = ";")


# Remover documentos vazios
rowTotals <- apply(DTMmatrix, 1, sum)
DTMmatrix <- DTMmatrix[rowTotals > 0, ]


# Total de tokens restantes no DTM
tokens_after_DTM <- sum(DTMmatrix)
cat("Tokens after DTM frequency filtering:", tokens_after_DTM, "\n")


##Salvar para abir no fututo
saveRDS(DTMmatrix, 'DTMmatrix.rds')

###Comando para abrir a modelagem sem precisar refazer tudo novamente

DTMmatrix <- readRDS('DTMmatrix.rds')



################ Find optimal number of topics
library("ldatuning")
dtm <- DTMmatrix
result <- FindTopicsNumber(
  dtm,
  topics = seq(from = 2, to = 30, by = 1),
  #metrics = c("Griffiths2004", "CaoJuan2009", "Arun2010", "Deveaud2014"),
  metrics = "Deveaud2014",
  method = "Gibbs", control=list(seed=77),
  mc.cores = 4L,
  verbose = TRUE
)


FindTopicsNumber_plot(result)



write.table(result, "topic_coherence_deveaud2014.csv", sep = ";")



#Grafico melhor para o topic number

library(ggplot2)

df <- result  # seu data.frame com topics e Deveaud2014

bestK <- df$topics[which.max(df$Deveaud2014)]

ggplot(df, aes(x = topics, y = Deveaud2014)) +
  geom_line(size = 1, color = "black") +
  geom_point(size = 2, color = "black") +
  geom_vline(xintercept = bestK, linetype = "dashed") +
  annotate("text",
           x = bestK,
           y = max(df$Deveaud2014),
           label = paste("Optimal K =", bestK),
           vjust = -1,
           size = 5) +
  scale_x_continuous(breaks = seq(min(df$topics), max(df$topics), by = 2)) +
  labs(x = "Number of topics",
       y = "Deveaud2014 metric") +
  theme_classic(base_size = 16)



##############################
# 1. PARAMETERS FOR GIBBS SAMPLING
##############################

burnin <- 10000
iter <- 5000
seed_list <- c(2003, 5, 63, 100001, 765,
               17, 42, 87, 314, 512,
               777, 909, 1234, 2025, 3033,
               4044, 5500, 6789, 8888, 9999)
nstart = length(seed_list)
best <- TRUE
keep <- 100





#TESTE DE ESTABILIDADE DOS ToPICOS

# 3. FIT MULTIPLE LDA MODELS FOR STABILITY


lda_list <- list()

for (s in seed_list) {
  lda_list[[as.character(s)]] <- LDA(
    DTMmatrix, 10, method = "Gibbs",
    control = list(
      seed = s,
      burnin = burnin,
      iter = iter
    )
  )
}



# 4. EXTRACT TOP TERMS


terms_list <- lapply(lda_list, function(m) terms(m, 100))

install.packages("clue")
library(clue)  # solve_LSAP (Hungarian algorithm)

# Fun??o Jaccard
jaccard <- function(a, b) {
  length(intersect(a, b)) / length(union(a, b))
}

seeds <- names(terms_list)
K <- ncol(terms_list[[1]])

# Matriz final de estabilidade entre modelos
stability_matrix <- matrix(NA, nrow = length(seeds), ncol = length(seeds))
rownames(stability_matrix) <- seeds
colnames(stability_matrix) <- seeds

for (i in seq_along(seeds)) {
  for (j in seq_along(seeds)) {
    
    if (i == j) {
      stability_matrix[i, j] <- 1
    } else {
      
      # 1. Construir matriz de similaridade K ? K
      sim_mat <- matrix(0, nrow = K, ncol = K)
      
      for (a in 1:K) {
        for (b in 1:K) {
          terms_i <- terms_list[[i]][ , a]
          terms_j <- terms_list[[j]][ , b]
          sim_mat[a, b] <- jaccard(terms_i, terms_j)
        }
      }
      
      # 2. Hungarian algorithm para alinhar os t?picos
      assignment <- solve_LSAP(sim_mat, maximum = TRUE)
      
      # 3. Extrair as similaridades alinhadas
      aligned_sims <- sim_mat[cbind(1:K, assignment)]
      
      # 4. m?dia dos t?picos alinhados
      stability_matrix[i, j] <- mean(aligned_sims)
    }
  }
}

write.table(stability_matrix, "estabilidade_topicos_ALINHADO_model10.csv", sep = ";")


# Remove a diagonal (valores = 1)
off_diag <- stability_matrix[lower.tri(stability_matrix) | upper.tri(stability_matrix)]

# Media geral
mean_stability <- mean(off_diag)
mean_stability


# 2. FINAL LDA MODEL (K)

ldaOut12 <- LDA(
  DTMmatrix, 12, method = "Gibbs",
  control = list(
    seed = seed_list,
    nstart = nstart,
    best = best,
    burnin = burnin,
    iter = iter,
    keep = keep
  )
)

###exibir e wxportar termos

ldaOut.terms <- as.matrix(terms(ldaOut12,30))
write.table(ldaOut.terms, "model12.csv", sep = ";")


###slavar o modelo para abrir depois sem precisar rodar tudo anteriormente
saveRDS(ldaOut12, 'ldaOut12.rds')

##salavndo outra planilha artigos x topic
M12 <-modeltools::posterior(ldaOut12)$topics # article x topic
write.table(M12, "Articles_m12.csv" , sep = ";")

###Comando para abrir a modelagem sem precisar refazer tudo novamente

ldaOut12 <- readRDS('ldaOut12.rds')



#Exportar as probabilidades das palvras
library(tidyverse)
library(ggplot2)

#---------------------------------------------
# 1. Extrair matriz beta (probabilidades)
#---------------------------------------------
beta <- as.matrix(posterior(ldaOut12)$terms)

#Exportar a matriz beta completa
# Exportar como CSV
write.table(
  beta,
  "Beta_terms_probabilities.csv",
  sep = ";",
  row.names = TRUE,
  col.names = NA,
  quote = FALSE
)

#---------------------------------------------
# 2. Extrair top-10 palavras para cada topico
#---------------------------------------------
top10_words <- lapply(1:12, function(k){
  probs <- beta[k, ]
  ord <- order(probs, decreasing = TRUE)[1:10]
  data.frame(
    topic = factor(k),
    word = names(probs)[ord],
    prob = probs[ord]
  )
})

top10_df <- do.call(rbind, top10_words)

# Ordenar palavras dentro de cada t?pico
top10_df <- top10_df %>%
  group_by(topic) %>%
  mutate(word = reorder(word, prob)) %>%
  ungroup()

#---------------------------------------------
# 3. Criar a figura facetada
#---------------------------------------------
ggplot(top10_df, aes(x = word, y = prob)) +
  geom_col(fill = "gray20") +                 # barras em preto
  coord_flip() +                              # palavras na vertical
  facet_wrap(~ topic, scales = "free_y") +    # um painel por t?pico
  theme_bw(base_size = 12) +
  labs(
    x = "Terms",
    y = "Probability",
    title = "Top-10 Terms per Topic"
  ) +
  theme(
    strip.background = element_rect(fill = "white"),
    strip.text = element_text(face = "bold"),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    axis.text.y = element_text(size = 8)
  )



###representative articles, and the percentage of documents where it is dominant.

gamma <- read.csv2("Articles_m12.csv", header = TRUE)

# Converter todas as colunas exceto a primeira (X) para num?rico
gamma[, -1] <- apply(gamma[, -1], 2, function(x) as.numeric(gsub(",", ".", x)))

str(gamma)

representative_docs <- lapply(1:12, function(k){
  ord <- order(gamma[, k+1], decreasing = TRUE)[1:5]  # k+1 por causa da coluna X
  
  data.frame(
    topic = k,
    doc_id = gamma$X[ord],       # usa o ID do artigo
    gamma_value = round(gamma[ord, k+1], 4)
  )
})

representative_docs <- do.call(rbind, representative_docs)
representative_docs




# juntar todos os topicos em uma unica tabela
representative_docs_df <- do.call(rbind, representative_docs)

representative_docs_df


# identificar o topico dominante de cada artigo
dominant_topic <- apply(gamma[, -1], 1, which.max)

# calcular % de dominancia por topico
topic_dominance <- table(factor(dominant_topic, levels = 1:12))
topic_dominance <- 100 * topic_dominance / nrow(gamma)

topic_dominance

library(dplyr)

topic_summary <- data.frame(
  topic = 1:12,
  dominance_percent = round(as.numeric(topic_dominance), 2)
)

topic_summary

# Analises exploratorias

#percentage of documents where topics is dominant
# Numero de artigos representativos por topico (ex: 3)
n_rep <- 3

# Seleciona os artigos com maior probabilidade em cada t?pico
rep_articles <- lapply(1:ncol(M12), function(t) {
  idx <- order(M12[, t], decreasing = TRUE)[1:n_rep]
  rownames(M12)[idx]
})

names(rep_articles) <- paste0("Topic_", 1:ncol(M12))

# Transformar em data frame para exportar
rep_df <- data.frame(
  Topic = names(rep_articles),
  Representative_Articles = sapply(rep_articles, paste, collapse = "; ")
)

# Exporta para CSV
write.table(rep_df, "Representative_Articles.csv", sep = ";", row.names = FALSE)




#Distribuicaoo dos Topicos por Documento 


library(dplyr)
library(ggplot2)
library(tidytext)

set.seed(123) # para reprodutibilidade

# extrair gamma
gamma <- tidy(ldaOut12, matrix = "gamma")

# identificar tópico dominante
doc_topic <- gamma %>%
  group_by(document) %>%
  slice_max(order_by = gamma, n = 1, with_ties = FALSE) %>%
  ungroup()

# calcular n e % originais
topic_pct <- doc_topic %>%
  count(topic) %>%
  mutate(percent = n / sum(n) * 100)

# Bootstrapping para IC 95%
B <- 1000
boot_pct <- replicate(B, {
  sample_docs <- doc_topic[sample(nrow(doc_topic), replace = TRUE), ]
  pct <- sample_docs %>% count(topic) %>% mutate(percent = n / sum(n) * 100)
  pct$percent
}, simplify = "matrix")

# Calcular IC 95% para cada tópico
ic <- apply(boot_pct, 1, function(x) quantile(x, c(0.025, 0.975), na.rm = TRUE))
topic_pct$IC_lower <- ic[1, ]
topic_pct$IC_upper <- ic[2, ]

# ordenar do maior para o menor
topic_pct <- topic_pct %>% arrange(desc(percent))

# gráfico horizontal com barras e IC
ggplot(topic_pct, aes(x = percent, y = reorder(paste("Topic", topic), percent),
                      fill = percent)) +
  geom_col(color = "black", width = 0.7) +
  geom_errorbar(aes(xmin = IC_lower, xmax = IC_upper), width = 0.3, color = "black") +
  geom_text(aes(label = sprintf("%d (%.1f%%)", n, percent)), 
            hjust = -0.1, size = 4) +
  scale_fill_viridis_c() +
  labs(
    title = "Percentage of documents where each topic is dominant (with 95% CI)",
    x = "Percentage (%)",
    y = NULL
  ) +
  theme_classic(base_size = 14) +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold")
  ) +
  coord_cartesian(xlim = c(0, max(topic_pct$IC_upper)*1.15))



# NMDS (semantic similarity)
install.packages("vegan")
library(ggplot2)
library(vegan)

# 1. Matriz de probabilidades palavra ? t?pico (?? matrix)
beta_matrix <- posterior(ldaOut12)$terms   # topics ? words

# 2. Aplicar transforma??o Hellinger (semantics-safe)
beta_hellinger <- decostand(beta_matrix, method = "hellinger")

# 3. Calcular dist?ncia Euclidiana entre t?picos
# (equivalente ? dist?ncia de Hellinger ap?s transforma??o)
dist_semantic <- dist(beta_hellinger, method = "euclidean")

# 4. Rodar NMDS com metaMDS (2 dimens?es)
nmds <- metaMDS(dist_semantic, k = 2, trymax = 200)

# Mostrar stress para a legenda da figura
nmds$stress

# 5. Calcular tamanho dos t?picos: n?mero de documentos onde cada t?pico domina
M12 <- posterior(ldaOut12)$topics
dominant_topics <- apply(M12, 1, which.max)
topic_sizes <- as.numeric(table(dominant_topics))

# 6. Preparar dados para plot
nmds_points <- as.data.frame(nmds$points)
nmds_points$topic <- as.character(1:nrow(nmds_points))
nmds_points$size <- topic_sizes
nmds_points$size[is.na(nmds_points$size)] <- 0


# 6. Criar coluna de categoria
nmds_points$category <- factor(
  ifelse(nmds_points$topic %in% c(4,5,11), "Land Use",
         ifelse(nmds_points$topic %in% c(7,10,12), "Social-Ecological Systems",
                ifelse(nmds_points$topic %in% c(8), "Monitoring & Assessment",
                       ifelse(nmds_points$topic %in% c(1,2,6,9), "Pollution & Toxicology",
                              ifelse(nmds_points$topic %in% c(3), "Biodiversity & Ecosystem Health",
                                     "Outros T?picos"))))))

# 7. Criar o gr?fico NMDS
ggplot(nmds_points, aes(x = MDS1, y = MDS2, size = size, label = topic, fill = category)) +
  geom_point(shape = 21, color = "black", alpha = 0.7) +
  geom_text(size = 5, color = "black", fontface = "bold", show.legend = FALSE) +
  scale_size(range = c(10, 30), name = "No. of Articles") +
  scale_fill_manual(values = c(
    "Land Use" = "blue",
    "Social-Ecological Systems" = "green",
    "Monitoring & Assessment" = "purple",
    "Pollution & Toxicology" = "orange",
    "Biodiversity & Ecosystem Health" = "red",
    "Outros T?picos" = "gray"
  )) +
  theme_minimal() +
  scale_x_continuous(limits = c(-0.7, 0.6)) +
  scale_y_continuous(limits = c(-0.7, 0.6)) +
  labs(title = paste0("NMDS of LDA Topics Based on Word Distribution Similarity (Stress = ", round(nmds$stress, 3), ")"),
       x = "NMDS 1",
       y = "NMDS 2") +
  theme(
    plot.title = element_text(hjust = 0.5),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    axis.line.x = element_line(size = 0.5, color = "black"),
    axis.line.y = element_line(size = 0.5, color = "black"),
    axis.line.y.right = element_blank(),
    axis.line.x.top = element_blank(),
    axis.ticks = element_line(size = 0.5),
    axis.ticks.length = unit(3, "pt"),
    axis.text = element_text(size = 10),
    axis.title = element_text(size = 12),
    legend.key = element_blank()
  ) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray") +
  geom_vline(xintercept = 0, linetype = "dashed", color = "gray")


# Calcular correlacao entre os topicos (Research gaps)

M12 <- read.csv("M12.csv", sep=';')
M12 <- M12[,-1]

article.dist <-dist(as.data.frame(t(M12)), method="euclidean", diag=FALSE, upper=FALSE)
attr(article.dist, "Labels") 

#####. GAPS

library('ggcorrplot')

scale.zero.one<-function(x){x<-x-min(x, na.rm=TRUE); x<-x*100; x<-x/max(x, na.rm=TRUE); return(x)}
gap.width<-scale.zero.one(article.dist)
ggcorrplot(as.matrix(gap.width), hc.order = TRUE, type = "lower", lab = TRUE, lab_size = 3.5, method = "square", colors = c("white", "yellow", "red"))+
  theme(axis.text.x = element_text(size = 9), axis.text.y = element_text(size = 9))+
  scale_fill_gradientn(colors = c("#1E40AF" ,"#FFFFFF", "#EA580C"), values = c(0, 0.5, 1),
                       guide = guide_colorbar(breaks = c(0, 0.5, 1)))




# Change over time


library(tidyr)
library(dplyr)
library(ggplot2)

# Reshape the data from wide to long (if not already done)
M3_long <- M3 %>% 
  pivot_longer(cols = `1`:`12`, names_to = "Topic", values_to = "Prevalence") %>% 
  mutate(Year = as.numeric(year))

# Aggregate by Year and Topic
M3_summary <- M3_long %>% 
  group_by(year, Topic) %>% 
  summarise(MeanPrevalence = mean(Prevalence, na.rm = TRUE)) %>% 
  ungroup()

# Create a facetted line plot with one panel per topic
ggplot(M3_summary, aes(x = year, y = MeanPrevalence)) +
  geom_point(size = 1, colour = "steelblue") +
  geom_line(colour = "steelblue", size = 0.5) +
  geom_smooth(method = "loess", se = TRUE,
              colour = "red", linetype = "solid", size = 0.5,alpha = 0.3) +
  facet_wrap(~ Topic, scales = "free_y", 
             labeller = labeller(Topic = function(x) paste(topic_names))) +
  labs(x = "Publication Year", 
       y = "Mean Topic Prevalence",
       title = "Topic Prevalence Over Time") +
  scale_x_continuous(limits = c(1995, 2025), breaks = seq(1995, 2025, by = 10)) +
  theme_minimal() +
  theme(strip.text = element_text(size = 10))







