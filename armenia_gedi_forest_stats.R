## Статистика надземной биомассы леса по GEDI L4A (rgee)
## Район: окрестности Дилижана (замените ROI на свой при необходимости)

library(rgee)
library(sf)
library(dplyr)
library(ggplot2)



wc <- ee$ImageCollection("ESA/WorldCover/v200")$first()

Map$addLayer(wc$select("Map"), name = "ESA WorldCover")


armenia <- ee$FeatureCollection("FAO/GAUL/2015/level0")$
  filter(ee$Filter$eq("ADM0_NAME", "Armenia"))

forest <- wc$select("Map")$eq(10)$selfMask()$clip(armenia)

Map$centerObject(armenia, 7)
Map$addLayer(forest, list(palette = "006400"), "Forest (WorldCover)")


# ---------- 1. Район и рельеф ----------
roi <- ee$Geometry$Rectangle(c(44.5, 40.6, 44.9, 40.9))

dem     <- ee$Image("USGS/SRTMGL1_003")
terrain <- ee$Terrain$products(dem)$select(c("elevation", "slope", "aspect"))

# ---------- 2. Маска леса ----------
# Класс "деревья" ESA WorldCover (10) и уклон < 25 градусов
trees  <- ee$Image("ESA/WorldCover/v200")$select("Map")$eq(10)
slope_ok <- terrain$select("slope")$lt(25)
forest <- trees$And(slope_ok)

# ---------- 3. GEDI L4A с фильтрами качества ----------
gedi <- ee$ImageCollection("LARSE/GEDI/GEDI04_A_002_MONTHLY")$
  filterBounds(roi)$
  filterDate("2022-01-01", "2023-12-31")$
  map(function(img) {
    m <- img$select("l4_quality_flag")$eq(1)$
      And(img$select("degrade_flag")$eq(0))
    img$select("agbd")$updateMask(m)
  })

agbd <- gedi$mean()$updateMask(forest)$rename("agbd")

# ---------- 4. Карта ----------
Map$centerObject(roi, 10)
Map$addLayer(
  agbd,
  visParams = list(min = 0, max = 300,
                   palette = c("white", "yellow", "green", "darkgreen")),
  name = "AGBD леса, т/га"
)

# ---------- 5. Статистика по району ----------
reducer <- ee$Reducer$mean()$
  combine(reducer2 = ee$Reducer$stdDev(), sharedInputs = TRUE)$
  combine(reducer2 = ee$Reducer$count(), sharedInputs = TRUE)$
  combine(reducer2 = ee$Reducer$percentile(c(10, 50, 90)), sharedInputs = TRUE)

stats <- agbd$reduceRegion(
  reducer    = reducer,
  geometry   = roi,
  scale      = 25,
  maxPixels  = 1e9,
  bestEffort = TRUE
)$getInfo()
print(stats)

# ---------- 6. Грубая оценка запаса углерода ----------
# Площадь леса в районе (га) по маске
forest_area_ha <- forest$multiply(ee$Image$pixelArea())$divide(10000)$
  reduceRegion(
    reducer    = ee$Reducer$sum(),
    geometry   = roi,
    scale      = 30,
    maxPixels  = 1e9,
    bestEffort = TRUE
  )$getInfo()

area_ha  <- unlist(forest_area_ha)[1]
mean_agb <- stats$agbd_mean

# Средняя биомасса по футпринтам умножается на всю площадь леса,
# доля углерода 0.47 (значение IPCC)
carbon_t <- mean_agb * area_ha * 0.47
cat(sprintf("Площадь леса: %.0f га\nСредняя AGBD: %.1f т/га\nУглерод (грубо): %.0f т\n",
            area_ha, mean_agb, carbon_t))

# ---------- 7. Выгрузка точек в R ----------
pts <- agbd$addBands(terrain)$sample(
  region     = roi,
  scale      = 25,
  numPixels  = 5000,
  seed       = 1,
  geometries = TRUE,
  tileScale  = 4
)

pts_sf <- ee_as_sf(pts, via = "getInfo")
cat("Точек в выборке:", nrow(pts_sf), "\n")

df <- pts_sf %>%
  st_drop_geometry() %>%
  filter(!is.na(agbd))

# ---------- 8. Графики ----------
# Распределение биомассы
ggplot2::ggplot(df, aes(agbd)) +
  geom_histogram(bins = 40, fill = "darkgreen", colour = "white") +
  labs(x = "AGBD, т/га", y = "Число футпринтов",
       title = "Распределение надземной биомассы леса (GEDI L4A)") +
  theme_minimal()

# Зависимость от высоты над уровнем моря
ggplot2::ggplot(df, aes(elevation, agbd)) +
  geom_point(alpha = 0.3, colour = "darkgreen") +
  geom_smooth(method = "loess", colour = "black") +
  labs(x = "Высота, м", y = "AGBD, т/га",
       title = "Биомасса и высота над уровнем моря") +
  theme_minimal()

# Биомасса по классам высот
df %>%
  mutate(band = cut(elevation, breaks = seq(0, 3000, 250))) %>%
  ggplot(aes(band, agbd)) +
  geom_boxplot(fill = "lightgreen") +
  labs(x = "Пояс высот, м", y = "AGBD, т/га") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# ---------- 9. Экспорт карты в Google Drive (по желанию) ----------
# task <- ee_image_to_drive(
#   image = agbd$toFloat(), description = "agbd_forest_dilijan",
#   folder = "rgee_export", region = roi, scale = 30, maxPixels = 1e9
# )
# task$start()
