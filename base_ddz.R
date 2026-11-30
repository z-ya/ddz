library(rgee)

ee_install() #(создаст окружение Python), затем:
ee_Initialize(project = "armenian-forest")

roi <- ee$Geometry$Rectangle(c(44.5, 40.6, 44.9, 40.9))

agbd <- ee$ImageCollection("LARSE/GEDI/GEDI04_A_002_MONTHLY")$
  filterBounds(roi)$
  filterDate("2022-01-01", "2023-12-31")$
  map(function(img) {
    img$updateMask(img$select("l4_quality_flag")$eq(1))$select("agbd")
  })$
  mean()

Map$centerObject(roi, 10)
Map$addLayer(
  agbd,
  visParams = list(min = 0, max = 300,
                   palette = c("white", "yellow", "green", "darkgreen")),
  name = "AGBD, т/га"
)
 

