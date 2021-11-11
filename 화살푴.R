# 필요한 라이브러리
library(shiny)
library(leaflet)
library(htmltools)
library(dplyr)
library(data.table)

# js 파일 다운로드
download.file(
  'https://raw.githubusercontent.com/bbecquet/Leaflet.PolylineDecorator/master/dist/leaflet.polylineDecorator.js', 
  'leaflet.polylineDecorator.js')

polylineDecoratorPlugin <- htmlDependency('Leaflet.PolylineDecorator',
                                          '1.6.0',
                                          src = normalizePath('.'), 
                                          script = 'leaflet.polylineDecorator.js')

registerPlugin <- function(map, plugin) {
  map$dependencies <- c(map$dependencies, list(plugin))
  map
}


ui <- bootstrapPage( 
  tags$style(type = "text/css", "html, body {width:100%;height:100%}"), 
  leafletOutput("map", width = "100%", height = "100%")
)

server <- function(input, output) {
  data <- fread('/Users/inamsu/Desktop/코드/올빅뎃_센서데이터/20210807_Xmax_data.csv')
  # 날짜 데이터로 바꾸기
  data$DATE <- as.POSIXct(data$DATE)
  # GPS 값이 서로 중복되지 않은 경우만 가져오기
  data <- data[!duplicated(data[,c('LON','LAT')]),]
  
  # 70 이상 과속한 경우
  over_speed_70 <- data %>% filter(VELOCITY >= 70)
  over_speed_70 <- over_speed_70 %>% arrange(DATE)
  over_speed_idx <- c()
  start_idx <- 1
  for(i in 1:nrow(over_speed_70)){
    if((i != nrow(over_speed_70)) & (as.numeric(over_speed_70$DATE[i+1]) - as.numeric(over_speed_70$DATE[i]) <= 1)){
      
    }else if((i != nrow(over_speed_70)) & (as.numeric(over_speed_70$DATE[i+1]) - as.numeric(over_speed_70$DATE[i]) > 1)){
      over_speed_idx <- append(over_speed_idx, start_idx)
      over_speed_idx <- append(over_speed_idx, i)
      start_idx <- i+1
    }else if(i == nrow(over_speed_70)){
      over_speed_idx <- append(over_speed_idx, start_idx)
      over_speed_idx <- append(over_speed_idx, i)
    }
  }
  df1 <- over_speed_70[over_speed_idx]

  output$map <- renderLeaflet({
    m <- leaflet() %>%
      registerPlugin(polylineDecoratorPlugin) %>%
      addProviderTiles(providers$CartoDB.Positron) %>%
      setView(lat=37.560106882586666, lng=126.82529183625645, zoom=14) %>% 
      htmlwidgets::onRender(
        "function(el,x,data) {
          var myMap = this;
          myMap.on('layeradd',
            function(e) {
              var lyr = e.layer;
              if ('need_decorator1' in lyr.options) {

                var dec = L.polylineDecorator(lyr, { 
                    patterns: [{offset: 0, repeat: 50, 
                    symbol: L.Symbol.arrowHead({pixelSize: 8, polygon: false, pathOptions: {stroke: true, color: 'orange'}})}]
                  }).addTo(myMap);
              }
            }
          );
        }",
        data = )
  })
  observe({
    g <- leafletProxy('map', data = df1)
    
    for(i in seq(1, nrow(df1), by = 2)){
      g <- g %>% 
        addPolylines(lat=c(df1$LAT[i], df1$LAT[i+1]), lng=c(df1$LON[i], df1$LON[i+1]), color = "orange", options = list(need_decorator1 = T))
    }
    
  })
}

# Run the application 
shinyApp(ui = ui, server = server)






