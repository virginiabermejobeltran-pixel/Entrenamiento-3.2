#1-cargar las librerías y datos
library(dplyr)
library(tidyr)
library(lubridate)
data(mtcars)
df <- as.data.frame(mtcars)
df
#2. Selección de columnas y filtrado de filas
df1 <- df %>% select(mpg, cyl, hp, gear)%>%
  filter(cyl > 4)
df1
#3 Ordenación y renombrado de columnas
df1.1 <- df1 %>%   
  arrange(desc(hp)) %>%
  rename(consumo = mpg, potencia = hp)
df1.1

#4 Creación de nuevas columnas y agregación de datos
df2 <- df1.1 %>% 
  mutate(eficiencia = consumo / potencia)%>%
  group_by(cyl)%>%
  summarise(consumo_medio = mean(consumo),
            potencia_maxima = max(potencia))
df2

df3 <- df1.1 %>% 
  mutate(eficiencia = consumo / potencia)
df3
#5 Creación del segundo dataframe y unión de dataframes
df_transmision <- data.frame(
  gear = c(3, 4, 5),
  tipo_transmision = c("Manual", "Automática", "Semiautomática"))
df_transmision

df_left = left_join(x = df3,y = df_transmision,by = c("gear"))
df_left
 
#6. Transformación de formatos
df_longer <- pivot_longer(df_left,cols = c(consumo, potencia, eficiencia),names_to = "medida",values_to = "valores")%>%
  group_by(cyl,gear,tipo_transmision, medida)
df_longer

df_wider <- pivot_wider(df_longer,id_cols = c(cyl, gear, tipo_transmision),
            names_from = medida, values_from = valores, values_fn = mean)
df_wider
