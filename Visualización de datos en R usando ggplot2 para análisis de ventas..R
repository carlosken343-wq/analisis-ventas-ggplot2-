# 1 Preparar: librerías y datos de ejemplo

# instala si no tienes
# install.packages(c("tidyverse","scales"))

library(tidyverse)
library(scales)



# Datos de ejemplo: ventas por producto y mes
set.seed(42)
df <- tibble(
  product = rep(c("A","B","C","D"), each = 12),
  month = rep(1:12, times = 4),
  sales = round(rnorm(48, mean = rep(c(500,700,300,450), each=12), sd = 120))
)

##Gráfico “mal hecho”
ggplot(df, aes(x = month, y = sales, color = product)) +
  geom_line() +
  geom_point()

##Limpiar y pensar la historia

df2 <- df %>%
  mutate(
    month_name = factor(month.abb[month], levels = month.abb), # "Jan", "Feb",...
    product = factor(product, levels = c("A","B","C","D"))
  )

## Gráfico “mejorado”
p <- ggplot(df2, aes(x = month_name, y = sales, group = product, color = product)) +
  geom_line(size = 0.8, alpha = 0.9) +                # líneas más visibles
  geom_point(size = 2, alpha = 0.9) +                 # puntos para referencia
  geom_smooth(aes(group = product), method = "loess", se = FALSE, linetype = "dashed", alpha = 0.5) + # tendencia suave
  scale_y_continuous(labels = label_number(big.mark = ",", suffix = " USD")) + # formato legible
  labs(
    title = "Comparación de ventas mensuales por producto",
    subtitle = "Producto B muestra la mayor tendencia ascendente",
    x = "Mes",
    y = "Ventas (USD)",
    color = "Producto"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 11),
    axis.text.x = element_text(angle = 45, hjust = 1)
  ) +
  scale_color_brewer(palette = "Set2") # paleta amigable (y relativamente accesible)

p

##Resaltar un producto

# calcular el aumento promedio para cada producto
trend <- df2 %>%
  group_by(product) %>%
  summarize(delta = mean(sales[month == 12] - sales[month == 1]))

p + geom_label(
  data = df2 %>% filter(product == "B" & month == 12),
  aes(label = "Crecimiento destacable"),
  x = 12, y = max(df2$sales) * 0.95,
  inherit.aes = FALSE,
  size = 3,
  label.r = unit(0.2, "lines"))

#Alternativa: comparar con barras (mal vs bien)

#Malo
ggplot(df %>% filter(month == 12), aes(x = "", y = sales, fill = product)) +
  geom_col()

#bien
df_last <- df2 %>% filter(month == 12) %>%
  arrange(desc(sales)) %>%
  mutate(product = fct_reorder(product, sales))


ggplot(df_last, aes(x = product, y = sales)) +
  geom_col() +
  geom_text(aes(label = sales), vjust = -0.5) +
  labs(title = "Ventas en diciembre por producto", x = "Producto", y = "Ventas (USD)") +
  theme_minimal()

# gráfico original
ggsave("antes.png", width = 8, height = 5, dpi = 300)

# gráfico mejorado
ggsave("despues.png", p, width = 8, height = 5, dpi = 300)


