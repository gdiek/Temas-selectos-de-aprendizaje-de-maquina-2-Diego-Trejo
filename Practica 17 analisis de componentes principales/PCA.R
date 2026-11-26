library(palmerpenguins)
variables <- c("bill_length_mm","bill_depth_mm","flipper_length_mm",'body_mass_g')

penguins_clean <- as.data.frame(palmerpenguins::penguins[,c("species",variables)])
penguins_clean <- penguins_clean[complete.cases(penguins_clean[,variables]),]
penguins_clean$species <- as.character(penguins_clean$species)

row.names(penguins_clean)<- NULL
X_r<- penguins_clean[,variables]
especies_r<-penguins_clean$species
dim(X_r)
head(penguins_clean)

library(corrplot)
summary(X_r)
cor.mat <- cor(X_r)
round(cor.mat,2)
especies<-factor(penguins_clean$species)
colores <- c("Adelie"="#E69F00",
             'Chinstrap'='#56B4E9',
             'Gentoo'='#009E73')
pairs(X_r,col = colores[as.character(especies)],
      pch=19,
      main = 'Palmer penguins')

corrplot(cor.mat,
         method = 'color',
         type = 'upper',
         order = 'original',
         addCoef.col = 'black',
         tl.col = 'black',
         tl.srt = 45,
         number.cex = 0.8)

pca_raw_r <- prcomp(X_r, center = TRUE, scale. = FALSE)

summary(pca_raw_r)

round(pca_raw_r$rotation,3)

pca_r <- prcomp(X_r, center = TRUE, scale.=TRUE)
summary(pca_r)

round(pca_r$rotation,3)

head(pca_r$x)
pca_r$center
pca_r$scale
eta_r <- pca_r$sdev^2
pve_r <- eta_r/ sum(eta_r)

pve_acumulada_r =  cumsum(pve_r)
pve_acumulada_r

summary(pca_r)

plot(seq_along(pve_r), pve_r, type = 'b', pch = 19, xlab = 'componente principal', ylab = 'Varianza explicada',
     main = "Grafico de codo de PCA estandarizado",
     ylim = c(0,1))

plot(seq_along(pve_acumulada_r), pve_acumulada_r, type = 'b', pch = 19, xlab = 'componente principal', ylab = 'Varianza explicada',
     main = "Varianza acumulda por las componentes",
     ylim = c(0,1))

f

fviz_pca_var(
  pca_r,
  col.var = 'contrib',
  gradient.cols = c('#00AFBB' ,'#E7B800',"#FC4E07"),
  repel = TRUE,
  title = "Palmer penguins: circulo de correlaciones"
)

fviz_pca_biplot(pca_r,
                axes = c(1, 3), 
                geom.ind = "point",
                habillage = especies_r,
                addEllipses = TRUE,
                ellipse.level =0.95,
                palette = unname(colores),
                col.var = "black",
                repel = TRUE,
                title = "Palmer penguins")

q=2

Tq_r = pca_r$x[,1:q,drop = FALSE]
Aq_r = pca_r$rotation[,1:q, drop = FALSE]

Zhat_r = Tq_r %*% t(Aq_r)

Xhat_r = sweep(
  sweep(Zhat_r,2,pca_r$scale, "*"),
  2, pca_r$center, "+")

colnames(Xhat_r)= colnames(X_r)



Z_r = scale(X_r, center = pca_r$center,scale = pca_r$scale)
error_original_r = mean((as.matrix(X_r)-Xhat_r)^2)

error_estandarizado_r = mean((Z_r-Zhat_r)^2)
error_original_r
error_estandarizado_r


library(ggplot2)
comparacion_masa_r = data.frame(
  Original = X_r$body_mass_g,
  Reconstruida = Xhat_r[, 'body_mass_g'],
  Especie = factor(penguins_clean$species)
)

ggplot(comparacion_masa_r,
       aes(x=Original, y= Reconstruida, color = Especie))+
geom_point(alpha = 0.7, size = 1.8)+
  geom_abline(slope = 1, intercept = 0,
              linetype = 'dashed',
              color = 'gray35')+
  coord_equal()+
  scale_color_manual(values = c('Adelie'='#1b9e77',
                                'Chinstrap'= '#d95f02',
                                'Gentoo'= '#7570b3') )+
  labs(title = "Masa corporal: valores originales y reconstruidos",
       subtitle = "Reconstruccion utilizando pc1 y pc2",
       X = "Masa corpora original (g)",
       y = "Masa corporal reconstruida (g)",
       color = "Especie")+
  theme_minimal()


#EJERCICIO
vec = seq(4)
for (n in 1:4){
  q=n
  
  Tq_r = pca_r$x[,1:q,drop = FALSE]
  Aq_r = pca_r$rotation[,1:q, drop = FALSE]
  
  Zhat_r = Tq_r %*% t(Aq_r)
  
  Xhat_r = sweep(
    sweep(Zhat_r,2,pca_r$scale, "*"),
    2, pca_r$center, "+")
  
  colnames(Xhat_r)= colnames(X_r)
  
  
  
  Z_r = scale(X_r, center = pca_r$center,scale = pca_r$scale)
  error_original_r = mean((as.matrix(X_r)-Xhat_r)^2)
  
  error_estandarizado_r = mean((Z_r-Zhat_r)^2)
  vec[n] = error_estandarizado_r
}
plot(seq_along(vec), vec, type = 'b', pch = 19, xlab = 'componente principal', ylab = 'Varianza explicada',
     main = "Grafico de codo de PCA estandarizado"
)

fviz_eig(pca_r,
         addlabels = TRUE,
         barfill = 'steelblue',
         barcolor = 'steelblue',
         main = 'Varianza explicada por componente')     
###

sk_datasets_r = reticulate::import('sklearn.datasets',convert = TRUE)
wine_obj_r = sk_datasets_r$load_wine()
wine_r = as.data.frame(wine_obj_r$data)
names(wine_r) = as.character(wine_obj_r$feature_names)
wine_grupos_r = factor(as.integer(wine_obj_r$target),
                       labels = c("Clase 0","Clase 1",'Clase 2'))

dim(wine_r)
wine_pca_crudo_r = prcomp(wine_r,
                          center = TRUE,
                          scale. = FALSE)
summary(wine_pca_crudo_r)

wine_pca_std_r = prcomp(wine_r,
                          center = TRUE,
                          scale. = TRUE)
summary(wine_pca_std_r)

fviz_pca_ind(wine_pca_std_r,
             geom = 'point',
             habillage = wine_grupos_r,
             addEllipses = TRUE,
             ellipse.level = 0.95,
             title = "Wine: PCA estandarizado")

fviz_pca_biplot(wine_pca_std_r,
               geom.ind = 'point',
               habillage = wine_grupos_r,
               addEllipses = TRUE,
               ellipse.level = 0.95,
               col.var = 'black',
               repel=TRUE)

fviz_eig(wine_pca_std_r,
         addlabels = TRUE,
         barfill = 'steelblue',
         barcolor = 'steelblue')