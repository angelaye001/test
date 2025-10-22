#setup
install.packages(c("ggplot2","ggrepel","dplyr","factoextra"))
library(ggplot2)
library(ggrepel)
library(dplyr)
library(factoextra)

#scale data
iris_scaled = data.frame(scale(iris[-5]))
iris_scaled$Species = iris$Species

#correlation
iris_cor = cor(iris_scaled[-5])
eig = eigen(iris_cor)
eig$values

#scree plot
values_prc = round((eig$values/sum(eig$values))*100, digits = 2)
values_prc = data.frame('PC' = c('PC1', 'PC2', 'PC3','PC4'),values_prc)

ggplot(values_prc, aes(PC, values_prc))+geom_col(fill = 'cornflowerblue')+ylab('Variance')+
  xlab('')+
  theme_minimal()+
  theme(
    axis.line = element_line(color='black'),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank()
    
  )+geom_text(label=(paste0(values_prc$values_prc,'%')), nudge_y = 2.5)


#loading vectors
load1 = eig$vectors[,1]*(sqrt(eig$values[1]))
load2 = eig$vectors[,2]*(sqrt(eig$values[2]))
load_df = data.frame('Variable' = colnames(iris[-5]) ,load1,load2)

#score vectors
pca = prcomp(iris_scaled[-5])
score = data.frame(pca$x[,1:2])

#score plot
species = iris$Species

ggplot(score, aes(PC1, PC2, color=species))+geom_point()+
  stat_ellipse()+
  xlab(paste('PC1 - ', values_prc$values_prc[1], '%'))+
  ylab(paste('PC2 - ', values_prc$values_prc[2], '%'))+
  theme_classic()+
  theme(plot.title = element_text(hjust = 0.5))

#biplot
ggplot(score, aes(PC1,PC2, color = species))+geom_point()+xlim(-4,4)+ylim(-4,4)+
  theme_minimal()+
  xlab(paste('PC1 - ', values_prc$values_prc[1], '%'))+
  ylab(paste('PC2 - ', values_prc$values_prc[2], '%'))+
  geom_label(data=load_df, aes(load1*2,load2*2), label=colnames(iris[-5]), size=3, color='black' )+
  stat_ellipse()
