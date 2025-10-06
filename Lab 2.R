# 2.1
xalues <- -5:5
quadx   <- xvalues^2
plot(xvalues, quadx, type = "n")

plot(xvalues, exp(xvalues), type = "b")
plot(xvalues, abs(xvalues), type = "b")
plot(xvalues, sin(xvalues), type = "b")

plot(xvalues, log(xvalues), type = "b")
plot(abs(xvalues), log(xvalues), type = 'b')

# 2.2
data(VADeaths)
help(VADeaths)
VADeaths[1,]
barplot(VADeaths[1,])
print(VADeaths)
barplot(VADeaths)
barplot(VADeaths,beside=TRUE)
t(VADeaths)
barplot(t(VADeaths))

# 2.3
rnorm(10)
hist(rnorm(1000))
hist(rexp(1000, 4))

y <- rnorm(50)
plot(density(y))
rug(y)

# 2.4
data(OrchardSprays)
help(OrchardSprays)
boxplot(decrease ~ treatment, data = OrchardSprays)
boxplot(decrease ~ treatment, data = OrchardSprays, horizontal=TRUE)
boxplot(decrease ~ treatment, data = OrchardSprays, log = "y", col="bisque")
?boxplot

# 2.5
qqnorm(OrchardSprays$decrease)
qqnorm(log(OrchardSprays$decrease))

lambda <- 1 / mean(OrchardSprays$decrease)
lambda

n <- length(OrchardSprays$decrease)
prob.grid <- ppoints(n)
qqplot(qexp(prob.grid,rate=lambda), OrchardSprays$decrease)

# 2.6
data(USArrests)
help("USArrests")
matplot(USArrests, type = "l")

# 2.7
pairs(USArrests)
# install.packages('car')
library(car)
scatterplotMatrix(USArrests, diagonal="density")

# 2.8
data(iris)
names(iris)
plot(iris$Sepal.Length, iris$Petal.Length)
coplot(Petal.Length ~ Sepal.Length | Species,data=iris)

data(swiss)
names(swiss)
coplot(Fertility ~ Education | Agriculture, data=swiss, overlap=0)
coplot(Fertility ~ Education | Agriculture, data=swiss, overlap=0.5)
coplot(Fertility ~ Education | Agriculture, data=swiss, overlap=0.5,
       panel=panel.smooth)

# 2.9
class(OrchardSprays)
plot(OrchardSprays)
data(state)
class(state.division)
plot(state.division)
plot.default(xvalues,quadx)

# 3.1
xvalues <- -5:5
quadx   <- xvalues^2
plot(xvalues, quadx, type="b", main="This is the title",
     sub="This is the subtitle", xlab="x", ylab="x squared",
     col.main="green", col="blue",lty=2,pch="*",lwd=3,cex=3)
plot(xvalues,quadx,xlim=c(-10,10))
plot(xvalues,quadx,xlim=c(-10,10),axes=FALSE)

boxplot(decrease ~ treatment, data = OrchardSprays,
        log = "y", col="lightblue",notch=TRUE)

data(morley)
plot(morley$Expt,morley$Speed)
plot(jitter(morley$Expt),morley$Speed)
sunflowerplot(morley$Expt,morley$Speed)
morley.agg <- sunflowerplot(morley$Expt,morley$Speed,
                            col=0,seg.col=0)
text(morley.agg)

# 3.2
help(mtcars)
data(mtcars)
plot(mtcars$wt,mtcars$mpg)

fourcyl <- mtcars$cyl == 4
sixcyl <- mtcars$cyl == 6
eightcyl <- mtcars$cyl == 8

plot(mtcars$wt,mtcars$mpg,type="n")
points(mtcars$wt[fourcyl],mtcars$mpg[fourcyl],pch="+",col="blue")
points(mtcars$wt[sixcyl],mtcars$mpg[sixcyl],pch="o",col="red")
points(mtcars$wt[eightcyl],mtcars$mpg[eightcyl],pch="x",col="magenta")
abline(h=median(mtcars[,"mpg"]),col="green")
legend(1.5,14.0,
       legend=c("Four Cylinder","Six Cylinder","Eight Cylinder"),
       col=c("blue","red","magenta"),pch=c("+","o","x"))
identify(mtcars$wt,mtcars$mpg,row.names(mtcars))

# 3.3
plot(xvalues,quadx,axes=FALSE)
axis(side=1,pos=0,at=c(-5,0,5))
axis(side=2,pos=0,at=c(0,5,10,15,20,25),
     labels=c("","5","10","15","20","25"),las=1)
box()

# 3.4
par(mfrow=c(1,2))
plot(mtcars$wt,mtcars$mpg)
plot(xvalues,quadx,type="b")

par(mfrow=c(3,2))
plot(mtcars$wt,mtcars$mpg)
plot(xvalues,quadx,type="b")

par(mfrow=c(1,1))
plot(mtcars$wt,mtcars$mpg)
plot(xvalues,quadx,type="b")

# 4.2
#install.packages('ggplot2')
#install.packages('MASS')
library(ggplot2)
library(MASS)
summary(Animals)

myscatterplot = ggplot(data = Animals, aes(x = log(body), y = log(brain))) 
plot(myscatterplot)

myscatterplot = myscatterplot + geom_point()
plot(myscatterplot)

myscatterplot = myscatterplot + geom_smooth(method = "lm")
plot(myscatterplot)

myscatterplot = myscatterplot + 
  ggtitle("log(brain weight) vs log(body weight)", subtitle="From animals dataset") +
  xlab("log(body weight) (log(kg))") + ylab("log(brain weight) (log(g))")
plot(myscatterplot)

myscatterplot = myscatterplot + coord_cartesian(xlim = c(0,8))
plot(myscatterplot)

# 4.3
data(iris)
summary(iris)

myplot <- ggplot(data=iris, aes(x = Sepal.Length, y = Sepal.Width)) 
myplot = myplot + geom_point(aes(color=Species, shape=Species)) +
  xlab("Sepal Length (cm)") +  ylab("Sepal Width (cm)") +
  ggtitle("Sepal Length-Width")
plot(myplot)

iris$WideSepals = iris$Sepal.Width > mean(iris$Sepal.Width)

myboxplot = ggplot(iris, aes(x = Species, y = Sepal.Length, fill = WideSepals)) +
  geom_boxplot()

plot(myboxplot)

myboxplot = list()
# install.packages('gridExtra')
library(gridExtra)
myboxplot[[1]] = ggplot(iris, aes(x = Species, y = Sepal.Length, fill = WideSepals)) +
  guides(fill = FALSE) +  geom_boxplot() 
myboxplot[[2]] = ggplot(iris, aes(x = Species, y = Petal.Length, fill = WideSepals)) +
  guides(fill = FALSE) +  geom_boxplot() 
myboxplot[[3]] = ggplot(iris, aes(x = Species, y = Petal.Width, fill = WideSepals)) +
  guides(fill = FALSE) +  geom_boxplot() 
grid.arrange(myboxplot[[1]], myboxplot[[2]], myboxplot[[3]], ncol = 3)

# Change histogram plot fill colors by groups
Sepal.Length.means = aggregate(iris$Sepal.Length, 
                               by = list(iris$Species), FUN = mean, data = iris)
#Sepal.Length.means <- ddply(iris, "Species", summarise, grp.mean=mean(Sepal.Length))

myhistogram = ggplot(iris, aes(x = Sepal.Length, fill = Species, color = Species)) +
  geom_histogram(position="identity",alpha = 0.5, bins= 20) + 
  geom_vline(data = Sepal.Length.means, aes(xintercept = x, color = Group.1), linetype="dashed")

plot(myhistogram)

mydensity <- ggplot(iris, aes(Sepal.Length))

mydensity = mydensity + geom_density(aes(fill = Species), alpha=0.8) + 
  labs(title="Density plot", 
       subtitle="# Sepal length by species",
       x="# Sepal length",
       fill="Species")
plot(mydensity)

# Ex6
# theta <- 0:2*pi
# length(theta) = 20
theta <- seq(from = 0, to = 2*pi, length = 20 )
length(theta)
range(theta)

plot(theta, sin(theta), pch = 17, col = 'red', type = 'b')
plot(theta, cos(theta), pch = 18, col = 'blue', type = 'b')

plot(theta, sin(2*theta), pch = 17, col = 'red')
plot(theta, cos(2*theta), pch = 18, col = 'blue')

plot(cos(theta), sin(theta))

chi <- rchisq(50,1)
qqnorm(chi)
qqline(chi)
qqnorm(chi^2)
