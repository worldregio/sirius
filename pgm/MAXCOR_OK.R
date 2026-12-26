# -------------------------------------------------
# MAXCOR2 : Program for Matrix Partition
# Version 5 , 30 Nov 2010
# (c) Claude Grasland, Universit? Paris Diderot, 2010
# -------------------------------------------------


# =================================================================
# (A) INITIALISATION
# =================================================================


# Declare packages used 
library(reshape)


# Clear the workspace before beginning
# in order to avoid duplicate objetcs
# and have the maximum of memory
rm(list=ls())

# ==============
# (B)  FUNCTIONS
# ==============

#-----------------------------------------------------------
# (1.1) FUNCTION FlowDiag
#       Set diagonal of matrix to 0 or NA
#-----------------------------------------------------------

FlowDiag<- function(mymatflow="Fij",param=0 )
{
Fij<-mymatflow
NBi<-dim(Fij)[1]
NBj<-dim(Fij)[2]
NBTOT=NBi*NBj
for (i in 1:NBi)
   for (j in 1:NBj)
      if(rownames(Fij)[i]==colnames(Fij)[j])Fij[i,j]<-param
resul<-Fij
}


#-----------------------------------------------------------
# (1.2) FUNCTION FlowMargin
#       Compute vectors of margins from a square matrix
#       BEWARE : It does not work if matrix is not square
#                and if lines and columns are not in the same order
#
# * O : vector of sum of origins
# * D : vector of sum of destination
# * V : vector of volume (O+D)
# * S : vector of solde (O-D)
# * A : vector of asymetry (S/V)
#-----------------------------------------------------------


FlowMargin<- function(mymatflow="Fij")
{
Fij<-mymatflow
O<-apply(Fij,1,sum)
D<-apply(Fij,2,sum)
V=O+D
S=D-O
A=S/V
tabmarge=data.frame(O,D,V,S,A)
}



#-----------------------------------------------------------
# (1.3) FUNCTION MatCol
#       Transform Matrix into Datases in 3 columns (codei, codej,Fij)  
#-----------------------------------------------------------

MatCol <- function(mymatflow="Fij")
{
Mat<-mymatflow
NBi<-dim(Mat)[1]
NBj<-dim(Mat)[2]
NBTOT=NBi*NBj
codei<-rep("XXXXXXXX",NBTOT)
codej<-rep("XXXXXXXX",NBTOT)
flowij<-rep(0,NBTOT)
for (i in 1:NBi)
   for (j in 1:NBj)
     { 
     k<-(i-1)*NBj+j
     codei[k]<-rownames(Mat)[i]
     codej[k]<-colnames(Mat)[j]
     flowij[k]<-Mat[i,j]
     }
Col<-data.frame(codei,codej,flowij)
}




#-----------------------------------------------------------
# (1.4) FUNCTION ColMat
#       Transform Datasets in 3 columns (codei, codej,Fij) into Matrix
#----------------------------------------------------------- 


ColMat <- function(mycolflow="Col")
{
coltab<-mycolflow
names(coltab)[1]<-"CODEi"
names(coltab)[2]<-"CODEj"
names(coltab)[3]<-"Fij"

# We use the function 'reshape' to transform  the table
mattab<-reshape(coltab, v.names="Fij",idvar="CODEi",timevar="CODEj",direction="wide")

# we allocate Codei to rownames and then delete it
rownames(mattab)<-mattab$CODEi
mattab<-mattab[,-1]
names(mattab)<-substring(names(mattab),5,)

# We transform the table into a matrix as result of the function
Mat<-as.matrix(mattab)
}



#-----------------------------------------------------------
# (1.5) FUNCTION PurgeMat
#       Eliminate all rows and columns  
#       of a matrix where sum=0
#-----------------------------------------------------------


PurgeMat<- function(mymatflow="Fij")
{
Fij<-mymatflow
D<-apply(Fij,2,sum)
F2ij<-Fij[,D!=0]
O<-apply(Fij,1,sum)
F3ij<-F2ij[O!=0,]
rowdelete=dim(Fij)[1]-dim(F3ij)[1]
print ("rows deleted")
print(rowdelete)
coldelete=dim(Fij)[2]-dim(F3ij)[2]
print ("Columns deleted")
print(coldelete)
resul<-F3ij
}




# =================================================================
# (2) IMPORT/EXPORT OF MATRIX WITH .csv FILES
# =================================================================


#----------------------------------------------------------
# (2.1) FUNCTION ReadCol
#       Read flows stored in column format in an .csv file
#
#  * We Assume that table has an header line 
#  * first column is Code for origins 
#  * second column is Code for destination 
#  * third colum is the value of flows 
#-----------------------------------------------------------

ReadCol<- function(myfile="filename.csv",myheader = TRUE, mysep = ";", mydec=",")
{
col<-read.csv(myfile,header=myheader,sep=mysep,dec=mydec)
mat<-ColMat(col)
}
 

#-----------------------------------------------------------
# (2.2) FUNCTION ReadMat
#       Read flows stored in matrix format in a .csv file
#
# * We Assume that table has margin describing codes
# * first row is Code for origins (renamed : CODEi)
# * first column is Code for destination (renamed : CODEj)
# * flows are immediately under or after (renamed : Fij)
#-----------------------------------------------------------

ReadMat<- function(myfile="filename.csv",myheader = TRUE, mysep = ";", mydec=",")
{
mattab<-read.csv(myfile,header=myheader,sep=mysep,dec=mydec)

# we allocate first column to rownames and then delete it
rownames(mattab)<-mattab[,1]
mattab<-mattab[,-1]

# We transform the table into a matrix as result of the function
Mat<-as.matrix(mattab,ncol=NBj)
}

# ====================================
# (3)Compute correlations
# ====================================

#-----------------------------------------------------------
# (3.1) FUNCTION RangeMat
#       Compute maximum difference betwen values of a matrix 
#        useful when loop of recursive correlation
#        should converge to -1 and +1
#-----------------------------------------------------------



RangeMat<- function(mymatflow="Fij")
{
Fij<-mymatflow

minimum<-max(apply(Fij,1,min,na.rm=TRUE))
maximum<-min(apply(Fij,1,max,na.rm=TRUE))
range<-maximum-minimum
resul<-list(minimum,maximum,range)
names(resul)<-c("min","max","range")
final<-resul
}

#-----------------------------------------------------------
# (4.2) FUNCTION MaxCor
#       Compute recursive correlation until
#       all matrix is filled with -1 or + 1 value
#       and send back the vector of partition
#       and the two submatrix 
#
#       for big matrix, take care of the parameters
#       of precision and maximum loops
#
#       Fonctions used : RangeMat
#-----------------------------------------------------------

MaxCor<- function(mymatflow="Fij", maxloop=30,prec=0.01)
{
F2<-mymatflow
i<-0
repeat {
i<-i+1
F<-cor(F2,use="pairwise.complete.obs")
test<-RangeMat(F)
stop<-(2-test$range)/2
if (dim(F)[1]==1) {
                   F[1,1]=1   
                   stop<-0
                   }
if (dim(F)[1]==2)
                 {
                  F[1,1]=1
                  F[1,2]=-1
                  F[2,2]=1
                  F[2,1]=-1
                  stop<-0
                  }
print(c("Step",i))
print(round(stop,5))
print("----------------")
F2<-F
if (i>(maxloop-1)) break
if (stop<prec) break}

if (stop<prec) print (c("Algorithm converged in ",i,"steps"))
if (stop>prec) print (c("Algorithm did not converged in",i,"steps"))

matbin<-round(F,0)
}



# ===========================================================
# (C) MAIN PROGRAM
#
# Yous should have firstly executed all the functions
# presented in previous sections  before to run this programs
# 
# ===========================================================

# Define workspace 
#getwd()
#setwd("C:/claude/recherche/projet/eurobroadmap/MAXCOR2/$$$")
#list.files()

# Read file
Fij<-readRDS("../sirius/data/interaction.RDS")
#Fij<-ReadMat("$$$.csv")
Bij<-Fij
Bij[Bij>0]<-1
NB<-apply(Bij,1,sum, na.rm=T)
Fij<-Fij[NB>22,]
dim(Fij)


# Step 1 : Load Flow Data


# Fij<-Fij
#Fij<-Fij+t(Fij)
Fij[1:10,1:10]

# Step 2 : Create column matrix and estimate residual


# 2.0 Column matrix

TabFij<-MatCol(Fij)
names(TabFij)<-c("codei","codej","Fij")

# Elimination of missingvalues
TabFij <- TabFij[is.na(TabFij$Fij)==F,]

# Elimination of diagonal
#select<-(as.character(TabFij$codei)!=as.character(TabFij$codej))
#TabFij<-TabFij[select,]

# 2.1 : Compute Poisson model Fij=aiOibjDj

mod<-glm(Fij~codei+codej,data=TabFij,family=poisson)
print("Deviance explained :")
1-(mod$deviance/mod$null.deviance)


#  2.2 : Compute estimated values 

tabres<-cbind(TabFij,mod$fitted.values)
names(tabres)<-c("codei","codej","Fij","ESTij")
tail(tabres)

# 2.3. : Choose type of residuals

# tabres$RESij<-(tabres$Fij-tabres$ESTij)
## CHI2
 # tabres$RESij<-(tabres$Fij-tabres$ESTij)**2/tabres$ESTij
 #tabres$RESij[tabres$Fij<tabres$ESTij]<- -tabres$RESij[tabres$Fij<tabres$ESTij]
 tabres$RESij<-(tabres$Fij-tabres$ESTij)/sqrt(tabres$ESTij)


summary(tabres$RESij)
hist(tabres$RESij)

# 2.4. : Build  matrix of residuals

MatRESij<-ColMat(data.frame(tabres$codei,tabres$codej,tabres$RESij))
round(MatRESij[1:10,1:10],2)

# !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
# N.B. I have to correct this Step 2  of the program because of Diagonal value
#      that are not declared "missing" 
# !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

# Step 3 : Compute residual correlation matrix 

# Correlation  between columns of Fij
MatCORj<-cor(MatRESij,use="pairwise.complete.obs",method="pearson")
round(MatCORj[1:10,1:10],2)


# Correlation  between raws of Fij
MatCORi<-cor(t(MatRESij),use="pairwise.complete.obs", method="pearson")
round(MatCORi[1:10,1:10],2)


# Step 4.1 : Classication of columns

# 2 groups
X0<-MatCORj
X<-MaxCor(X0,30,0.0001)
par2<-(X[,1]+3)/2
class2j<-data.frame(names(par2),par2)
names(class2j)<-c("codej","par2j")


# 4 groups

X1<-X0[,X[,1]==-1]
XX1<-MaxCor(X1,30,0.0001)
lev1<-10+(XX1[,1]+3)/2

X2<-X0[,X[,1]==1]
XX2<-MaxCor(X2,30,0.0001)
lev2<-20+(XX2[,1]+3)/2

par4<-c(lev1,lev2)

class4j<-data.frame(names(par4),par4)
names(class4j)<-c("codej","par4j")


#  8 groups

X11<-X1[,XX1[,1]==-1]
XX11<-MaxCor(X11,30,0.0001)
lev11<-110+(XX11[,1]+3)/2

X12<-X1[,XX1[,1]==1]
XX12<-MaxCor(X12,30,0.0001)
lev12<-120+(XX12[,1]+3)/2

X21<-X2[,XX2[,1]==-1]
dim(X21)
XX21<-MaxCor(X21,30,0.0001)
lev21<-210+(XX21[,1]+3)/2

X22<-X2[,XX2[,1]==1]
XX22<-MaxCor(X22,30,0.0001)
lev22<-220+(XX22[,1]+3)/2

par8<-c(lev11,lev12,lev21,lev22)

class8j<-data.frame(names(par8),par8)
names(class8j)<-c("codej","par8j")

classj<-merge(class2j,class4j,by="codej")
classj<-merge(classj,class8j, by="codej")
names(classj)<-c("codej","par2j","par4j","par8j")
classj

#write.table(classj,"$$$_maxcor2_class_bil.txt",quote=FALSE,row.names=FALSE,sep="\t")



# Step 4.2 : Classication of rows (copy of results obtained for columns)


# Correlation  between raws of Fij
MatCORi<-cor(t(MatRESij),use="pairwise.complete.obs")
round(MatCORi[1:10,1:10],2)


# Correlation  between raws of Fij
MatCORi<-cor(t(MatRESij),use="pairwise.complete.obs")
round(MatCORi[1:10,1:10],2)


# Step 4.1 : Classication of columns

# 2 groups
X0<-MatCORi
X<-MaxCor(X0,30,0.0001)
par2<-(X[,1]+3)/2
class2i<-data.frame(names(par2),par2)
names(class2i)<-c("codei","par2i")


# 4 groups

X1<-X0[,X[,1]==-1]
XX1<-MaxCor(X1,30,0.0001)
lev1<-10+(XX1[,1]+3)/2

X2<-X0[,X[,1]==1]
XX2<-MaxCor(X2,30,0.0001)
lev2<-20+(XX2[,1]+3)/2

par4<-c(lev1,lev2)

class4i<-data.frame(names(par4),par4)
names(class4i)<-c("codei","par4i")


#  8 groups

X11<-X1[,XX1[,1]==-1]
XX11<-MaxCor(X11,30,0.0001)
lev11<-110+(XX11[,1]+3)/2

X12<-X1[,XX1[,1]==1]
XX12<-MaxCor(X12,30,0.0001)
lev12<-120+(XX12[,1]+3)/2

X21<-X2[,XX2[,1]==-1]
dim(X21)
XX21<-MaxCor(X21,30,0.0001)
lev21<-210+(XX21[,1]+3)/2

X22<-X2[,XX2[,1]==1]
XX22<-MaxCor(X22,30,0.0001)
lev22<-220+(XX22[,1]+3)/2

par8<-c(lev11,lev12,lev21,lev22)

class8i<-data.frame(names(par8),par8)
names(class8i)<-c("codei","par8i")

classi<-merge(class2i,class4i,by="codei")
classi<-merge(classi,class8i, by="codei")
names(classi)<-c("codei","par2i","par4i","par8i")
classi

# Carte
cc <- classi
names(cc)[1]<-"ISO3"
cc$ISO3<-substr(cc$ISO3,1,3)
class(cc)
library(dplyr)
library(sf)
library(mapsf)
cc$par2i<-as.character(cc$par2i)
cc$par4i<-as.character(cc$par4i)
cc$par8i<-as.character(cc$par8i)
map<-st_read("geom/world_209.geojson") 
gra<-st_read("geom/grat30.geojson") 
map<-st_transform(map,st_crs(gra))

map<-merge(map,cc, by="ISO3",all.x=T,all.y=F)
mypal<-c("red","pink","orange",'yellow',
         "green4",'lightgreen', "blue",'lightblue')
mf_map(map,type = "typo",var="par8i", pal = mypal)






# Step 5 : Synthesis of results

# 5.1 General results

tabres<-merge(tabres,classi, by="codei")
tabres<-merge(tabres,classj, by="codej")

# 5.2 Interaction
int8 <- tabres %>% group_by(par8i, par8j) %>%
         summarise(Fij = sum(Fij),Eij = sum(ESTij)) %>%
          ungroup() %>%
          mutate(INTij = Fij/Eij) %>%
          select(par8i, par8j, INTij)
int8

int4 <- tabres %>% group_by(par4i, par4j) %>%
  summarise(Fij = sum(Fij),Eij = sum(ESTij)) %>%
  ungroup() %>%
  mutate(INTij = Fij/Eij) %>%
  select(par4i, par4j, INTij)
int4
  