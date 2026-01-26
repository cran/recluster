\name{biodecrypt}
\alias{biodecrypt}
\title{
An algorithm to attribute unidentified occurrence data based on a subset of identified 
records
}
\description{
biodecrypt uses the ahull function from the alphahull package to construct concave hulls with taxon-specific concavity (alpha) values. This function can also exclude marine or terrestrial areas from the analysis based on a SpatialPolygonsDataFrame representing the area of interest.

The main inputs are:
i) a matrix of longitude and latitude coordinates (decimal degrees, WGS84) for all occurrence records;
ii) a vector indicating the species membership of each record, in the same order as the matrix (values 1, 2, …, n for known species and 0 for records to be assigned).

Using spatial coordinates, the set of identified records, and the corresponding alpha values, biodecrypt computes a concave hull for each species based on known occurrences. The function then attempts to assign unknown records to their most likely species by comparing hull location, geometry, and the spatial position of occurrence data (see details).

}
\usage{
biodecrypt(mat, id, alpha = NULL, ratio = 2.5, buffer = 90000, polygon=NULL, 
checkdist = T, minimum = 7, plot=F, map = NULL, xlim = NULL, ylim = NULL, main = NULL)
}
\arguments{
  \item{mat}{
A matrix for longitude and latitude (in decimal degrees) for all records.
}
   \item{id}{
A vector indicating species membership of each record (in the same order of mat). 
Identified records are indicated with 1,2..n, unidentified records with 0.
}
   \item{alpha}{
A vector indicating an initial alpha value for each species. If NULL, the default value 
of 8 for all species is used.
}
   \item{ratio}{
The minimum ratio between the distance from the second distant hull compared to the 
closest hull to allow attribution. Default 2.5 times.
}
   \item{buffer}{
A distance buffer from hulls (metres).
}
   \item{polygon}{
A SpatialPolygonsDataFrame with area of interests (ground or sea). Typically obtained from Natural Earth 
(https://www.naturalearthdata.com/). 
If NULL no removal is applied
}
   \item{checkdist}{
Logical, if TRUE cases attributed to a given species based on relative distance from 
hulls but closer to an identified record of another species are not attributed. 
}
   \item{minimum}{
The minimum number of specimens required to build alpha hulls. If the number of 
identified specimens is lower, convex hulls are calculated to improve procedure stability. 
}
\item{map}{
A map to be plotted during the procedure to show the separation progress. 
}
\item{plot}{
Flag to FALSE is plotting the result is not required
}
\item{xlim}{
Longitude boudaries for the map. 
}
\item{ylim}{
latitude boudaries for the map. 
}
\item{main}{
The name to be plotted on the graph
}
}
\details{
Once species-specific hulls are constructed using the distribution of known records, each unidentified record may fall into one of the following situations: (i) inside more than one hull, (ii) inside a single hull, or (iii) outside all hulls.

Unidentified records falling inside more than one hull cannot be unambiguously assigned to a species. In this case, no attribution is performed, and only a priori identified records belonging to hull intersection areas are retained as identified in the final output.

Unidentified records falling inside a single hull are attributed to that species only if their minimum distance to any other hull is greater than a user-defined buffer value. Records falling within the buffer distance of another hull are not attributed.

Unidentified records falling outside all hulls are attributed to the nearest hull if both of the following conditions are met: (i) the distance to the second-nearest hull is greater than the buffer value, and (ii) the ratio between the distance to the second-nearest hull and the distance to the nearest hull exceeds a user-defined threshold.

As described above, record attribution is primarily based on distances to species hulls. However, biodecrypt also provides an optional check to verify whether records attributed to a species based on hull distances are actually closer to an identified record of another species. Such cases may occasionally occur; when this option is enabled (default), these records are not attributed to any species.

In general, alpha values lower than 5 tend to produce small and fragmented hulls with low predictive power. Additionally, depending on the spatial configuration of occurrence data, low alpha values may result in no hull being generated. In such cases, biodecrypt automatically increases alpha to the minimum value for which a hull can be constructed. The final alpha values used are stored in the alphaused vector.
}
\value{
\item{type}{
"sep" an argument to be passed to biodecrypt.plot.
 }
\item{areas}{
The areas of hulls for all the species (in km squares).
 }
\item{intersections}{
The areas of intersections among hulls for each pair of species.
 }
\item{sympatry}{
The fraction of the overlap area compared to the total area of the two hulls.
 }
\item{NUR}{
The percentage of Non-attributed Unidentified Records (NUR).
 }
\item{table}{
The result table with Longitude and Latitude for each occurrence datum, its id after 
the biodecrypt procedure (id2, the result of the procedure) and its initial id (id).
 }
\item{hulls}{
The hulls in sf format.
 }
\item{hullspl}{
The hulls in alphahull format.
 }
\item{alphaused}{
The values of alpha used fopr each species (see details).
 }
}
\references{
Platania L. et al.
Assigning occurrence data to cryptic taxa improves climatic niche assessments: 
biodecrypt, a new tool tested on European butterflies. Glocal Ecology and Biogeography 
(2020)
}
\author{
Leonardo Dapporto
}
\examples{

n1<-7
n2<-7
mat<-rbind(cbind(rnorm(n = n1, mean = 1, sd = 2),rnorm(n = n1, mean = 40, sd = 2)),
cbind(rnorm(n = n2, mean = 7, sd = 2),rnorm(n = n2, mean = 45, sd = 2)))

id<-c(rep(1,n1),rep(2,n2))
id[sample(c(1:(n1+n2)))[1:round((n1+n2)/4,0)]]<-0


# Make the separation with custom parameters
attribution<-biodecrypt(mat,id, alpha=c(10,10))

#plot the results
plot(mat,type="n")
biodecrypt.plot(attribution)

#Group plots into pies
biodecrypt.plot(attribution, square=2, minsize=0.5)


# Make the separation with custom parameters
# With a lower fraction values the first hull (alpha equal to 1) can become more 
#concave. Excluded dots works as a punctiform sub-hull in the attribution. 
attribution<-biodecrypt(mat,id, alpha=c(1,5), buffer=20, ratio=2, minimum=5)

#plot the results
plot(mat,type="n")
biodecrypt.plot(attribution)

}	
\keyword{record attribution}
