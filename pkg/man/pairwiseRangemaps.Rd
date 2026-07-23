\name{pairwiseRangemaps}
\alias{pairwiseRangemaps}
\title{
Pairwise intersection (and union) of range maps
}
\description{
This function takes a set of rangemaps and returns a matrix containing the areas of their pairwise intersections; optionally, also their individual areas and/or the areas of their pairwise unions.
}
\usage{
\special{
pairwiseRangemaps(rangemaps, projection = NULL, diag = TRUE, unions = TRUE,
unit = "km", buffer = FALSE, verbosity = 1, Ncpu = 1, nchunks = 1,
subchunks = NULL, filename = paste0(rangemap_matrix_, format(Sys.time(),
"\%Y-\%m-\%d_\%H:\%M:\%S"), ".csv")
}
}
\arguments{
  \item{rangemaps}{
named list of \code{\link[terra:SpatVector]{terra::SpatVector}} polygon layers; or a character vector of filenames (in which case they will be imported with \code{\link[terra:vect]{terra::vect}}), including the extension (e.g. ".shp" or ".gpkg") and the folder paths if not in the working directory.
}
  \item{projection}{
DEPRECATED argument, previously required by function 'PBSmapping::importShapefile', which is now replaced with \code{\link[terra:vect]{terra::vect}}. Ignored with a message if provided. Mind that area computations are now more accurate after the implementation of geodesic algorithms, which account for the curvature of the Earth (see \code{\link[terra:expanse]{terra::expanse}}).
}
  \item{diag}{
logical, whether to fill the diagonal of the resulting matrix with the individual area of each rangemap. The default is TRUE, and it is also automatically set to TRUE (as it is necessary) if unions = TRUE.
}
  \item{unions}{
logical, whether to fill the upper triangle of the resulting matrix with the area of union of each pair of rangemaps. The default is TRUE. It is not as computationally intensive as the intersection, as it is calculated not with spatial but with algebraic operations within the matrix (union = area1 + area2 - intersection).
}
  \item{unit}{
character value to pass to \code{\link[terra:expanse]{terra::expanse}} indicating the unit for the area. Can be "km" (default), "m" or "ha".
}
  \item{buffer}{
(if \code{rangemaps} is a character vector of file names) logical value to pass to \code{\link[terra:makeValid]{terra::makeValid}}. The default is FALSE; try setting it to TRUE if you get topological errors, but see the \code{\link[terra:makeValid]{terra::makeValid}} help file for caveats!
}
  \item{verbosity}{
integer number indicating the amount of progress messages to display.
}
  \item{Ncpu}{
integer indicating the number of CPUs (central processing units) to employ if parallel computing is to be used. The default is 1 CPU, which implies no parallel computing, but you may want to increase this if you have many and/or large rangemaps and your machine has several cores that can be used simultaneously. You can find out the total number of cores in you machine with the \code{\link{detectCores}} function of the \pkg{\link{parallel}} package; a usually wise option is to use all cores except one (i.e., Ncpu = parallel::detectCores()-1).
}
  \item{nchunks}{
either an integer indicating the number of chunks of rows in which to divide the results matrix for calculations, or character "decreasing" to indicate that the matrix should be divided into chunks of decreasing number of rows (as intersections are calculated in the lower triangle, rows further down the matrix have an increasing number of intersections to compute). Note, however, that rangemap size, not rangemap number, is the main determinant of computation time. The default is 1 (no division of the matrix) but, if you have many rangemaps, the process can get clogged. With chunks, each set of rows of the matrix is computed and saved to disk, and the memory is cleaned before the next chunk begins.
}
  \item{subchunks}{
  optional integer vector specifying which chunks to actually calculate. This is useful if a previous, time-consuming run of pairwiseRangemaps was interrupted (e.g. by a power outage) and you want to calculate only the remaining chunks.
}
  \item{filename}{
optional character vector indicating the name of the .csv file to save the resulting matrix to. The default is e.g. "rangemap_matrix_2026-07-23_09:21:05.csv", but with the user's current timestamp. Can be set to NULL for no file.
}
}
\details{
This computation can be intensive and slow, especially if you have many and/or large rangemaps, due to the time needed for pairwise spatial operations between them. You can set nchunks="decreasing" for the matrix to be calculated in parts and the memory cleaned between one part and the next; and, if your computer has more than one core that you can use, you can increase 'Ncpu' to get parallel computing.
}
\value{
This function returns a square matrix containing, in the lower triangle, the area of the pairwise intersections among the input 'rangemaps'; in the diagonal (if diag = TRUE or union = TRUE), the area of each rangemap; and in the upper triangle (if union = TRUE), the area of the pairwise unions among the rangemaps.
}
\references{
Barbosa A.M. & Estrada A. (2016) Calcular corotipos sin dividir el territorio en OGUs: una adaptacion de los indices de similitud para su utilizacion directa sobre areas de distribucion. In: Gomez Zotano J., Arias Garcia J., Olmedo Cobo J.A. & Serrano Montes J.L. (eds.), Avances en Biogeografia. Areas de Distribucion: Entre Puentes y Barreras, pp. 157-163. Editorial Universidad de Granada & Tundra Ediciones, Granada (Spain)
}
\author{
A. Marcia Barbosa
}
\note{
This function previously used the \pkg{PBSmapping} package to import and intersect the rangemaps and to calculate areas. Now it uses the \pkg{terra} package instead. Mind that, following the implementation of geodesic algorithms, area computations are more accurate with unprojected maps, which are now used by default by \code{\link[terra:expanse]{terra::expanse}}. Some differences (for better) can thus arise between the results of the previous version and the current version (from \pkg{fuzzySim} 4.9.4).
}
\seealso{
\code{\link{rangemapSim}}
}
