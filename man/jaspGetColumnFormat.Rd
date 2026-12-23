\name{jaspGetColumnFormat}
\alias{jaspGetColumnFormat}
\title{jaspGetColumnFormat}
\description{
Returns the per-column format metadata JASP keeps for a column: the ISO 4217
currency code of a currency column and the IANA timezone id of a datetime
column. Both are empty strings when they do not apply (scale, date, nominal
columns, or a column name that does not exist).
}
\usage{
jaspGetColumnFormat(columnName)
}
\arguments{
  \item{columnName}{the name of the column, exactly as it appears in the
  options (the encoded name module code receives is fine, a plain column name
  works too).}
}
\value{
A list with members \code{currencyCode} and \code{timezone}.
}
\details{
Dates arrive as R \code{Date} vectors and datetimes as \code{POSIXct} with the
column's timezone already set, so most analyses never need this function. It is
meant for the cases where the format matters beyond the values themselves, such
as printing amounts with their currency code or labeling a datetime axis with
the timezone it is in.
}
\examples{
\dontrun{
fmt <- jaspGetColumnFormat(options$amount)
if (nzchar(fmt$currencyCode)) currencySymbol <- currencySymbols[fmt$currencyCode]
}
}
