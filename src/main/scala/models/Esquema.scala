package models

/** Esquema de `pi_movies_complete.csv`: 28 columnas, delimitador `;`. */
object Esquema {
  val separador: Char = ';'

  val columnas: List[String] = List(
    "adult", "belongs_to_collection", "budget", "genres", "homepage", "id",
    "imdb_id", "original_language", "original_title", "overview", "popularity",
    "poster_path", "production_companies", "production_countries", "release_date",
    "revenue", "runtime", "spoken_languages", "status", "tagline", "title", "video",
    "vote_average", "vote_count", "keywords", "cast", "crew", "ratings"
  )
}
