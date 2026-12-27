package kevinlee.newyear.site

/** The facts of the site that both the page (`gen`) and the application (`web`) use. */
object Site {

  /** The title of the form for Google Analytics. The page itself has its title in the language of the visitor. */
  val Title: String = "Send a New Year card"

  /** The public address of the site. `static/public/CNAME` has the same host. */
  val Url: String = "https://new-year.kevinly.dev/"

  /** The source code of the site. */
  val Repository: String = "https://github.com/kevin-lee/new-year"

  /** The id of the loading screen. The page has it from the start, and the application hides it. */
  val LoadingId: String = "loading"

  /** The ids of its texts. The page has them in English, and the application changes them to the language of the visitor. */
  val LoadingTitleId: String = "loading-title"
  val LoadingNoteId: String  = "loading-note"

  /** The global variable of the page with the Measurement IDs of Google Analytics. The page sets it, and the application
    * reads it.
    */
  val MeasurementIds: String = "measurementIds"
}
