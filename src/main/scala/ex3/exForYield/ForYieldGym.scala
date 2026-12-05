package ex3.exForYield

case class Prodotto(nome: String, categoria: String, prezzo: Double, disponibile: Boolean)
case class Ordine(id: Int, cliente: String, prodotti: List[Prodotto])
case class Utente(username: String, tier: Option[String])

object ForYieldGym:

  val catalogo: List[Prodotto] = List(
    Prodotto("Mouse", "Accessori", 35.0, true),
    Prodotto("Tastiera", "Tech", 70.0, true),
    Prodotto("Monitor", "Tech", 250.0, true),
    Prodotto("Cuffie", "Tech", 60.0, false),
    Prodotto("Tappetino", "Accessori", 15.0, true),
    Prodotto("Libro Scala 3", "Libri", 45.0, true),
    Prodotto("Webcam", "Accessori", 55.0, false)
  )

  val ordini: List[Ordine] = List(
    Ordine(1, "Anna", List(catalogo(0), catalogo(1))),
    Ordine(2, "Luca", List(catalogo(2), catalogo(5)))
  )

  val utenti: Map[String, Utente] = Map(
    "anna" -> Utente("anna", Some("VIP")),
    "luca" -> Utente("luca", None),
    "sara" -> Utente("sara", Some("Ospite"))
  )

  val scontiTier: Map[String, Double] = Map(
    "VIP" -> 0.20,
    "Studente" -> 0.10
  )

  /*
  Obiettivo: genera tutte le triple (nomeTech, nomeAccessorio, prezzoBundle) combinando un
   prodotto di categoria "Tech" con uno di categoria "Accessori", entrambi disponibili, tali
   che la somma dei prezzi scontata del 10% (moltiplicata per 0.9) sia strettamente inferiore
   a 100.0.
   */
  // SFIDA 1
  def bundleEconomici(): List[(String, String, Double)] =
    for
      prodottoTech <- catalogo
      if prodottoTech.disponibile && prodottoTech.categoria == "Tech"
      prodottoAccessorio <- catalogo
      if prodottoAccessorio.disponibile && prodottoAccessorio.categoria == "Accessorio"
      prezzoScontato = (prodottoAccessorio.prezzo + prodottoTech.prezzo) * 0.9
      if prezzoScontato < 100

    yield (prodottoTech.nome, prodottoAccessorio.nome, prezzoScontato)

  /*
  Obiettivo: scorri ordini e i relativi prodotti, restituendo una lista di stringhe nel formato
  "Anna ha comprato Tastiera" solo per i prodotti con prezzo maggiore o uguale a 50.0.
   */
  // SFIDA 2
  def venditeImportanti(): List[String] =
    for
      Ordine(_, utente, listProd) <- ordini
      prodottoOrdine <- listProd
      if prodottoOrdine.prezzo >= 50
      log = s"$utente" + " ha comprato " + s"${prodottoOrdine.nome}"

    yield log

  /*
  Obiettivo: dato uno username e un prezzoBase, cerca l'utente nella mappa utenti con .get(username),
  estrai il suo tier, cerca la percentuale di sconto in scontiTier.get(tier) e restituisci il prezzo
  scontato (prezzoBase * (1 - sconto)). Se manca l'utente, manca il tier o il tier non ha sconti, deve
  restituire automaticamente None.
   */
  // SFIDA 3
  def calcolaPrezzoFinale(username: String, prezzoBase: Double): Option[Double] =

    for
      utente <- utenti.get(username)
      tier <- utente.tier
      sconto <- scontiTier.get(tier)
      finalPrice = prezzoBase - (prezzoBase * sconto)
    yield finalPrice

  /*
  Obiettivo: dato un Set[String] di categorie richieste, restituisci il Set[String] con i nomi di tutti
  i prodotti disponibili che appartengono a quelle categorie — senza usare .toSet alla fine.
   */
  // SFIDA 4
  def nomiDisponibiliPerCategorie(categorie: Set[String]): Set[String] =
    for
      categoria <- categorie
      Prodotto(nomeProd, catProd, _, disponibile) <- catalogo
      if catProd == categoria && disponibile
    yield nomeProd

@main def testForYield(): Unit =
  import ForYieldGym.*

  println("1) " + bundleEconomici())
  // Atteso: List((Tastiera,Mouse,94.5), (Tastiera,Tappetino,76.5))

  println("2) " + venditeImportanti())
  // Atteso: List(Anna ha comprato Tastiera, Luca ha comprato Monitor)

  println("3a) " + calcolaPrezzoFinale("anna", 100.0)) // Atteso: Some(80.0)
  println("3b) " + calcolaPrezzoFinale("luca", 100.0)) // Atteso: None
  println("3c) " + calcolaPrezzoFinale("sara", 100.0)) // Atteso: None
  println("3d) " + calcolaPrezzoFinale("mario", 100.0)) // Atteso: None

  println("4) " + nomiDisponibiliPerCategorie(Set("Tech", "Libri")))
// Atteso: Set(Tastiera, Monitor, Libro Scala 3)