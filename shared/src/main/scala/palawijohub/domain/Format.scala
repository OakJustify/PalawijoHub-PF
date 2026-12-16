package palawijohub.domain

/** Pemformat angka murni: titik ribuan, koma desimal, mengikuti wireframe
  * ("Rp9.463.125", "4.719,6", "250,0"). Tidak memakai locale agar hasil di
  * JVM dan peramban selalu sama.
  */
object Format:

  private val namaBulan = List(
    "Januari", "Februari", "Maret", "April", "Mei", "Juni",
    "Juli", "Agustus", "September", "Oktober", "November", "Desember"
  )

  private def kelompok(nilai: Long): String =
    nilai.toString.reverse.grouped(3).mkString(".").reverse

  private def pecah(nilai: Double): (Long, Int) =
    val absolut = math.abs(nilai)
    val utuh = math.floor(absolut).toLong
    val sisa = math.round((absolut - utuh) * 10.0).toInt % 10
    (utuh, sisa)

  /** "100", "4.719,6", "1.250" — desimal hanya muncul bila perlu. */
  def angka(nilai: Double): String =
    val dibulatkan = math.round(nilai * 10.0) / 10.0
    val (utuh, sisa) = pecah(dibulatkan)
    val tanda = if dibulatkan < 0 then "-" else ""
    if sisa == 0 then s"$tanda${kelompok(utuh)}" else s"$tanda${kelompok(utuh)},$sisa"

  /** Stok selalu satu angka desimal: "250,0". */
  def stok(nilai: Double): String =
    val dibulatkan = math.round(nilai * 10.0) / 10.0
    val (utuh, sisa) = pecah(dibulatkan)
    val tanda = if dibulatkan < 0 then "-" else ""
    s"$tanda${kelompok(utuh)},$sisa"

  /** Angka untuk atribut input: tanpa pemisah ribuan, titik desimal. */
  def input(nilai: Double): String =
    if nilai.isWhole then nilai.toLong.toString else nilai.toString

  def rupiah(nilai: Double): String =
    val bulat = math.round(nilai)
    val tanda = if bulat < 0 then "-" else ""
    s"${tanda}Rp${kelompok(math.abs(bulat))}"

  /** "12,5%" */
  def persen(nilai: Double): String = s"${angka(nilai)}%"

  /** "2026-10-05" -> "05-10" */
  def tanggalPendek(iso: String): String =
    if iso.length >= 10 then s"${iso.substring(8, 10)}-${iso.substring(5, 7)}" else iso

  /** "2026-10-05" -> "5 Oktober 2026" */
  def tanggalIndonesia(iso: String): String =
    if iso.length < 10 then iso
    else
      val tahun = iso.substring(0, 4)
      val bulan = iso.substring(5, 7).toIntOption.getOrElse(0)
      val hari = iso.substring(8, 10).toIntOption.getOrElse(0)
      val nama = if bulan >= 1 && bulan <= 12 then namaBulan(bulan - 1) else iso.substring(5, 7)
      s"$hari $nama $tahun"
