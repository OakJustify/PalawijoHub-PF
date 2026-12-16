package palawijohub.domain

/** Pemeriksaan nilai yang dipakai bersama oleh logika dan layanan. */
object Validasi:

  def angkaPositif(nilai: Double): Boolean =
    nilai > 0.0 && !nilai.isNaN && !nilai.isInfinite

  def angkaTakNegatif(nilai: Double): Boolean =
    nilai >= 0.0 && !nilai.isNaN && !nilai.isInfinite

  /** Membaca input angka gaya Indonesia: "12.000" -> 12000, "0,5" -> 0.5,
    * "4800" -> 4800. Titik ribuan diabaikan hanya bila polanya meyakinkan,
    * sehingga "0.500" tetap dibaca 0.5.
    */
  def bacaAngka(teks: String): Option[Double] =
    val bersih = teks.trim.replace(" ", "")
    val normal =
      if bersih.isEmpty then bersih
      else if bersih.contains(",") then bersih.replace(".", "").replace(',', '.')
      else if !bersih.startsWith("0") && bersih.matches("""-?\d{1,3}(\.\d{3})+""") then bersih.replace(".", "")
      else bersih
    normal.toDoubleOption.filter(nilai => !nilai.isNaN && !nilai.isInfinite)
