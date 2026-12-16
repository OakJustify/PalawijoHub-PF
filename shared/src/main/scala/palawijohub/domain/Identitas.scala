package palawijohub.domain

/** Pembuat ID berurutan yang dapat dibaca manusia ("PGD-003"). Fungsi murni
  * supaya aturan penomoran dapat diuji tanpa basis data.
  */
object Identitas:

  def berikutnya(prefix: String, terpakai: List[String]): String =
    val angka = terpakai.flatMap { teks =>
      val awalan = prefix + "-"
      if teks.startsWith(awalan) then teks.substring(awalan.length).toIntOption else None
    }
    f"$prefix-${angka.maxOption.getOrElse(0) + 1}%03d"

  def idLot(lots: List[Lot]): String =
    berikutnya("LOT", lots.map(_.id))

  def idPengadaan(pengadaan: List[Pengadaan]): String =
    berikutnya("PGD", pengadaan.map(_.id))

  def idPesanan(pesanan: List[Pesanan]): String =
    berikutnya("PSN", pesanan.map(_.id))

  def idMutasiBerikutnya(mutasi: List[MutasiStok], offset: Int = 0): Long =
    mutasi.map(_.id).maxOption.getOrElse(0L) + 1L + offset
