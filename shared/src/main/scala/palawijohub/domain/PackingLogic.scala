package palawijohub.domain

import scala.annotation.tailrec

/** Modul Pengemasan (F4): kebutuhan karung per item, biaya, pengaturan
  * kemasan, dan alur status pesanan.
  */
object PackingLogic:

  /** Guard kapasitas > 0 mencegah rekursi tanpa henti. */
  @tailrec
  def alokasiKarung(totalKg: Double, kapasitas: Double, penuh: Int = 0): (Int, Double) =
    if !(kapasitas > 0.0) then (0, totalKg)
    else if totalKg <= 1e-9 then (penuh, 0.0)
    else if totalKg >= kapasitas then alokasiKarung(totalKg - kapasitas, kapasitas, penuh + 1)
    else (penuh, totalKg)

  def jumlahKarung(penuh: Int, sisaKg: Double): Int =
    if sisaKg > 1e-9 then penuh + 1 else penuh

  def karungPenuh(kemasan: Kemasan): Int =
    if kemasan.sisaKg > 1e-9 then math.max(0, kemasan.jumlahKarung - 1) else kemasan.jumlahKarung

  def kemasanPesanan(items: List[ItemPesanan], kapasitas: Double): List[Kemasan] =
    items.map { item =>
      val (penuh, sisa) = alokasiKarung(item.qtyKg, kapasitas)
      Kemasan(item.komoditasId, jumlahKarung(penuh, sisa), sisa)
    }

  def biayaKemasan(kemasan: List[Kemasan], biayaPerKarung: Double): Double =
    kemasan.map(_.jumlahKarung).sum * biayaPerKarung

  def totalBerat(pesanan: Pesanan): Double =
    pesanan.items.foldLeft(0.0)((total, item) => total + item.qtyKg)

  def validasiPengaturan(kapasitasKarung: Double, biayaKarung: Double): Either[GalatDomain, Pengaturan] =
    if !Validasi.angkaPositif(kapasitasKarung) then
      Left(GalatDomain.Validasi("Kapasitas karung harus berupa angka lebih dari 0 kg."))
    else if !Validasi.angkaTakNegatif(biayaKarung) then
      Left(GalatDomain.Validasi("Biaya karung tidak boleh negatif."))
    else Right(Pengaturan(kapasitasKarung, biayaKarung))

  /** Alur status hanya maju satu langkah: Menunggu -> Dikemas -> Selesai. */
  def majukanStatus(pesanan: Pesanan, baru: StatusPesanan): Either[GalatDomain, Pesanan] =
    (pesanan.status, baru) match
      case (StatusPesanan.Menunggu, StatusPesanan.Dikemas) =>
        Right(pesanan.copy(status = baru))
      case (StatusPesanan.Dikemas, StatusPesanan.Selesai) =>
        Right(pesanan.copy(status = baru))
      case (StatusPesanan.Menunggu, StatusPesanan.Selesai) =>
        Left(GalatDomain.Konflik("Pesanan harus ditandai Dikemas sebelum Selesai."))
      case (sama, lain) if sama == lain =>
        Left(GalatDomain.Konflik(s"Pesanan sudah berstatus $sama."))
      case _ =>
        Left(GalatDomain.Konflik(s"Status ${pesanan.status} tidak dapat diubah menjadi $baru."))
