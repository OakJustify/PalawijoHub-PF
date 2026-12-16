package palawijohub.domain

import scala.annotation.tailrec

/** Modul Penjualan (F3): validasi atomik, pemeriksaan ketersediaan, alokasi
  * FIFO, diskon volume, laba bersih, jalur Menunggu Pengadaan, pemrosesan
  * pesanan oleh admin, pembatalan, dan daftar kekurangan.
  */
object SalesLogic:

  /** Satu aturan diskon menyimpan fungsinya sendiri: fungsi sebagai nilai
    * sekaligus hasil higher-order function `buatDiskonVolume`.
    */
  final case class AturanDiskon(
      ambangKg: Double,
      persen: Double,
      label: String,
      terapkan: (Double, Double) => Double
  )

  /** Pabrik fungsi diskon: mengembalikan fungsi, bukan angka. */
  def buatDiskonVolume(ambangKg: Double, persen: Double): (Double, Double) => Double =
    (subtotal, totalKg) => if totalKg >= ambangKg then subtotal * persen / 100.0 else 0.0

  val tabelDiskon: List[AturanDiskon] = List(
    AturanDiskon(250.0, 10.0, "\u2265250 kg, 10%", buatDiskonVolume(250.0, 10.0)),
    AturanDiskon(100.0, 5.0, "\u2265100 kg, 5%", buatDiskonVolume(100.0, 5.0)),
    AturanDiskon(50.0, 2.0, "\u226550 kg, 2%", buatDiskonVolume(50.0, 2.0))
  )

  def aturanBerlaku(totalKg: Double): Option[AturanDiskon] =
    tabelDiskon.find(aturan => totalKg >= aturan.ambangKg)

  def hitungDiskonVolume(subtotal: Double, totalKg: Double): Double =
    aturanBerlaku(totalKg).map(aturan => aturan.terapkan(subtotal, totalKg)).getOrElse(0.0)

  def hitungSubtotal(items: List[ItemPesanan]): (Double, Double) =
    items.foldLeft((0.0, 0.0)) { case ((subtotal, berat), item) =>
      (subtotal + item.qtyKg * item.hargaPerKg, berat + item.qtyKg)
    }

  def hitungLaba(subtotal: Double, diskon: Double, hppTotal: Double, biayaKemasan: Double): Double =
    subtotal - diskon - hppTotal - biayaKemasan

  def hppTertimbang(alokasi: List[Alokasi]): Double =
    val totalKg = alokasi.foldLeft(0.0)((total, a) => total + a.qtyKg)
    if totalKg <= 0.0 then 0.0
    else alokasi.foldLeft(0.0)((total, a) => total + a.qtyKg * a.hppPerKg) / totalKg

  /** Gabungkan item sejenis agar validasi melihat total permintaan satu
    * komoditas. `foldLeft` menjaga urutan kemunculan pertama.
    */
  def gabungItemSejenis(items: List[ItemPesanan]): List[ItemPesanan] =
    items.foldLeft(List.empty[ItemPesanan]) { (hasil, item) =>
      val posisi = hasil.indexWhere(_.komoditasId == item.komoditasId)
      if posisi < 0 then hasil :+ item
      else hasil.updated(posisi, hasil(posisi).copy(qtyKg = hasil(posisi).qtyKg + item.qtyKg))
    }

  /** Keranjang adalah nilai: item sejenis digabung, harga diambil dari
    * katalog. UI hanya memanggil fungsi ini agar transisi antarmuka bebas
    * dari logika bisnis.
    */
  def tambahKeKeranjang(
      keranjang: List[ItemPesanan],
      komoditas: Komoditas,
      qtyKg: Double
  ): Either[GalatDomain, List[ItemPesanan]] =
    if !Validasi.angkaPositif(qtyKg) then
      Left(GalatDomain.Validasi("Jumlah harus berupa angka lebih dari 0 kg."))
    else
      Right(
        keranjang.indexWhere(_.komoditasId == komoditas.id) match
          case -1 => keranjang :+ ItemPesanan(komoditas.id, qtyKg, komoditas.hargaJualPerKg, 0.0)
          case posisi =>
            val lama = keranjang(posisi)
            keranjang.updated(posisi, lama.copy(qtyKg = lama.qtyKg + qtyKg))
      )

  /** Validasi atomik: bila satu item kurang, seluruh pesanan ditolak. */
  def validasiSemuaItem(
      items: List[ItemPesanan],
      ringkasan: List[RingkasanStok]
  ): Either[GalatDomain, List[ItemPesanan]] =
    val digabung = gabungItemSejenis(items)
    val stokPerKomoditas = ringkasan.map(baris => baris.komoditas.id -> baris).toMap

    @tailrec
    def periksa(sisa: List[ItemPesanan]): Either[GalatDomain, List[ItemPesanan]] =
      sisa match
        case Nil => Right(digabung)
        case item :: ekor =>
          stokPerKomoditas.get(item.komoditasId) match
            case None =>
              Left(GalatDomain.TidakDitemukan(s"Komoditas ${item.komoditasId} tidak ada pada katalog."))
            case Some(_) if !Validasi.angkaPositif(item.qtyKg) =>
              Left(GalatDomain.Validasi("Jumlah setiap item harus berupa angka lebih dari 0 kg."))
            case Some(baris) if item.qtyKg > baris.stokKg =>
              Left(
                GalatDomain.Validasi(
                  s"Stok ${baris.komoditas.nama} ${Format.angka(baris.stokKg)} kg, " +
                    s"permintaan ${Format.angka(item.qtyKg)} kg - pesanan ditolak (atomik)."
                )
              )
            case Some(_) => periksa(ekor)

    periksa(digabung)

  /** Daftar kekurangan per komoditas dari item yang sudah digabung. Item
    * dengan stok mencukupi tidak masuk daftar; komoditas tak dikenal dianggap
    * tidak tersedia sama sekali.
    */
  def periksaKetersediaan(
      items: List[ItemPesanan],
      ringkasan: List[RingkasanStok]
  ): List[KekuranganItem] =
    val stok = ringkasan.map(baris => baris.komoditas.id -> baris).toMap
    gabungItemSejenis(items).flatMap { item =>
      stok.get(item.komoditasId) match
        case None =>
          List(KekuranganItem(item.komoditasId, item.komoditasId, item.qtyKg, 0.0, item.qtyKg))
        case Some(baris) =>
          val kurang = item.qtyKg - baris.stokKg
          if kurang > 1e-9 then
            List(
              KekuranganItem(
                komoditasId = item.komoditasId,
                nama = baris.komoditas.nama,
                dimintaKg = item.qtyKg,
                tersediaKg = baris.stokKg,
                kekuranganKg = kurang
              )
            )
          else Nil
    }

  /** Daftar kekurangan admin: kebutuhan seluruh pesanan Menunggu Pengadaan
    * per komoditas dikurangi stok tersedia, diurutkan dari yang paling kurang.
    */
  def hitungKekurangan(state: AppState): List[KekuranganItem] =
    val ringkasan = InventoryLogic.ringkasStok(state.komoditas, state.lots)
    val stok = ringkasan.map(baris => baris.komoditas.id -> baris).toMap
    state.pesanan
      .filter(_.status == StatusPesanan.MenungguPengadaan)
      .flatMap(_.items)
      .groupBy(_.komoditasId)
      .toList
      .flatMap { case (komoditasId, items) =>
        val diminta = items.foldLeft(0.0)((total, item) => total + item.qtyKg)
        val tersedia = stok.get(komoditasId).map(_.stokKg).getOrElse(0.0)
        val kurang = diminta - tersedia
        if kurang > 1e-9 then
          List(
            KekuranganItem(
              komoditasId = komoditasId,
              nama = stok.get(komoditasId).map(_.komoditas.nama).getOrElse(komoditasId),
              dimintaKg = diminta,
              tersediaKg = tersedia,
              kekuranganKg = kurang
            )
          )
        else Nil
      }
      .sortBy(item => -item.kekuranganKg)

  /** Tail recursion FIFO: lot terlama diambil lebih dulu, dan lot yang sudah
    * dikurangi tidak dapat terpakai lagi pada langkah berikutnya.
    */
  @tailrec
  def alokasiFifo(
      lots: List[Lot],
      komoditasId: String,
      qty: Double,
      akumulasi: List[Alokasi] = Nil
  ): Either[GalatDomain, List[Alokasi]] =
    if qty <= 1e-9 then Right(akumulasi.reverse)
    else
      InventoryLogic.lotAktifFifo(lots, komoditasId) match
        case Nil =>
          Left(GalatDomain.Validasi("Stok tidak mencukupi untuk alokasi FIFO."))
        case lot :: _ =>
          val ambil = math.min(lot.sisaKg, qty)
          val lotsBerikutnya = lots.map { l =>
            if l.id == lot.id then l.copy(sisaKg = l.sisaKg - ambil) else l
          }
          alokasiFifo(
            lotsBerikutnya,
            komoditasId,
            qty - ambil,
            Alokasi(lot.id, ambil, lot.hppPerKg) :: akumulasi
          )

  /** foldLeft antar item agar alokasi satu item mengurangi stok untuk item
    * berikutnya, termasuk bila dua baris berkomoditas sama.
    */
  def alokasiSemua(
      lots: List[Lot],
      items: List[ItemPesanan]
  ): Either[GalatDomain, List[(ItemPesanan, List[Alokasi])]] =
    val awal: Either[GalatDomain, (List[Lot], List[(ItemPesanan, List[Alokasi])])] =
      Right((lots, List.empty))
    items
      .foldLeft(awal) {
        case (Left(galat), _) => Left(galat)
        case (Right((sisaLots, terkumpul)), item) =>
          for
            alokasi <- alokasiFifo(sisaLots, item.komoditasId, item.qtyKg)
            lotsBaru = kurangiStok(sisaLots, alokasi)
          yield (lotsBaru, terkumpul :+ (item.copy(hppPerKg = hppTertimbang(alokasi)), alokasi))
      }
      .map(_._2)

  def kurangiStok(lots: List[Lot], alokasi: List[Alokasi]): List[Lot] =
    val terpakai = alokasi.groupBy(_.lotId).map { case (lotId, daftar) =>
      lotId -> daftar.map(_.qtyKg).sum
    }
    lots.map { lot =>
      terpakai.get(lot.id) match
        case Some(ambil) => lot.copy(sisaKg = math.max(0.0, lot.sisaKg - ambil))
        case None        => lot
    }

  private def validasiNamaToko(nama: String): Either[GalatDomain, String] =
    val bersih = nama.trim
    if bersih.isEmpty then Left(GalatDomain.Validasi("Nama toko wajib diisi."))
    else if bersih.length > 80 then Left(GalatDomain.Validasi("Nama toko maksimal 80 karakter."))
    else Right(bersih)

  private def mutasiKeluar(
      state: AppState,
      tanggal: String,
      pesananId: String,
      hasil: List[(ItemPesanan, List[Alokasi])]
  ): List[MutasiStok] =
    hasil
      .flatMap { case (item, alokasi) => alokasi.map(a => (item.komoditasId, a)) }
      .zipWithIndex
      .map { case ((komoditasId, alokasi), index) =>
        MutasiStok(
          id = Identitas.idMutasiBerikutnya(state.mutasi, index),
          tanggal = tanggal,
          jenis = JenisMutasi.Keluar,
          komoditasId = komoditasId,
          lotId = alokasi.lotId,
          qtyKg = alokasi.qtyKg,
          referensi = pesananId
        )
      }

  /** Checkout dengan stok cukup: alokasi FIFO, pemotongan stok, perhitungan
    * diskon/karung/HPP/laba, dan status Menunggu — semuanya pada state baru.
    */
  def buatPesanan(
      state: AppState,
      userId: Long,
      namaToko: String,
      items: List[ItemPesanan],
      tanggal: String
  ): Either[GalatDomain, (AppState, Pesanan)] =
    validasiNamaToko(namaToko).flatMap { nama =>
      validasiSemuaItem(items, InventoryLogic.ringkasStok(state.komoditas, state.lots)).flatMap {
        tervalidasi =>
          alokasiSemua(state.lots, tervalidasi).map { hasil =>
            val itemsFinal = hasil.map(_._1)
            val lotsBaru = hasil.foldLeft(state.lots) { case (acc, (_, alokasi)) =>
              kurangiStok(acc, alokasi)
            }
            val (subtotal, totalKg) = hitungSubtotal(itemsFinal)
            val diskon = hitungDiskonVolume(subtotal, totalKg)
            val kemasan = PackingLogic.kemasanPesanan(itemsFinal, state.pengaturan.kapasitasKarung)
            val biayaKemasan = PackingLogic.biayaKemasan(kemasan, state.pengaturan.biayaKarung)
            val hppTotal = itemsFinal.foldLeft(0.0)((total, item) => total + item.qtyKg * item.hppPerKg)
            val pesanan = Pesanan(
              id = Identitas.idPesanan(state.pesanan),
              tanggal = tanggal,
              userId = userId,
              pelanggan = nama,
              items = itemsFinal,
              kemasan = kemasan,
              status = StatusPesanan.Menunggu,
              subtotal = subtotal,
              diskon = diskon,
              biayaKemasan = biayaKemasan,
              laba = hitungLaba(subtotal, diskon, hppTotal, biayaKemasan)
            )
            val stateBaru = state.copy(
              lots = lotsBaru,
              pesanan = state.pesanan :+ pesanan,
              mutasi = state.mutasi ++ mutasiKeluar(state, tanggal, pesanan.id, hasil)
            )
            (stateBaru, pesanan)
          }
      }
    }

  /** Validasi dasar jalur tunggu: komoditas harus dikenal dan jumlah
    * positif, tetapi stok yang kurang TIDAK menolak pesanan (artikel 4.5:
    * pesanan disimpan sebagai Menunggu Pengadaan).
    */
  private def validasiMenunggu(
      items: List[ItemPesanan],
      komoditas: List[Komoditas]
  ): Either[GalatDomain, List[ItemPesanan]] =
    val digabung = gabungItemSejenis(items)
    val dikenal = komoditas.map(_.id).toSet

    @tailrec
    def periksa(sisa: List[ItemPesanan]): Either[GalatDomain, List[ItemPesanan]] =
      sisa match
        case Nil => Right(digabung)
        case item :: ekor =>
          if !dikenal.contains(item.komoditasId) then
            Left(GalatDomain.TidakDitemukan(s"Komoditas ${item.komoditasId} tidak ada pada katalog."))
          else if !Validasi.angkaPositif(item.qtyKg) then
            Left(GalatDomain.Validasi("Jumlah setiap item harus berupa angka lebih dari 0 kg."))
          else periksa(ekor)

    periksa(digabung)

  /** Checkout dengan stok kurang dan kebijakan tunggu: pesanan disimpan
    * berstatus Menunggu Pengadaan dengan harga satuan dan diskon yang sudah
    * ditetapkan, tetapi stok belum dipotong dan HPP serta laba belum dihitung.
    */
  def buatPesananMenunggu(
      state: AppState,
      userId: Long,
      namaToko: String,
      items: List[ItemPesanan],
      tanggal: String
  ): Either[GalatDomain, Pesanan] =
    validasiNamaToko(namaToko).flatMap { nama =>
      validasiMenunggu(items, state.komoditas).map { tervalidasi =>
          val (subtotal, totalKg) = hitungSubtotal(tervalidasi)
          val diskon = hitungDiskonVolume(subtotal, totalKg)
          val kemasan = PackingLogic.kemasanPesanan(tervalidasi, state.pengaturan.kapasitasKarung)
          val biayaKemasan = PackingLogic.biayaKemasan(kemasan, state.pengaturan.biayaKarung)
          Pesanan(
            id = Identitas.idPesanan(state.pesanan),
            tanggal = tanggal,
            userId = userId,
            pelanggan = nama,
            items = tervalidasi,
            kemasan = kemasan,
            status = StatusPesanan.MenungguPengadaan,
            subtotal = subtotal,
            diskon = diskon,
            biayaKemasan = biayaKemasan,
            laba = 0.0
          )
      }
    }

  /** Proses pesanan Menunggu Pengadaan (admin): validasi atomik diulang; bila
    * stok masih kurang tidak ada data yang berubah, bila cukup alokasi FIFO
    * dan perhitungan dijalankan seperti jalur langsung.
    */
  def prosesPesanan(state: AppState, pesananId: String, tanggal: String): Either[GalatDomain, (AppState, Pesanan)] =
    state.pesanan.find(_.id == pesananId) match
      case None => Left(GalatDomain.TidakDitemukan("Pesanan tidak ditemukan."))
      case Some(pesanan) if pesanan.status != StatusPesanan.MenungguPengadaan =>
        Left(
          GalatDomain.Konflik(
            s"Hanya pesanan berstatus Menunggu Pengadaan yang dapat diproses (status kini ${pesanan.status})."
          )
        )
      case Some(pesanan) =>
        val kekurangan = periksaKetersediaan(
          pesanan.items,
          InventoryLogic.ringkasStok(state.komoditas, state.lots)
        )
        if kekurangan.nonEmpty then
          val rincian = kekurangan
            .map(k => s"${k.nama} kurang ${Format.angka(k.kekuranganKg)} kg")
            .mkString(", ")
          Left(GalatDomain.Konflik(s"Stok belum cukup untuk diproses: $rincian. Catat pengadaan dahulu."))
        else
          alokasiSemua(state.lots, pesanan.items).map { hasil =>
            val itemsFinal = hasil.map(_._1)
            val lotsBaru = hasil.foldLeft(state.lots) { case (acc, (_, alokasi)) =>
              kurangiStok(acc, alokasi)
            }
            val hppTotal = itemsFinal.foldLeft(0.0)((total, item) => total + item.qtyKg * item.hppPerKg)
            val laba = hitungLaba(pesanan.subtotal, pesanan.diskon, hppTotal, pesanan.biayaKemasan)
            val pesananBaru =
              pesanan.copy(items = itemsFinal, status = StatusPesanan.Menunggu, laba = laba)
            val stateBaru = state.copy(
              lots = lotsBaru,
              pesanan = state.pesanan.map(p => if p.id == pesananId then pesananBaru else p),
              // Mutasi keluar bertanggal saat proses, bukan tanggal pesanan dibuat.
              mutasi = state.mutasi ++ mutasiKeluar(state, tanggal, pesanan.id, hasil)
            )
            (stateBaru, pesananBaru)
          }

  /** Pembatalan hanya untuk pesanan Menunggu Pengadaan, oleh pemilik pesanan
    * atau admin. Pesanan yang stoknya sudah dipotong tidak dapat dibatalkan.
    */
  def batalkanPesanan(pesanan: Pesanan, peminta: Pengguna): Either[GalatDomain, Pesanan] =
    val berhak = peminta.peran == Peran.Admin || peminta.id == pesanan.userId
    if !berhak then Left(GalatDomain.Dilarang("Anda hanya dapat membatalkan pesanan milik Anda sendiri."))
    else if pesanan.status != StatusPesanan.MenungguPengadaan then
      Left(
        GalatDomain.Konflik(
          "Hanya pesanan Menunggu Pengadaan yang dapat dibatalkan karena stok sudah dipotong."
        )
      )
    else Right(pesanan.copy(status = StatusPesanan.Dibatalkan))
