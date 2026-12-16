package palawijohub.backend

import java.sql.Connection
import palawijohub.domain.*

/** Satu-satunya lapisan yang berbicara SQL. Logika bisnis tetap murni dan
  * menerima/mengembalikan `AppState`; repository hanya menyimpan delta.
  *
  * Penulisan diserialisasi dengan satu lock JVM sehingga dua checkout atau
  * dua pemrosesan bersamaan tidak dapat mengambil stok yang sama.
  */
final class Repository(dbUrl: String):

  private val lock = new Object

  /** SQLite in-memory hilang saat koneksi terakhir ditutup, jadi satu
    * koneksi penjaga dibiarkan terbuka selama proses hidup.
    */
  private val penjaga: Option[Connection] =
    if dbUrl.contains("mode=memory") then Some(Database.koneksi(dbUrl)) else None

  def inisialisasi(): Either[GalatDomain, Unit] =
    val conn = Database.koneksi(dbUrl)
    try
      Database.inisialisasi(conn)
      val stmt = conn.createStatement()
      try stmt.execute("PRAGMA journal_mode = WAL")
      finally stmt.close()
      transaksi { tx =>
        if Database.kosong(tx) then Database.seedDataAwal(tx)
        Database.seedAkun(tx)
        Right(())
      }
    catch
      case e: Throwable =>
        e.printStackTrace()
        Left(GalatDomain.Penyimpanan("Basis data tidak dapat disiapkan."))
    finally conn.close()

  // ---------------------------------------------------------------------------
  // Akun dan sesi
  // ---------------------------------------------------------------------------

  def penggunaDariEmail(email: String): Option[(Pengguna, String)] =
    val conn = Database.koneksi(dbUrl)
    try Database.penggunaDariEmail(conn, email)
    finally conn.close()

  def penggunaDariId(id: Long): Option[Pengguna] =
    val conn = Database.koneksi(dbUrl)
    try Database.penggunaDariId(conn, id)
    finally conn.close()

  def penggunaSemua(): List[Pengguna] =
    val conn = Database.koneksi(dbUrl)
    try Database.penggunaSemua(conn)
    finally conn.close()

  def buatPengguna(email: String, nama: String, sandiHash: String): Either[GalatDomain, Pengguna] =
    transaksi { conn =>
      val bersih = email.trim.toLowerCase
      if Database.penggunaDariEmail(conn, bersih).isDefined then
        Left(GalatDomain.Konflik("Email sudah terdaftar."))
      else Right(Database.penggunaTambah(conn, bersih, nama.trim, Peran.Pengguna, sandiHash))
    }

  /** Membuat sesi dan mengembalikan token mentah (untuk cookie); basis data
    * hanya menyimpan SHA-256 token.
    */
  def buatSesi(userId: Long): String =
    val token = Auth.tokenBaru()
    transaksi { conn =>
      Database.buatSesi(conn, userId, Auth.sha256Hex(token))
      Right(())
    }
    token

  def hapusSesi(token: String): Unit =
    transaksi { conn =>
      Database.hapusSesi(conn, Auth.sha256Hex(token))
      Right(())
    }

  def penggunaDariToken(token: String): Option[Pengguna] =
    val conn = Database.koneksi(dbUrl)
    try Database.penggunaDariTokenHash(conn, Auth.sha256Hex(token))
    finally conn.close()

  // ---------------------------------------------------------------------------
  // Bisnis
  // ---------------------------------------------------------------------------

  def snapshot(): Either[GalatDomain, AppState] =
    val conn = Database.koneksi(dbUrl)
    try Right(Database.muatState(conn))
    catch
      case e: Throwable =>
        e.printStackTrace()
        Left(GalatDomain.Penyimpanan("Data tidak dapat dibaca dari basis data."))
    finally conn.close()

  def checkout(
      userId: Long,
      namaToko: String,
      items: List[Api.ItemPermintaan],
      kebijakan: String,
      tanggal: String
  ): Either[GalatDomain, Api.CheckoutResponse] =
    transaksi { conn =>
      val state = Database.muatState(conn)
      if items.isEmpty then
        Left(GalatDomain.Validasi("Keranjang masih kosong: tambahkan minimal satu item."))
      else if kebijakan != "ask" && kebijakan != "wait" then
        Left(GalatDomain.Validasi("Kebijakan stok kurang harus \"ask\" atau \"wait\"."))
      else
        val katalog = state.komoditas.map(k => k.id -> k).toMap
        val petakan: Either[GalatDomain, List[ItemPesanan]] =
          items.foldLeft[Either[GalatDomain, List[ItemPesanan]]](Right(List.empty)) {
            case (Left(galat), _) => Left(galat)
            case (Right(terkumpul), permintaan) =>
              katalog.get(permintaan.komoditasId) match
                case None =>
                  Left(
                    GalatDomain.TidakDitemukan(
                      s"Komoditas ${permintaan.komoditasId} tidak ada pada katalog."
                    )
                  )
                case Some(komoditas) if !Validasi.angkaPositif(permintaan.qtyKg) =>
                  Left(GalatDomain.Validasi("Jumlah setiap item harus berupa angka lebih dari 0 kg."))
                case Some(komoditas) =>
                  Right(
                    terkumpul :+ ItemPesanan(
                      komoditas.id,
                      permintaan.qtyKg,
                      komoditas.hargaJualPerKg,
                      0.0
                    )
                  )
          }

        petakan.flatMap { itemDomain =>
          val kekurangan =
            SalesLogic.periksaKetersediaan(itemDomain, InventoryLogic.ringkasStok(state.komoditas, state.lots))
          def sukses(pesanan: Pesanan): Either[GalatDomain, Api.CheckoutResponse] =
            Right(
              Api.CheckoutResponse(
                status = "dibuat",
                pesanan = Some(Tampilan.pesananUser(state, pesanan)),
                kekurangan = Nil,
                message =
                  s"${pesanan.id} tersimpan untuk $namaToko: total " +
                    s"${Format.rupiah(pesanan.subtotal - pesanan.diskon)}, status ${pesanan.status}."
              )
            )

          if kebijakan == "ask" && kekurangan.nonEmpty then
            val rincian = kekurangan
              .map(k => s"${k.nama} kurang ${Format.angka(k.kekuranganKg)} kg")
              .mkString("; ")
            // Tidak ada data yang berubah; pengguna memilih tunggu atau batal.
            Right(
              Api.CheckoutResponse(
                status = "kurang",
                pesanan = None,
                kekurangan = kekurangan,
                message = s"Stok tidak mencukupi: $rincian."
              )
            )
          else if kebijakan == "wait" && kekurangan.nonEmpty then
            SalesLogic
              .buatPesananMenunggu(state, userId, namaToko, itemDomain, tanggal)
              .map { pesanan =>
                Database.simpanPesanan(conn, pesanan)
                sukses(pesanan)
              }
              .flatMap(identity)
          else
            SalesLogic
              .buatPesanan(state, userId, namaToko, itemDomain, tanggal)
              .map { case (baru, pesanan) =>
                Database.simpanPesanan(conn, pesanan)
                Database.perbaruiSisaLot(conn, baru.lots)
                baru.mutasi.drop(state.mutasi.size).foreach(mutasi => Database.simpanMutasi(conn, mutasi))
                val barisAlokasi = hasilAlokasi(baru, pesanan.id)
                Database.simpanAlokasi(conn, pesanan.id, barisAlokasi)
                sukses(pesanan)
              }
              .flatMap(identity)
        }
      }

  /** Baris alokasi dari mutasi keluar pesanan; HPP diambil dari lot yang
    * benar-benar terpakai sehingga jejak audit cocok dengan perhitungan FIFO.
    */
  private def hasilAlokasi(baru: AppState, pesananId: String): List[(String, Alokasi)] =
    val hppPerLot = baru.lots.map(lot => lot.id -> lot.hppPerKg).toMap
    baru.mutasi
      .filter(m => m.jenis == JenisMutasi.Keluar && m.referensi == pesananId)
      .map(m => (m.komoditasId, Alokasi(m.lotId, m.qtyKg, hppPerLot.getOrElse(m.lotId, 0.0))))

  def batalkan(peminta: Pengguna, pesananId: String): Either[GalatDomain, Pesanan] =
    transaksi { conn =>
      val state = Database.muatState(conn)
      state.pesanan.find(_.id == pesananId) match
        case None => Left(GalatDomain.TidakDitemukan("Pesanan tidak ditemukan."))
        case Some(pesanan) =>
          SalesLogic.batalkanPesanan(pesanan, peminta).map { dibatalkan =>
            Database.perbaruiStatus(conn, pesananId, StatusPesanan.Dibatalkan)
            dibatalkan
          }
    }

  def catatPengadaan(
      komoditasId: String,
      qtyKg: Double,
      hargaBeliPerKg: Double,
      sumber: String,
      tanggal: String
  ): Either[GalatDomain, ProcurementLogic.HasilPengadaan] =
    transaksi { conn =>
      val state = Database.muatState(conn)
      ProcurementLogic.catatPengadaan(state, komoditasId, qtyKg, hargaBeliPerKg, sumber, tanggal) match
        case Left(galat) => Left(galat)
        case Right((baru, hasil)) =>
          Database.simpanPengadaan(conn, baru.pengadaan.last)
          Database.simpanLot(conn, baru.lots.last)
          Database.simpanMutasi(conn, baru.mutasi.last)
          Right(hasil)
    }

  def perbaruiKomoditas(
      komoditasId: String,
      hargaJualPerKg: Double,
      stokMinimumKg: Double
  ): Either[GalatDomain, Komoditas] =
    transaksi { conn =>
      val state = Database.muatState(conn)
      state.komoditas.find(_.id == komoditasId) match
        case None => Left(GalatDomain.TidakDitemukan("Komoditas tidak ditemukan."))
        case Some(komoditas) if !Validasi.angkaPositif(hargaJualPerKg) =>
          Left(GalatDomain.Validasi("Harga jual per kg harus berupa angka lebih dari 0."))
        case Some(komoditas) if !Validasi.angkaPositif(stokMinimumKg) =>
          Left(GalatDomain.Validasi("Stok minimum harus berupa angka lebih dari 0 kg."))
        case Some(komoditas) =>
          Database.simpanKomoditas(conn, komoditasId, hargaJualPerKg, stokMinimumKg)
          Right(komoditas.copy(hargaJualPerKg = hargaJualPerKg, stokMinimumKg = stokMinimumKg))
    }

  def prosesPesanan(pesananId: String, tanggal: String): Either[GalatDomain, Pesanan] =
    transaksi { conn =>
      val state = Database.muatState(conn)
      SalesLogic.prosesPesanan(state, pesananId, tanggal) match
        case Left(galat) => Left(galat)
        case Right((baru, pesanan)) =>
          Database.perbaruiSisaLot(conn, baru.lots)
          baru.mutasi.drop(state.mutasi.size).foreach(mutasi => Database.simpanMutasi(conn, mutasi))
          Database.perbaruiStatus(conn, pesananId, pesanan.status)
          Database.perbaruiHasilProses(conn, pesanan)
          val barisAlokasi =
            baru.pesanan
              .find(_.id == pesananId)
              .map(p => hasilAlokasi(baru, p.id))
              .getOrElse(Nil)
          Database.simpanAlokasi(conn, pesananId, barisAlokasi)
          Right(pesanan)
    }

  def ubahStatus(pesananId: String, status: StatusPesanan): Either[GalatDomain, Pesanan] =
    transaksi { conn =>
      val state = Database.muatState(conn)
      state.pesanan.find(_.id == pesananId) match
        case None => Left(GalatDomain.TidakDitemukan("Pesanan tidak ditemukan."))
        case Some(pesanan) =>
          PackingLogic.majukanStatus(pesanan, status).map { baru =>
            Database.perbaruiStatus(conn, pesananId, status)
            baru
          }
    }

  def reset(): Either[GalatDomain, Unit] =
    transaksi { conn =>
      Database.seedDataAwal(conn)
      Right(())
    }

  private def transaksi[A](aksi: Connection => Either[GalatDomain, A]): Either[GalatDomain, A] =
    lock.synchronized {
      val conn = Database.koneksi(dbUrl)
      try
        conn.setAutoCommit(false)
        aksi(conn) match
          case Left(galat) =>
            conn.rollback()
            Left(galat)
          case Right(hasil) =>
            conn.commit()
            Right(hasil)
      catch
        case e: Throwable =>
          try conn.rollback()
          catch case _: Throwable => ()
          e.printStackTrace()
          Left(GalatDomain.Penyimpanan("Transaksi basis data gagal; tidak ada data yang diubah."))
      finally conn.close()
    }
