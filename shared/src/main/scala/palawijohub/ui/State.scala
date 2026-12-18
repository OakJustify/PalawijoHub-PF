package palawijohub.ui

import palawijohub.domain.*

/** Halaman yang dapat dibuka lewat hash URL. `Masuk` dan `Daftar` adalah
  * permukaan sebelum login; halaman pengguna dan admin muncul sesuai peran.
  */
enum Halaman:
  case Masuk, Daftar, Etalase, Produk, Keranjang, Checkout, PesananSaya,
    Dashboard, Inventaris, Pengadaan, Pesanan, Pengemasan, Riwayat

  def slug: String = this match
    case Masuk             => "masuk"
    case Daftar            => "daftar"
    case Etalase           => "etalase"
    case Produk            => "produk"
    case Keranjang         => "keranjang"
    case Checkout          => "checkout"
    case PesananSaya       => "pesanan-saya"
    case Dashboard         => "dashboard"
    case Inventaris        => "inventaris"
    case Pengadaan         => "pengadaan"
    case Pesanan           => "pesanan"
    case Pengemasan        => "pengemasan"
    case Riwayat           => "riwayat"

  def label: String = this match
    case Masuk             => "Masuk"
    case Daftar            => "Daftar"
    case Etalase           => "Etalase"
    case Produk            => "Produk"
    case Keranjang         => "Keranjang"
    case Checkout          => "Checkout"
    case PesananSaya       => "Pesanan Saya"
    case Dashboard         => "Dashboard"
    case Inventaris        => "Inventaris"
    case Pengadaan         => "Pengadaan"
    case Pesanan           => "Pesanan"
    case Pengemasan        => "Pengemasan"
    case Riwayat           => "Riwayat"

object Halaman:
  /** Menu admin (Tabel 1). */
  val menuAdmin: List[Halaman] =
    List(Dashboard, Inventaris, Pengadaan, Pesanan, Pengemasan, Riwayat)

  /** Daftar isi pembeli; urutannya menentukan nomor bagian. */
  val menuPengguna: List[Halaman] =
    List(Etalase, PesananSaya)

  /** Halaman yang hanya sah untuk admin. */
  val khususAdmin: Set[Halaman] =
    menuAdmin.toSet

  /** Halaman yang hanya sah untuk pengguna (bukan admin). */
  val khususPengguna: Set[Halaman] =
    Set(Etalase, Produk, Keranjang, Checkout, PesananSaya)

  def dariSlug(slug: String): Option[Halaman] =
    values.find(_.slug.equalsIgnoreCase(slug))

/** Rute kecil berbasis hash agar tombol back/refresh peramban tetap bekerja. */
final case class Rute(halaman: Halaman, komoditasId: Option[String] = None):
  def hash: String =
    val dasar = s"#/${halaman.slug}"
    halaman match
      case Halaman.Inventaris | Halaman.Produk =>
        komoditasId.fold(dasar)(id => s"$dasar/$id")
      case _ => dasar

object Rute:
  def dariHash(hash: String): Rute =
    val bagian = hash.stripPrefix("#").stripPrefix("/").split("/").toList.filter(_.nonEmpty)
    bagian match
      case judul :: sisa =>
        Halaman.dariSlug(judul) match
          case Some(Halaman.Inventaris) => Rute(Halaman.Inventaris, sisa.headOption)
          case Some(Halaman.Produk)     => Rute(Halaman.Produk, sisa.headOption)
          case Some(halaman)            => Rute(halaman, None)
          case None                     => Rute(Halaman.Masuk, None)
      case Nil => Rute(Halaman.Masuk, None)

enum FilterStok:
  case Semua, Aman, Menipis, Habis

  def label: String = this match
    case Semua   => "Semua status"
    case Aman    => "Aman"
    case Menipis => "Menipis"
    case Habis   => "Habis"

  def status: Option[StatusStok] = this match
    case Semua   => None
    case Aman    => Some(StatusStok.Aman)
    case Menipis => Some(StatusStok.Menipis)
    case Habis   => Some(StatusStok.Habis)

enum FilterPesanan:
  case Semua, MenungguPengadaan, Menunggu, Dikemas, Selesai

  def label: String = this match
    case Semua            => "Semua pesanan"
    case MenungguPengadaan => "Menunggu Pengadaan"
    case Menunggu         => "Menunggu"
    case Dikemas          => "Dikemas"
    case Selesai          => "Selesai"

  def cocok(pesanan: Pesanan): Boolean = this match
    case Semua             => true
    case MenungguPengadaan => pesanan.status == StatusPesanan.MenungguPengadaan
    case Menunggu          => pesanan.status == StatusPesanan.Menunggu
    case Dikemas           => pesanan.status == StatusPesanan.Dikemas
    case Selesai           => pesanan.status == StatusPesanan.Selesai

enum FilterKartu:
  case Semua, Masuk, Keluar

  def label: String = this match
    case Semua  => "Semua mutasi"
    case Masuk  => "Stok masuk"
    case Keluar => "Stok keluar"

  def jenis: Option[JenisMutasi] = this match
    case Semua  => None
    case Masuk  => Some(JenisMutasi.Masuk)
    case Keluar => Some(JenisMutasi.Keluar)

enum FilterRiwayat:
  case Semua, Pengadaan, Penjualan

  def label: String = this match
    case Semua     => "Semua transaksi"
    case Pengadaan => "Pengadaan"
    case Penjualan => "Penjualan"

  def jenis: Option[String] = this match
    case Semua     => None
    case Pengadaan => Some("Pengadaan")
    case Penjualan => Some("Penjualan")

enum JenisPesan:
  case Sukses, Info, Galat

final case class Pesan(jenis: JenisPesan, teks: String)

/** Kolom form yang dapat diketik. Dipakai adaptor DOM agar transisi cukup
  * menerima pasangan nama-nilai, tanpa ketergantungan pada peramban.
  */
enum FieldDraft:
  case Cari, CariEtalase, QtyEtalase, Email, NamaToko, Sandi,
    KomoditasPengadaan, QtyPengadaan, HargaPengadaan, Sumber,
    HargaJual, StokMinimum

  def slug: String = this match
    case Cari               => "cari"
    case CariEtalase        => "carietalase"
    case QtyEtalase         => "qtyetalase"
    case Email              => "email"
    case NamaToko           => "namatoko"
    case Sandi              => "sandi"
    case KomoditasPengadaan => "komoditaspengadaan"
    case QtyPengadaan       => "qtypengadaan"
    case HargaPengadaan     => "hargapengadaan"
    case Sumber             => "sumber"
    case HargaJual          => "hargajual"
    case StokMinimum        => "stokminimum"

object FieldDraft:
  def dariSlug(slug: String): Option[FieldDraft] =
    values.find(_.slug == slug)

/** Nilai form yang sedang diketik. Diperbarui oleh adaptor DOM sebelum aksi
  * dijalankan; logika transisi tetap menerima data sebagai nilai biasa.
  */
final case class Draft(
    cari: String = "",
    filterStok: FilterStok = FilterStok.Semua,
    cariEtalase: String = "",
    qtyEtalase: String = "1",
    email: String = "",
    namaToko: String = "",
    sandi: String = "",
    komoditasPengadaan: String = "",
    qtyPengadaan: String = "",
    hargaPengadaan: String = "",
    sumber: String = "",
    hargaJual: String = "",
    stokMinimum: String = ""
)

/** Data pengelolaan lengkap yang hanya diterima admin. */
final case class AdminData(state: AppState, pengguna: List[Pengguna])

final case class Model(
    pengguna: Option[Pengguna] = None,
    katalog: List[Api.ItemKatalog] = Nil,
    pesananSaya: List[Api.PesananUser] = Nil,
    admin: Option[AdminData] = None,
    memuat: Boolean = true,
    mengirim: Boolean = false,
    galatMuat: Option[String] = None,
    halaman: Halaman = Halaman.Masuk,
    komoditasDipilih: Option[String] = None,
    filterKartu: FilterKartu = FilterKartu.Semua,
    filterPesanan: FilterPesanan = FilterPesanan.Semua,
    filterRiwayat: FilterRiwayat = FilterRiwayat.Semua,
    kategoriEtalase: String = "Semua",
    draft: Draft = Draft(),
    keranjang: List[ItemPesanan] = Nil,
    kekurangan: List[KekuranganItem] = Nil,
    pesan: Option[Pesan] = None,
    tanggalServer: String = ""
):
  def isAdmin: Boolean = pengguna.exists(_.peran == Peran.Admin)

/** Efek samping yang diminta oleh transisi murni. Runner-lah yang benar-benar
  * memanggil HTTP atau mengubah hash URL.
  */
enum Efek:
  case TidakAda
  case MuatSesi // GET /api/session agar sesi lama tetap aktif setelah halaman dimuat ulang
  case MuatData // sesuai peran: /api/catalog + /api/my-orders, atau /api/admin/state
  case KirimDaftar(request: Api.DaftarRequest)
  case KirimMasuk(request: Api.MasukRequest)
  case KirimKeluar
  case KirimCheckout(request: Api.CheckoutRequest)
  case KirimBatalkan(pesananId: String)
  case KirimPengadaan(request: Api.PengadaanRequest)
  case KirimProses(pesananId: String)
  case KirimStatus(pesananId: String, status: StatusPesanan)
  case KirimKomoditas(komoditasId: String, request: Api.KomoditasRequest)
  case KonfirmasiReset
  case KirimReset
  case AturHash(rute: Rute)

/** Semua kejadian UI sebagai data. */
enum Aksi:
  case Muat
  case SesiKosong
  case SesiHabis
  case KatalogDimuat(hasil: Either[Api.ApiError, Api.Katalog])
  case PesananDimuat(hasil: Either[Api.ApiError, List[Api.PesananUser]])
  case AdminDimuat(hasil: Either[Api.ApiError, Api.AdminSnapshot])
  case SesiDimuat(hasil: Either[Api.ApiError, Api.SesiInfo])
  case KeluarSelesai
  case Daftar
  case Masuk
  case Keluar
  case BukaRute(rute: Rute)
  case UbahDraft(field: FieldDraft, nilai: String)
  case UbahFilterStok(filter: FilterStok)
  case UbahFilterKartu(filter: FilterKartu)
  case UbahFilterPesanan(filter: FilterPesanan)
  case UbahFilterRiwayat(filter: FilterRiwayat)
  case UbahKategoriEtalase(kategori: String)
  case ResetEtalase
  case TambahKeranjang(komoditasId: String, qtyKg: Double)
  case UbahQtyKeranjang(komoditasId: String, deltaKg: Double)
  case HapusItem(komoditasId: String)
  case KosongkanKeranjang
  case KirimCheckout(kebijakan: String) // "ask" | "wait"
  case CheckoutSelesai(hasil: Either[Api.ApiError, Api.CheckoutResponse])
  case BatalCheckout // pilihan "Batalkan pesanan" saat stok kurang; tidak mengirim apa pun
  case BatalkanPesanan(pesananId: String)
  case CatatPengadaan
  case ProsesPesanan(pesananId: String)
  case MajukanStatus(pesananId: String, status: StatusPesanan)
  case SimpanKomoditas(komoditasId: String)
  case MintaReset
  case ResetData
  case SiapkanPengadaan(komoditasId: String, qtyKg: Double)
  case TutupPesan
  case MutasiSelesai(
      operasi: OperasiMutasi,
      hasil: Either[Api.ApiError, Api.PesanResponse]
  )

enum OperasiMutasi:
  case Batal, Pengadaan, Proses, Status, Komoditas, Reset

object State:

  private def angka(teks: String): Option[Double] =
    Validasi.bacaAngka(teks)

  private def denganPesan(model: Model, jenis: JenisPesan, teks: String): Model =
    model.copy(pesan = Some(Pesan(jenis, teks)))

  private def bersihDraftAuth(draft: Draft): Draft =
    draft.copy(email = "", sandi = "")

  private def modelSetelahSesi(model: Model, info: Api.SesiInfo): Model =
    val halamanAwal =
      if info.pengguna.peran == Peran.Admin then
        if Halaman.menuAdmin.contains(model.halaman) then model.halaman else Halaman.Dashboard
      else if Halaman.khususPengguna.contains(model.halaman) then model.halaman
      else Halaman.Etalase
    val dasar = model.copy(
      pengguna = Some(info.pengguna),
      tanggalServer = info.tanggalServer,
      memuat = true,
      mengirim = false,
      galatMuat = None,
      katalog = Nil,
      pesananSaya = Nil,
      admin = None,
      keranjang = Nil,
      kekurangan = Nil,
      pesan = None,
      draft = Draft(),
      filterKartu = FilterKartu.Semua,
      filterPesanan = FilterPesanan.Semua,
      filterRiwayat = FilterRiwayat.Semua,
      kategoriEtalase = "Semua",
      komoditasDipilih = model.komoditasDipilih,
      halaman = halamanAwal
    )
    dasar

  /** Halaman disesuaikan dengan peran bila pengguna membuka halaman yang
    * tidak sah; keamanan sesungguhnya tetap dijaga server.
    */
  private def halamanSah(model: Model): Model =
    model.pengguna match
      case None =>
        if model.halaman == Halaman.Daftar then model
        else model.copy(halaman = Halaman.Masuk)
      case Some(pengguna) =>
        val sah =
          if pengguna.peran == Peran.Admin then !Halaman.khususPengguna.contains(model.halaman)
          else !Halaman.khususAdmin.contains(model.halaman) && model.halaman != Halaman.Masuk && model.halaman != Halaman.Daftar
        if sah then model
        else if pengguna.peran == Peran.Admin then model.copy(halaman = Halaman.Dashboard)
        else model.copy(halaman = Halaman.Etalase)

  /** Harga keranjang selalu diambil dari katalog terkini saat ditampilkan
    * atau dikirim; nilai harga lama tidak pernah dipakai.
    */
  def keranjangTerkini(model: Model): List[ItemPesanan] =
    model.keranjang.map { item =>
      model.katalog
        .find(_.komoditas.id == item.komoditasId)
        .map(baris => item.copy(hargaPerKg = baris.komoditas.hargaJualPerKg))
        .getOrElse(item)
    }

  def totalKeranjang(model: Model): (Double, Double, Double) =
    val items = keranjangTerkini(model)
    val (subtotal, totalKg) = SalesLogic.hitungSubtotal(items)
    val diskon = SalesLogic.hitungDiskonVolume(subtotal, totalKg)
    (subtotal, diskon, subtotal - diskon)

  /** Transisi murni: tidak membaca DOM, tidak menulis jaringan, tidak
    * mengubah `model` lama. Efek dikembalikan sebagai nilai.
    */
  def perbarui(aksi: Aksi, model: Model): (Model, Efek) = aksi match
    case Aksi.Muat =>
      // Periksa sesi lebih dulu supaya refresh tidak memaksa masuk ulang.
      (model.copy(memuat = true, galatMuat = None), Efek.MuatSesi)

    case Aksi.SesiKosong =>
      (model.copy(memuat = false, galatMuat = None, pengguna = None, halaman = Halaman.Masuk), Efek.TidakAda)

    case Aksi.SesiHabis =>
      (
        denganPesan(Model(halaman = Halaman.Masuk, memuat = false), JenisPesan.Info, "Sesi berakhir. Silakan masuk lagi."),
        Efek.TidakAda
      )

    case Aksi.KatalogDimuat(hasil) =>
      hasil match
        case Left(galat) =>
          (model.copy(memuat = false, galatMuat = Some(galat.pesan)), Efek.TidakAda)
        case Right(katalog) =>
          (
            halamanSah(
              model.copy(
                katalog = katalog.items,
                memuat = false,
                mengirim = false,
                galatMuat = None,
                tanggalServer = katalog.tanggalServer
              )
            ),
            Efek.TidakAda
          )

    case Aksi.PesananDimuat(hasil) =>
      hasil match
        case Left(galat) =>
          (model.copy(memuat = false, galatMuat = Some(galat.pesan)), Efek.TidakAda)
        case Right(pesanan) =>
          (model.copy(pesananSaya = pesanan, memuat = false, mengirim = false, galatMuat = None), Efek.TidakAda)

    case Aksi.AdminDimuat(hasil) =>
      hasil match
        case Left(galat) =>
          (model.copy(memuat = false, galatMuat = Some(galat.pesan)), Efek.TidakAda)
        case Right(snapshot) =>
          val masihAda = model.komoditasDipilih.exists(id =>
            snapshot.state.komoditas.exists(_.id == id)
          )
          (
            halamanSah(
              model.copy(
                admin = Some(AdminData(snapshot.state, snapshot.pengguna)),
                memuat = false,
                mengirim = false,
                galatMuat = None,
                tanggalServer = snapshot.tanggalServer,
                komoditasDipilih =
                  if masihAda then model.komoditasDipilih
                  else snapshot.state.komoditas.headOption.map(_.id)
              )
            ),
            Efek.TidakAda
          )

    case Aksi.SesiDimuat(hasil) =>
      hasil match
        case Left(galat) =>
          (denganPesan(model.copy(mengirim = false), JenisPesan.Galat, galat.pesan), Efek.TidakAda)
        case Right(info) =>
          (modelSetelahSesi(model, info), Efek.MuatData)

    case Aksi.KeluarSelesai =>
      (Model(halaman = Halaman.Masuk, memuat = false), Efek.TidakAda)

    case Aksi.Daftar =>
      if model.mengirim then (model, Efek.TidakAda)
      else
        val d = model.draft
        if d.namaToko.trim.isEmpty then
          (denganPesan(model, JenisPesan.Galat, "Nama toko wajib diisi."), Efek.TidakAda)
        else if d.email.trim.isEmpty || d.sandi.isEmpty then
          (denganPesan(model, JenisPesan.Galat, "Email dan kata sandi wajib diisi."), Efek.TidakAda)
        else
          (
            model.copy(mengirim = true, pesan = None),
            Efek.KirimDaftar(Api.DaftarRequest(d.namaToko.trim, d.email.trim, d.sandi))
          )

    case Aksi.Masuk =>
      if model.mengirim then (model, Efek.TidakAda)
      else if model.draft.email.trim.isEmpty || model.draft.sandi.isEmpty then
        (denganPesan(model, JenisPesan.Galat, "Email dan kata sandi wajib diisi."), Efek.TidakAda)
      else
        (
          model.copy(mengirim = true, pesan = None),
          Efek.KirimMasuk(Api.MasukRequest(model.draft.email.trim, model.draft.sandi))
        )

    case Aksi.Keluar =>
      (model.copy(mengirim = true, pesan = None), Efek.KirimKeluar)

    case Aksi.BukaRute(rute) =>
      (
        halamanSah(
          model.copy(
            halaman = rute.halaman,
            komoditasDipilih = rute.komoditasId.orElse(model.komoditasDipilih),
            kekurangan =
              if rute.halaman == Halaman.Checkout then model.kekurangan
              else Nil
          )
        ),
        Efek.TidakAda
      )

    case Aksi.UbahDraft(field, nilai) =>
      val d = model.draft
      val baru = field match
        case FieldDraft.Cari               => d.copy(cari = nilai)
        case FieldDraft.CariEtalase        => d.copy(cariEtalase = nilai)
        case FieldDraft.QtyEtalase         => d.copy(qtyEtalase = nilai)
        case FieldDraft.Email              => d.copy(email = nilai)
        case FieldDraft.NamaToko           => d.copy(namaToko = nilai)
        case FieldDraft.Sandi              => d.copy(sandi = nilai)
        case FieldDraft.KomoditasPengadaan => d.copy(komoditasPengadaan = nilai)
        case FieldDraft.QtyPengadaan       => d.copy(qtyPengadaan = nilai)
        case FieldDraft.HargaPengadaan     => d.copy(hargaPengadaan = nilai)
        case FieldDraft.Sumber             => d.copy(sumber = nilai)
        case FieldDraft.HargaJual          => d.copy(hargaJual = nilai)
        case FieldDraft.StokMinimum        => d.copy(stokMinimum = nilai)
      (model.copy(draft = baru), Efek.TidakAda)

    case Aksi.UbahFilterStok(filter) =>
      (model.copy(draft = model.draft.copy(filterStok = filter)), Efek.TidakAda)

    case Aksi.UbahFilterKartu(filter) =>
      (model.copy(filterKartu = filter), Efek.TidakAda)

    case Aksi.UbahFilterPesanan(filter) =>
      (model.copy(filterPesanan = filter), Efek.TidakAda)

    case Aksi.UbahFilterRiwayat(filter) =>
      (model.copy(filterRiwayat = filter), Efek.TidakAda)

    case Aksi.UbahKategoriEtalase(kategori) =>
      (model.copy(kategoriEtalase = kategori), Efek.TidakAda)

    case Aksi.ResetEtalase =>
      (
        model.copy(
          kategoriEtalase = "Semua",
          draft = model.draft.copy(cariEtalase = "")
        ),
        Efek.TidakAda
      )

    case Aksi.TambahKeranjang(komoditasId, qtyKg) =>
      model.katalog.find(_.komoditas.id == komoditasId) match
        case None =>
          (denganPesan(model, JenisPesan.Galat, "Produk tidak ditemukan."), Efek.TidakAda)
        case Some(baris) =>
          if !Validasi.angkaPositif(qtyKg) then
            (denganPesan(model, JenisPesan.Galat, "Jumlah harus berupa angka lebih dari 0."), Efek.TidakAda)
          else if baris.stokKg <= 0.0 then
            (denganPesan(model, JenisPesan.Galat, s"${baris.komoditas.nama} sedang habis."), Efek.TidakAda)
          else
            SalesLogic.tambahKeKeranjang(model.keranjang, baris.komoditas, qtyKg) match
              case Left(galat) =>
                (denganPesan(model, JenisPesan.Galat, galat.pesan), Efek.TidakAda)
              case Right(keranjangBaru) =>
                (
                  model.copy(
                    keranjang = keranjangBaru,
                    draft = model.draft.copy(qtyEtalase = "1"),
                    pesan = Some(Pesan(JenisPesan.Info, s"${baris.komoditas.nama} ditambahkan ke keranjang."))
                  ),
                  Efek.TidakAda
                )

    case Aksi.UbahQtyKeranjang(komoditasId, deltaKg) =>
      val baru = model.keranjang.map { item =>
        if item.komoditasId == komoditasId then item.copy(qtyKg = math.max(0.1, item.qtyKg + deltaKg))
        else item
      }
      (model.copy(keranjang = baru), Efek.TidakAda)

    case Aksi.HapusItem(komoditasId) =>
      (
        model.copy(keranjang = model.keranjang.filterNot(_.komoditasId == komoditasId), kekurangan = Nil),
        Efek.TidakAda
      )

    case Aksi.KosongkanKeranjang =>
      (model.copy(keranjang = Nil, kekurangan = Nil, pesan = None), Efek.TidakAda)

    case Aksi.KirimCheckout(kebijakan) =>
      if model.mengirim then (model, Efek.TidakAda)
      else if model.keranjang.isEmpty then
        (denganPesan(model, JenisPesan.Galat, "Keranjang masih kosong."), Efek.TidakAda)
      else if kebijakan != "ask" && kebijakan != "wait" then
        (denganPesan(model, JenisPesan.Galat, "Kebijakan checkout tidak dikenal."), Efek.TidakAda)
      else
        val request = Api.CheckoutRequest(
          items = keranjangTerkini(model).map(item => Api.ItemPermintaan(item.komoditasId, item.qtyKg)),
          kebijakan = kebijakan
        )
        (model.copy(mengirim = true, pesan = None), Efek.KirimCheckout(request))

    case Aksi.CheckoutSelesai(hasil) =>
      hasil match
        case Left(galat) =>
          (denganPesan(model.copy(mengirim = false), JenisPesan.Galat, galat.pesan), Efek.MuatData)
        case Right(response) =>
          if response.status == "kurang" then
            (
              model.copy(
                mengirim = false,
                kekurangan = response.kekurangan,
                pesan = Some(Pesan(JenisPesan.Info, response.message))
              ),
              Efek.TidakAda
            )
          else
            val bersih = model.copy(
              mengirim = false,
              keranjang = Nil,
              kekurangan = Nil,
              pesan = Some(Pesan(JenisPesan.Sukses, response.message)),
              halaman = Halaman.PesananSaya
            )
            // Segarkan katalog dan Pesanan Saya agar pesanan baru langsung tampil.
            (bersih, Efek.MuatData)

    case Aksi.BatalCheckout =>
      (
        denganPesan(
          model.copy(kekurangan = Nil),
          JenisPesan.Info,
          "Pesanan tidak dibuat; keranjang tetap tersimpan."
        ),
        Efek.TidakAda
      )

    case Aksi.BatalkanPesanan(pesananId) =>
      if model.mengirim then (model, Efek.TidakAda)
      else (model.copy(mengirim = true, pesan = None), Efek.KirimBatalkan(pesananId))

    case Aksi.CatatPengadaan =>
      if model.mengirim then (model, Efek.TidakAda)
      else
        (model.admin, angka(model.draft.qtyPengadaan), angka(model.draft.hargaPengadaan)) match
          case (None, _, _) => (model, Efek.TidakAda)
          case (Some(_), Some(qtyKg), Some(harga))
              if Validasi.angkaPositif(qtyKg) && Validasi.angkaPositif(harga) =>
            val komoditasId =
              if model.draft.komoditasPengadaan.nonEmpty then model.draft.komoditasPengadaan
              else model.admin.map(_.state.komoditas.headOption.map(_.id).getOrElse("")).getOrElse("")
            val request = Api.PengadaanRequest(komoditasId, qtyKg, harga, model.draft.sumber)
            (model.copy(mengirim = true, pesan = None), Efek.KirimPengadaan(request))
          case _ =>
            (
              denganPesan(model, JenisPesan.Galat, "Jumlah dan harga beli harus berupa angka lebih dari 0."),
              Efek.TidakAda
            )

    case Aksi.ProsesPesanan(pesananId) =>
      if model.mengirim then (model, Efek.TidakAda)
      else (model.copy(mengirim = true, pesan = None), Efek.KirimProses(pesananId))

    case Aksi.MajukanStatus(pesananId, status) =>
      if model.mengirim then (model, Efek.TidakAda)
      else (model.copy(mengirim = true, pesan = None), Efek.KirimStatus(pesananId, status))

    case Aksi.SimpanKomoditas(komoditasId) =>
      if model.mengirim then (model, Efek.TidakAda)
      else
        (angka(model.draft.hargaJual), angka(model.draft.stokMinimum)) match
          case (Some(harga), Some(minimum))
              if Validasi.angkaPositif(harga) && Validasi.angkaPositif(minimum) =>
            (
              model.copy(mengirim = true, pesan = None),
              Efek.KirimKomoditas(komoditasId, Api.KomoditasRequest(harga, minimum))
            )
          case _ =>
            (
              denganPesan(model, JenisPesan.Galat, "Harga jual dan stok minimum harus berupa angka lebih dari 0."),
              Efek.TidakAda
            )

    case Aksi.MintaReset =>
      (model, Efek.KonfirmasiReset)

    case Aksi.ResetData =>
      (model.copy(mengirim = true, pesan = None), Efek.KirimReset)

    case Aksi.SiapkanPengadaan(komoditasId, qtyKg) =>
      val draft = model.draft.copy(
        komoditasPengadaan = komoditasId,
        qtyPengadaan = Format.input(qtyKg),
        hargaPengadaan = ""
      )
      (
        denganPesan(
          model.copy(halaman = Halaman.Pengadaan, draft = draft),
          JenisPesan.Info,
          s"Jumlah ${Format.angka(qtyKg)} kg disiapkan dari saran restock. Lengkapi harga beli lalu catat."
        ),
        Efek.AturHash(Rute(Halaman.Pengadaan))
      )

    case Aksi.TutupPesan =>
      (model.copy(pesan = None), Efek.TidakAda)

    case Aksi.MutasiSelesai(operasi, hasil) =>
      hasil match
        case Left(galat) =>
          (denganPesan(model.copy(mengirim = false), JenisPesan.Galat, galat.pesan), Efek.MuatData)
        case Right(response) =>
          val dasar = model.copy(
            mengirim = false,
            pesan = Some(Pesan(JenisPesan.Sukses, response.message))
          )
          val (bersih, efek): (Model, Efek) = operasi match
            case OperasiMutasi.Batal =>
              (dasar, Efek.TidakAda)
            case OperasiMutasi.Pengadaan =>
              (dasar.copy(draft = dasar.draft.copy(qtyPengadaan = "", hargaPengadaan = "", sumber = "")), Efek.TidakAda)
            case OperasiMutasi.Proses =>
              (dasar, Efek.TidakAda)
            case OperasiMutasi.Status =>
              (dasar, Efek.TidakAda)
            case OperasiMutasi.Komoditas =>
              (dasar.copy(draft = dasar.draft.copy(hargaJual = "", stokMinimum = "")), Efek.TidakAda)
            case OperasiMutasi.Reset =>
              val kembali = dasar.copy(
                halaman = Halaman.Dashboard,
                komoditasDipilih = None,
                keranjang = Nil,
                kekurangan = Nil,
                draft = Draft(),
                filterKartu = FilterKartu.Semua,
                filterPesanan = FilterPesanan.Semua,
                filterRiwayat = FilterRiwayat.Semua
              )
              (kembali, Efek.AturHash(Rute(Halaman.Dashboard)))
          // Setiap mutasi berhasil memicu penyegaran data sesuai peran.
          (bersih, efek match
            case Efek.TidakAda => Efek.MuatData
            case lain          => lain
          )
