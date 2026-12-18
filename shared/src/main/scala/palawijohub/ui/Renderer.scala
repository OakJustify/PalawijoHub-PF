package palawijohub.ui

import palawijohub.domain.*

/** Escaping HTML untuk semua teks yang berasal dari pengguna atau data. */
object Html:
  def esc(teks: String): String =
    val hasil = new StringBuilder(teks.length + 16)
    teks.foreach {
      case '&'  => hasil ++= "&amp;"
      case '<'  => hasil ++= "&lt;"
      case '>'  => hasil ++= "&gt;"
      case '"'  => hasil ++= "&quot;"
      case '\'' => hasil ++= "&#39;"
      case c    => hasil += c
    }
    hasil.toString

/** Tampilan murni: `render` hanya membaca `Model` dan mengembalikan string
  * HTML. Tidak ada DOM, fetch, atau waktu di sini; seluruh perilaku UI
  * diturunkan dari state sehingga dapat diuji di JVM.
  */
object Renderer:

  private def esc(teks: String): String = Html.esc(teks)

  // Formatter sebagai nilai (fungsi first-class).
  private val angka: Double => String = Format.angka
  private val stok: Double => String = Format.stok
  private val rupiah: Double => String = Format.rupiah

  // ---------------------------------------------------------------------------
  // Identitas visual: cap daun, kata merek, dan ilustrasi komoditas orisinal
  // ---------------------------------------------------------------------------

  private def tandaMerek(kelas: String = "cap-daun"): String =
    s"""<span class="$kelas" aria-hidden="true"><svg viewBox="0 0 40 40" fill="none">
  <path d="M20 35V13" stroke="currentColor" stroke-width="1.9" stroke-linecap="round"/>
  <path d="M20 20.5c-5.3-1.2-8.6-4.6-9.4-9.6 5.2.5 8.7 3.6 9.4 8.4" fill="currentColor"/>
  <path d="M20 20.5c5.3-1.2 8.6-4.6 9.4-9.6-5.2.5-8.7 3.6-9.4 8.4" fill="var(--okre)"/>
  <path d="M20 28.5c-5.3-1.2-8.6-4.6-9.4-9 5.2.5 8.7 3.6 9.4 8" fill="currentColor"/>
  <path d="M20 28.5c5.3-1.2 8.6-4.6 9.4-9-5.2.5-8.7 3.6-9.4 8" fill="currentColor"/>
  <path d="M20 13c-2.8-1.6-4.2-4.2-4.2-7.3 3.1.9 4.7 3.3 4.7 6.4" fill="var(--okre)"/>
</svg></span>"""

  private def kunciMerek(tautan: String, label: String, sub: String): String =
    s"""<a class="merek" href="$tautan" aria-label="$label">
  ${tandaMerek()}
  <span class="merek-kata"><strong>PalawijoHub</strong><small>$sub</small></span>
</a>"""

  private def ilustrasiKomoditas(item: Komoditas): String =
    val motif =
      item.kategori.toLowerCase match
        case "beras" =>
          """<circle cx="124" cy="28" r="16" fill="var(--okre)" opacity=".34"/>
  <path d="M62 112c6-28 10-48 14-72M82 112c2-26 8-50 18-78M102 112c-4-26-10-48-22-70" fill="none" stroke="currentColor" stroke-width="2.6" stroke-linecap="round"/>
  <g fill="currentColor">
    <ellipse cx="74" cy="36" rx="4.2" ry="8.4" transform="rotate(24 74 36)"/>
    <ellipse cx="66" cy="50" rx="4.2" ry="8.4" transform="rotate(36 66 50)"/>
    <ellipse cx="80" cy="52" rx="4.2" ry="8.4" transform="rotate(-22 80 52)"/>
    <ellipse cx="98" cy="30" rx="4.2" ry="8.4" transform="rotate(-18 98 30)"/>
    <ellipse cx="108" cy="44" rx="4.2" ry="8.4" transform="rotate(26 108 44)"/>
    <ellipse cx="94" cy="50" rx="4.2" ry="8.4" transform="rotate(16 94 50)"/>
    <ellipse cx="58" cy="72" rx="4" ry="8" transform="rotate(42 58 72)"/>
    <ellipse cx="72" cy="74" rx="4" ry="8" transform="rotate(-30 72 74)"/>
    <ellipse cx="110" cy="70" rx="4" ry="8" transform="rotate(44 110 70)"/>
    <ellipse cx="96" cy="74" rx="4" ry="8" transform="rotate(-30 96 74)"/>
  </g>
  <g fill="var(--okre)">
    <ellipse cx="86" cy="36" rx="4" ry="8" transform="rotate(8 86 36)"/>
    <ellipse cx="66" cy="62" rx="3.8" ry="7.5" transform="rotate(28 66 62)"/>
    <ellipse cx="100" cy="62" rx="3.8" ry="7.5" transform="rotate(-26 100 62)"/>
  </g>
  <path d="M58 108c-14-8-26-6-34 2 12 6 24 6 34-2ZM102 108c14-8 26-6 34 2-12 6-24 6-34-2Z" fill="var(--daun)"/>"""
        case "jagung" =>
          """<circle cx="126" cy="28" r="15" fill="var(--okre)" opacity=".3"/>
  <ellipse cx="78" cy="58" rx="24" ry="39" transform="rotate(-12 78 58)" fill="var(--okre)" stroke="currentColor" stroke-width="2.6"/>
  <g fill="currentColor" opacity=".58">
    <circle cx="72" cy="32" r="3.4"/><circle cx="84" cy="34" r="3.4"/>
    <circle cx="64" cy="44" r="3.4"/><circle cx="76" cy="46" r="3.4"/><circle cx="88" cy="48" r="3.4"/>
    <circle cx="62" cy="58" r="3.4"/><circle cx="74" cy="60" r="3.4"/><circle cx="86" cy="62" r="3.4"/><circle cx="96" cy="64" r="3.2"/>
    <circle cx="62" cy="72" r="3.4"/><circle cx="74" cy="74" r="3.4"/><circle cx="86" cy="76" r="3.4"/><circle cx="96" cy="78" r="3.2"/>
    <circle cx="66" cy="86" r="3.2"/><circle cx="78" cy="88" r="3.2"/><circle cx="88" cy="90" r="3.2"/>
    <circle cx="74" cy="98" r="3"/><circle cx="84" cy="98" r="3"/>
  </g>
  <path d="M56 84c-16 6-28 18-32 30 18-1 34-8 46-20Z" fill="currentColor"/>
  <path d="M100 84c16 6 28 18 32 30-18-1-34-8-46-20Z" fill="currentColor"/>
  <path d="M78 18c-8 6-12 14-12 24 8-4 14-12 12-24Z" fill="var(--daun)"/>"""
        case "kacang" if item.id == "PAW-04" =>
          """<path d="M34 14c20 18 26 50 18 90M70 12c22 22 28 56 12 94M108 16c-16 22-20 50-10 80" fill="none" stroke="currentColor" stroke-width="7" stroke-linecap="round"/>
  <path d="M34 14c20 18 26 50 18 90M70 12c22 22 28 56 12 94" fill="none" stroke="var(--okre)" stroke-width="2" stroke-linecap="round" opacity=".72"/>
  <g fill="var(--daun)">
    <path d="M34 20c-12-8-20-20-20-32 14 4 22 14 20 32Z"/>
    <path d="M70 16c2-14 12-24 26-28-2 16-10 26-26 28Z"/>
    <path d="M108 20c12-6 24-4 34 4-12 8-24 8-34-4Z"/>
  </g>
  <g fill="currentColor" opacity=".48">
    <circle cx="48" cy="48" r="2.4"/><circle cx="54" cy="66" r="2.4"/><circle cx="86" cy="48" r="2.4"/><circle cx="90" cy="66" r="2.4"/><circle cx="88" cy="84" r="2.4"/>
  </g>"""
        case "kacang" =>
          """<path d="M22 86C46 52 82 38 130 40c-8 30-40 54-88 62-10 2-22-6-20-16Z" fill="var(--kertas-2)" stroke="currentColor" stroke-width="4" stroke-linejoin="round"/>
  <g fill="currentColor">
    <circle cx="58" cy="78" r="9"/><circle cx="78" cy="66" r="9"/><circle cx="98" cy="58" r="9"/>
  </g>
  <g fill="var(--okre)">
    <circle cx="68" cy="72" r="8"/><circle cx="88" cy="62" r="8"/><circle cx="110" cy="54" r="7"/>
  </g>
  <path d="M44 92c-14-4-26-2-34 10 14 4 26 0 34-10Z" fill="var(--daun)"/>
  <path d="M74 42c6-16 20-26 36-28-2 16-14 28-36 28Z" fill="var(--daun)"/>"""
        case "umbi" =>
          """<path d="M20 86c6-24 34-46 72-46 30 0 50 14 48 34-3 24-38 36-78 34-28-1-48-8-42-22Z" fill="currentColor"/>
  <path d="M40 80c14-16 42-26 72-24" fill="none" stroke="var(--kertas-2)" stroke-width="3" stroke-linecap="round" opacity=".34"/>
  <ellipse cx="132" cy="72" rx="10" ry="16" transform="rotate(18 132 72)" fill="var(--okre)"/>
  <path d="M24 96c-8 6-12 12-14 20M46 106c-4 6-6 10-6 14M140 58c8-8 18-12 28-12" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round"/>
  <g fill="var(--daun)">
    <path d="M116 48c2-18 14-30 32-34-2 18-12 30-32 34Z"/>
    <path d="M104 50c-12-10-18-24-18-40 16 6 24 20 18 40Z"/>
  </g>"""
        case "serealia" if item.id == "PAW-06" =>
          """<path d="M80 112V48" fill="none" stroke="currentColor" stroke-width="2.8" stroke-linecap="round"/>
  <g fill="currentColor">
    <circle cx="80" cy="18" r="6"/><circle cx="68" cy="28" r="5.4"/><circle cx="92" cy="28" r="5.4"/>
    <circle cx="66" cy="42" r="5.4"/><circle cx="94" cy="42" r="5.4"/><circle cx="70" cy="54" r="5"/><circle cx="90" cy="54" r="5"/>
  </g>
  <g fill="var(--okre)">
    <circle cx="80" cy="30" r="5.8"/><circle cx="74" cy="44" r="5"/><circle cx="86" cy="44" r="5"/><circle cx="80" cy="56" r="4.6"/>
  </g>
  <path d="M80 86c-20-10-36-8-48 2 16 6 32 6 48-2Z" fill="var(--daun)"/>
  <path d="M80 98c20-12 38-12 52-2-16 8-34 8-52 2Z" fill="currentColor"/>"""
        case "serealia" =>
          """<path d="M80 114V24" fill="none" stroke="currentColor" stroke-width="2.4" stroke-linecap="round"/>
  <g stroke="currentColor" stroke-width="1.1" opacity=".5">
    <path d="M76 30 68 10M84 30l8-20M74 46 64 28M86 46l10-18M74 62 64 46M86 62l10-16M76 78 68 64M84 78l8-14"/>
  </g>
  <g fill="currentColor">
    <ellipse cx="74" cy="34" rx="5" ry="10" transform="rotate(24 74 34)"/>
    <ellipse cx="86" cy="34" rx="5" ry="10" transform="rotate(-24 86 34)"/>
    <ellipse cx="72" cy="52" rx="5" ry="10" transform="rotate(24 72 52)"/>
    <ellipse cx="88" cy="52" rx="5" ry="10" transform="rotate(-24 88 52)"/>
    <ellipse cx="72" cy="70" rx="5" ry="10" transform="rotate(24 72 70)"/>
    <ellipse cx="88" cy="70" rx="5" ry="10" transform="rotate(-24 88 70)"/>
  </g>
  <g fill="var(--okre)">
    <ellipse cx="73" cy="43" rx="4.4" ry="9" transform="rotate(24 73 43)"/>
    <ellipse cx="87" cy="43" rx="4.4" ry="9" transform="rotate(-24 87 43)"/>
    <ellipse cx="73" cy="61" rx="4.4" ry="9" transform="rotate(24 73 61)"/>
    <ellipse cx="87" cy="61" rx="4.4" ry="9" transform="rotate(-24 87 61)"/>
  </g>
  <path d="M80 104c-16-6-26-2-34 8 14 0 24-2 34-8ZM80 92c14-8 26-6 36 2-14 2-26 2-36-2Z" fill="var(--daun)"/>"""
        case _ =>
          """<path d="M80 112V36" fill="none" stroke="currentColor" stroke-width="2.6" stroke-linecap="round"/>
  <path d="M80 62c-24-4-38-20-42-44 24 4 40 20 42 44Z" fill="currentColor"/>
  <path d="M80 82c24-4 38-20 42-44-24 4-40 20-42 44Z" fill="var(--okre)"/>
  <path d="M80 104c-16-6-26-2-34 8 14 0 24-2 34-8Z" fill="var(--daun)"/>"""
    s"""<svg class="komoditas-svg" viewBox="0 0 160 120" aria-hidden="true" focusable="false">$motif</svg>"""

  /** Potongan melintang bangunan: garis lantai, satu teluk terisi, dan
    * tangkai palawija sebagai penggaris skala. Bukan foto, bukan ikon.
    */
  private def ilustrasiElevasi(): String =
    """<svg class="elevasi-svg" viewBox="0 0 420 260" role="img" aria-label="Potongan melintang gudang: garis lantai bertingkat dan tangkai palawija">
  <g stroke="currentColor" stroke-width="1.1" opacity=".34">
    <path d="M20 42h380M20 78h380M20 114h380M20 150h380M20 186h380M20 222h380"/>
    <path d="M20 42v180M92 42v180M164 42v180M236 42v180M308 42v180M380 42v180"/>
  </g>
  <rect x="164" y="78" width="72" height="108" fill="var(--okre)" opacity=".18"/>
  <rect x="164" y="78" width="72" height="108" fill="none" stroke="var(--okre)" stroke-width="1.4"/>
  <path d="M164 150h72M164 186h72" stroke="var(--okre)" stroke-width="1.1" opacity=".5"/>
  <g fill="none" stroke="currentColor" stroke-width="2.4" stroke-linecap="round">
    <path d="M300 222c2-38 4-74 4-110M316 222c0-42-2-80-8-118M332 222c4-36 10-70 18-102"/>
  </g>
  <g fill="currentColor">
    <ellipse cx="304" cy="96" rx="4" ry="8.4" transform="rotate(18 304 96)"/>
    <ellipse cx="310" cy="118" rx="4" ry="8.4" transform="rotate(-24 310 118)"/>
    <ellipse cx="300" cy="140" rx="3.8" ry="8" transform="rotate(30 300 140)"/>
    <ellipse cx="350" cy="106" rx="3.8" ry="8" transform="rotate(-28 350 106)"/>
    <ellipse cx="342" cy="130" rx="3.8" ry="8" transform="rotate(22 342 130)"/>
  </g>
  <g fill="var(--okre)">
    <ellipse cx="312" cy="104" rx="3.8" ry="8" transform="rotate(-12 312 104)"/>
    <ellipse cx="306" cy="130" rx="3.8" ry="8" transform="rotate(26 306 130)"/>
    <ellipse cx="336" cy="118" rx="3.6" ry="7.6" transform="rotate(-30 336 118)"/>
  </g>
  <path d="M20 222h380" stroke="currentColor" stroke-width="2"/>
</svg>"""

  // ---------------------------------------------------------------------------
  // Potongan bersama
  // ---------------------------------------------------------------------------

  private def tandaStok(status: StatusStok): String =
    val kelas = status match
      case StatusStok.Aman    => "aman"
      case StatusStok.Menipis => "menipis"
      case StatusStok.Habis   => "habis"
    s"""<span class="tanda $kelas"><i aria-hidden="true"></i>${status}</span>"""

  private def tandaPesanan(status: StatusPesanan): String =
    val kelas = status match
      case StatusPesanan.MenungguPengadaan => "menunggu-pengadaan"
      case StatusPesanan.Menunggu          => "menunggu"
      case StatusPesanan.Dikemas           => "dikemas"
      case StatusPesanan.Selesai           => "selesai"
      case StatusPesanan.Dibatalkan        => "dibatalkan"
    val label = status match
      case StatusPesanan.MenungguPengadaan => "Menunggu Pengadaan"
      case StatusPesanan.Dibatalkan        => "Dibatalkan"
      case lain                            => lain.toString
    s"""<span class="tanda $kelas"><i aria-hidden="true"></i>$label</span>"""

  private def kosong(teks: String): String = s"""<p class="kosong">${esc(teks)}</p>"""

  private def disabled(nilai: Boolean): String = if nilai then " disabled" else ""

  /** Nomor bagian mengikuti daftar isi perannya; rute dalam memakai nomor induk. */
  private def nomorBagian(halaman: Halaman): String =
    val daftar =
      if Halaman.menuAdmin.contains(halaman) then Halaman.menuAdmin else Halaman.menuPengguna
    val posisi = daftar.indexOf(halaman) + 1
    if posisi == 0 then "" else f"$posisi%02d"

  /** Kepala jalan yang sama untuk kerangka pembeli dan admin: bagian, maksud, tanggal. */
  private def kepalaJalan(model: Model, keterangan: String): String =
    val nomor = nomorBagian(model.halaman)
    val bagian =
      if nomor.isEmpty then esc(model.halaman.label)
      else s"$nomor &middot; ${esc(model.halaman.label)}"
    val tanggal =
      val isi = Format.tanggalIndonesia(model.tanggalServer)
      if isi.isEmpty then "" else s"""<span class="pita-tanggal">${esc(isi)}</span>"""
    s"""<div class="pita">
    <span class="pita-bagian">$bagian</span>
    <span class="pita-ket">$keterangan</span>
    $tanggal
  </div>"""

  /** Cap data di kaki lembar: kapan angka diambil dan terdiri dari apa. */
  private def capData(tanggal: String, butir: List[String]): String =
    val tanggalTeks = Format.tanggalIndonesia(tanggal)
    val awal = if tanggalTeks.isEmpty then Nil else List(s"Data per ${esc(tanggalTeks)}")
    s"""<p class="cap-data">${(awal ++ butir).mkString(" &middot; ")}</p>"""


  private def kelasKategori(kategori: String): String =
    kategori.toLowerCase match
      case "beras"    => "beras"
      case "jagung"   => "jagung"
      case "kacang"   => "kacang"
      case "umbi"     => "umbi"
      case "serealia" => "serealia"
      case _          => "lain"

  private def pesanAktif(model: Model): String =
    model.pesan match
      case None => ""
      case Some(pesan) =>
        val kelas = pesan.jenis match
          case JenisPesan.Sukses => "sukses"
          case JenisPesan.Info   => "info"
          case JenisPesan.Galat  => "galat"
        s"""<div class="pesan $kelas" role="status" aria-live="polite">
  <span>${esc(pesan.teks)}</span>
  <button type="button" class="pesan-tutup" data-aksi="tutup-pesan" aria-label="Tutup pesan">&times;</button>
</div>"""

  private def kerangkaMemuat(): String =
    s"""<section class="memuat" aria-busy="true">
  <p class="rubrik">Menghubungkan</p>
  <h1>Memuat data dari server&hellip;</h1>
  <div class="memuat-garis"><span></span><span></span><span></span></div>
</section>"""

  private def kerangkaGalat(model: Model): String =
    val teks = model.galatMuat.getOrElse("Data tidak dapat dimuat.")
    s"""<section class="galat">
  <p class="rubrik">Koneksi terputus</p>
  <h1>Server tidak dapat dihubungi</h1>
  <p>${esc(teks)}</p>
  <p class="redup">Pastikan backend Cask berjalan dan sesi Anda masih aktif, lalu coba lagi.</p>
  <div class="galat-aksi">
    <button type="button" class="tombol utama" data-aksi="muat">Coba muat ulang</button>
    <button type="button" class="tombol" data-aksi="keluar">Keluar</button>
  </div>
</section>"""

  // ---------------------------------------------------------------------------
  // Render utama
  // ---------------------------------------------------------------------------

  def render(model: Model): String =
    model.pengguna match
      case None => kerangkaAuth(model, isiAuth(model))
      case Some(pengguna) if pengguna.peran == Peran.Admin =>
        kerangkaAdmin(model, isiAdmin(model))
      case Some(_) => kerangkaPengguna(model, isiPengguna(model))

  private def isiAuth(model: Model): String =
    if model.halaman == Halaman.Daftar then halamanDaftar(model) else halamanMasuk(model)

  private def isiPengguna(model: Model): String =
    if model.memuat && model.katalog.isEmpty then kerangkaMemuat()
    else if model.galatMuat.nonEmpty then kerangkaGalat(model)
    else
      model.halaman match
        case Halaman.Etalase     => etalase(model)
        case Halaman.Produk      => produk(model)
        case Halaman.Keranjang   => keranjang(model)
        case Halaman.Checkout    => checkout(model)
        case Halaman.PesananSaya => pesananSaya(model)
        case _                   => etalase(model)

  private def isiAdmin(model: Model): String =
    model.admin match
      case None if model.memuat => kerangkaMemuat()
      case None                 => kerangkaGalat(model)
      case Some(_) =>
        model.halaman match
          case Halaman.Dashboard  => dashboard(model)
          case Halaman.Inventaris => inventaris(model)
          case Halaman.Pengadaan  => pengadaan(model)
          case Halaman.Pesanan    => halamanPesanan(model)
          case Halaman.Pengemasan => pengemasan(model)
          case Halaman.Riwayat    => riwayat(model)
          case _                  => dashboard(model)

  // ---------------------------------------------------------------------------
  // Autentik: sampul jurnal di kiri, lembar formulir di kanan
  // ---------------------------------------------------------------------------

  private def kerangkaAuth(model: Model, isiHalaman: String): String =
    s"""<div class="sampul">
  <section class="sampul-kiri">
    <header class="sampul-kepala">
      ${kunciMerek("#/masuk", "PalawijoHub, halaman masuk", "Bursa palawija B2B")}
      <span class="sampul-edisi">Toko offline &middot; data langsung</span>
    </header>
    <div class="sampul-judul">
      <p class="rubrik">Katalog &amp; catatan</p>
      <h1>Palawija tercatat per lot, dari pengadaan sampai karung.</h1>
      <p class="sampul-lead">Admin memegang stok dan mencarikan barang dari pemasok. Anda memesan dari sistem yang sama, dengan harga dan sisa lot yang benar-benar tercatat.</p>
    </div>
    <div class="sampul-piring">
      ${ilustrasiElevasi()}
      <p class="piring-ket">Potongan gudang &middot; teluk penyimpanan dan tangkai palawija sebagai skala</p>
    </div>
    <ol class="sampul-catatan">
      <li><span>01</span><div><strong>Pemasok mencatat stok</strong><p>Setiap pembelian masuk jadi lot dengan harga beli dan tanggalnya sendiri.</p></div></li>
      <li><span>02</span><div><strong>Anda memesan per kilogram</strong><p>Sisa lot dan harga per kg dibaca dari catatan yang sama, bukan disalin.</p></div></li>
      <li><span>03</span><div><strong>Admin mengemas 50 kg</strong><p>Stok dipotong FIFO, pesanan berjalan Menunggu &rarr; Dikemas &rarr; Selesai.</p></div></li>
    </ol>
  </section>
  <main class="lembar-auth">
    <div class="lembar-folio"><span>Formulir akses</span><span>PalawijoHub</span></div>
    ${pesanAktif(model)}
    $isiHalaman
  </main>
</div>"""

  private def halamanMasuk(model: Model): String =
    s"""<div class="lembar-isi">
  <p class="rubrik">Masuk</p>
  <h2>Masuk ke PalawijoHub</h2>
  <p class="lembar-intro">Seluruh fitur memerlukan login; identitas ditentukan server dari sesi.</p>
  <div class="formulir">
    <label class="isian">
      <span>Email</span>
      <input id="email" type="email" data-draft="email" data-submit="masuk" value="${esc(model.draft.email)}" autocomplete="email" placeholder="nama@toko.id">
    </label>
    <label class="isian">
      <span>Kata sandi</span>
      <input id="sandi" type="password" data-draft="sandi" data-submit="masuk" value="${esc(model.draft.sandi)}" autocomplete="current-password">
    </label>
    <button type="button" class="tombol utama blok" data-aksi="masuk"${disabled(model.mengirim)}>${if model.mengirim then "Memproses&hellip;" else "Masuk"}</button>
  </div>
  <div class="akun-demo">
    <p class="rubrik">Akun demo</p>
    <div class="demo-baris"><span>Admin</span><code>admin@palawijohub.id</code><code>admin123</code></div>
    <div class="demo-baris"><span>Toko</span><code>toko@palawijohub.id</code><code>toko123</code></div>
  </div>
  <p class="lembar-alt">Belum punya akun? <a href="#/daftar">Daftar</a></p>
</div>"""

  private def halamanDaftar(model: Model): String =
    s"""<div class="lembar-isi">
  <p class="rubrik">Daftar</p>
  <h2>Daftar akun toko</h2>
  <p class="lembar-intro">Pendaftaran membuat akun pemilik toko offline. Admin dikelola sistem.</p>
  <div class="formulir">
    <label class="isian">
      <span>Nama toko</span>
      <input id="namatoko" type="text" maxlength="80" data-draft="namatoko" value="${esc(model.draft.namaToko)}" placeholder="contoh Toko Maju Jaya">
    </label>
    <label class="isian">
      <span>Email</span>
      <input id="email-daftar" type="email" data-draft="email" data-submit="daftar" value="${esc(model.draft.email)}" autocomplete="email" placeholder="nama@toko.id">
    </label>
    <label class="isian">
      <span>Kata sandi (minimal 6 karakter)</span>
      <input id="sandi-daftar" type="password" data-draft="sandi" data-submit="daftar" value="${esc(model.draft.sandi)}" autocomplete="new-password">
    </label>
    <button type="button" class="tombol utama blok" data-aksi="daftar"${disabled(model.mengirim)}>${if model.mengirim then "Memproses&hellip;" else "Daftar"}</button>
  </div>
  <p class="lembar-alt">Sudah punya akun? <a href="#/masuk">Masuk</a></p>
</div>"""

  // ---------------------------------------------------------------------------
  // Kerangka pengguna: jurnal lapangan
  // ---------------------------------------------------------------------------

  private def kerangkaPengguna(model: Model, isiHalaman: String): String =
    val pengguna = model.pengguna.map(p => esc(p.nama)).getOrElse("")
    val totalStok = model.katalog.foldLeft(0.0)((total, baris) => total + baris.stokKg)
    s"""<div class="jurnal">
<header class="jurnal-kepala">
  ${kepalaJalan(model, "Stok dan harga mengikuti lot yang tercatat admin")}
  <div class="jurnal-baris">
    ${kunciMerek("#/etalase", "PalawijoHub, ke etalase", "Pasar palawija B2B")}
    <label class="jurnal-cari">
      <span class="rubrik">Cari</span>
      <input id="cari-etalase" type="search" data-draft="carietalase" value="${esc(model.draft.cariEtalase)}" placeholder="Beras, jagung, kedelai&hellip;" autocomplete="off" aria-label="Cari produk">
    </label>
    <nav class="jurnal-nav" aria-label="Navigasi pengguna">
      ${Halaman.menuPengguna
        .map(halaman =>
          val nomor = nomorBagian(halaman)
          val aktif = model.halaman == halaman
          val tanda = if aktif then " class=\"aktif\" aria-current=\"page\"" else ""
          s"""<a href="#/${halaman.slug}"$tanda><span class="nav-no">$nomor</span>${halaman.label}</a>"""
        )
        .mkString("\n      ")}
    </nav>
    <div class="jurnal-aksi">
      <a class="keranjang-taut" href="#/keranjang" aria-label="Keranjang, ${model.keranjang.size} produk">
        <span>Keranjang</span>
        <span class="cart-badge">${model.keranjang.size}</span>
      </a>
      <span class="jurnal-akun"><strong>$pengguna</strong><small>Pemilik toko</small></span>
      <button type="button" class="tautan-aksi" data-aksi="keluar"${disabled(model.mengirim)}>Keluar</button>
    </div>
  </div>
</header>
<main class="jurnal-utama">
  ${pesanAktif(model)}
  $isiHalaman
</main>
<footer class="jurnal-kaki">
  <p><strong>PalawijoHub</strong> &middot; pasar palawija untuk pemilik toko offline.</p>
  ${capData(
      model.tanggalServer,
      List(s"${model.katalog.size} komoditas", s"${stok(totalStok)} kg tersedia", "harga mengikuti lot")
    )}
</footer>
</div>"""

  private def komoditasItem(model: Model, id: String, nama: String): Komoditas =
    model.katalog.find(_.komoditas.id == id).map(_.komoditas).getOrElse(Komoditas(id, nama, "", 0.0, 0.0))

  // ---------------------------------------------------------------------------
  // Etalase: indeks spesimen
  // ---------------------------------------------------------------------------

  private def katalogTerlihat(model: Model): List[Api.ItemKatalog] =
    val setelahCari = InventoryLogic.cariKomoditas(
      model.katalog.map(baris => RingkasanStok(baris.komoditas, baris.stokKg, 0.0, baris.status)),
      InventoryLogic.predikatCari(model.draft.cariEtalase, None)
    )
    val cocok = setelahCari.map(baris => baris.komoditas.id).toSet
    val hasil = model.katalog.filter(baris => cocok(baris.komoditas.id))
    if model.kategoriEtalase == "Semua" then hasil
    else hasil.filter(_.komoditas.kategori == model.kategoriEtalase)

  private def etalase(model: Model): String =
    val tampil = katalogTerlihat(model)
    val kategori = model.katalog.map(_.komoditas.kategori).distinct.sorted
    val totalStok = tampil.foldLeft(0.0)((total, baris) => total + baris.stokKg)
    val totalStokSemua = model.katalog.foldLeft(0.0)((total, baris) => total + baris.stokKg)
    val adaFilter = model.kategoriEtalase != "Semua" || model.draft.cariEtalase.trim.nonEmpty

    val indeks = ("Semua" :: kategori)
      .zipWithIndex
      .map { case (nama, urutan) =>
        val aktif = model.kategoriEtalase == nama
        s"""<button type="button" class="indeks-baris${if aktif then " aktif" else ""}" data-aksi="pilih-kategori" data-nilai="${esc(nama)}" aria-pressed="$aktif">
  <span class="indeks-no">${if urutan == 0 then "00" else f"$urutan%02d"}</span>
  <span class="indeks-nama">${esc(nama)}</span>
  <span class="indeks-jumlah">${if nama == "Semua" then model.katalog.size else model.katalog.count(_.komoditas.kategori == nama)}</span>
</button>"""
      }
      .mkString("\n      ")

    val daftar =
      if tampil.isEmpty then
        s"""<div class="kosong-aksi">
  <strong>Tidak ada spesimen yang cocok</strong>
  <p>Coba kata kunci lain atau tampilkan semua kategori.</p>
  <button type="button" class="tombol kecil" data-aksi="reset-etalase">Reset filter</button>
</div>"""
      else
        s"""<div class="spesimen-daftar">
    ${tampil.zipWithIndex.map((baris, i) => lembarSpesimen(baris, i + 1)).mkString("\n    ")}
  </div>"""

    s"""<section class="etalase-kepala">
  <div class="etalase-judul">
    <p class="rubrik">Indeks komoditas &middot; ${model.katalog.size} jenis</p>
    <h1>Katalog palawija, dicatat per lot.</h1>
    <p class="etalase-lead">Setiap jenis punya kode, kategori, dan sisa stok yang dapat ditelusuri. Harga per kilogram mengikuti lot yang tercatat; tidak ada angka yang dikarang.</p>
  </div>
  <dl class="etalase-angka">
    <div><dt>Stok tersedia</dt><dd>${stok(totalStokSemua)}<i>kg</i></dd></div>
    <div><dt>Komoditas</dt><dd>${model.katalog.size}<i>jenis</i></dd></div>
    <div><dt>Alokasi</dt><dd class="kata">FIFO</dd></div>
  </dl>
</section>
<div class="etalase-badan">
  <aside class="indeks" aria-label="Indeks kategori">
    <p class="rubrik">Kunci kategori</p>
    <div class="indeks-daftar" role="group" aria-label="Filter kategori">
      $indeks
    </div>
    <p class="indeks-catatan">Angka di kanan adalah jumlah komoditas per kategori.</p>
  </aside>
  <section class="spesimen" aria-label="Daftar komoditas">
    <div class="spesimen-kepala">
      <p class="rubrik">${if adaFilter then s"Tampil ${tampil.size} dari ${model.katalog.size}" else s"${model.katalog.size} lembar"}</p>
      <p class="spesimen-total">Total tampil <strong>${stok(totalStok)} kg</strong></p>
      ${if adaFilter then s"""<button type="button" class="tautan-aksi" data-aksi="reset-etalase">Reset filter</button>""" else ""}
    </div>
    $daftar
  </section>
</div>"""

  private def lembarSpesimen(baris: Api.ItemKatalog, urutan: Int): String =
    val item = baris.komoditas
    val habis = baris.stokKg <= 0.0
    s"""<article class="spesimen-lembar">
  <div class="spesimen-no">${f"$urutan%02d"}</div>
  <a class="spesimen-piring kat-${kelasKategori(item.kategori)}" href="#/produk/${esc(item.id)}" aria-label="Lihat detail ${esc(item.nama)}">
    ${ilustrasiKomoditas(item)}
  </a>
  <div class="spesimen-isi">
    <p class="spesimen-takson">${esc(item.kategori)} &middot; ${esc(item.id)}</p>
    <h2 class="spesimen-nama"><a href="#/produk/${esc(item.id)}">${esc(item.nama)}</a></h2>
    <dl class="spesimen-data">
      <div><dt>Harga</dt><dd>${rupiah(item.hargaJualPerKg)}<small>/kg</small></dd></div>
      <div><dt>Sisa lot</dt><dd>${stok(baris.stokKg)} kg</dd></div>
    </dl>
  </div>
  <div class="spesimen-kaki">
    ${tandaStok(baris.status)}
    <button type="button" class="tombol kecil" data-aksi="tambah-keranjang" data-id="${esc(item.id)}" data-qty="1" aria-label="Tambah ${esc(item.nama)} ke keranjang"${disabled(habis)}>${if habis then "Habis" else "Tambah"}</button>
  </div>
</article>"""

  private def produk(model: Model): String =
    model.katalog.find(_.komoditas.id == model.komoditasDipilih.getOrElse("")) match
      case None =>
        s"""<section class="lembar-produk">
  <nav class="remah" aria-label="Jejak navigasi"><a href="#/etalase">Etalase</a><span aria-hidden="true">/</span><strong>Komoditas</strong></nav>
  <div class="kosong-aksi">
    <strong>Komoditas tidak ditemukan</strong>
    <p>Komoditas mungkin sudah tidak ada di katalog.</p>
    <a class="tombol utama kecil" href="#/etalase">Kembali ke etalase</a>
  </div>
</section>"""
      case Some(baris) =>
        val item = baris.komoditas
        val habis = baris.stokKg <= 0.0
        val qty = Validasi.bacaAngka(model.draft.qtyEtalase).filter(Validasi.angkaPositif)
        val subtotal = qty.map(q => q * item.hargaJualPerKg).map(rupiah).getOrElse("-")
        s"""<section class="lembar-produk">
  <nav class="remah" aria-label="Jejak navigasi">
    <a href="#/etalase">Etalase</a><span aria-hidden="true">/</span><span>${esc(item.kategori)}</span><span aria-hidden="true">/</span><strong>${esc(item.nama)}</strong>
  </nav>
  <div class="lembar-grid">
    <figure class="lembar-piring kat-${kelasKategori(item.kategori)}">
      ${ilustrasiKomoditas(item)}
      <figcaption><span>${esc(item.id)}</span><span>Lembar ${esc(item.kategori)}</span></figcaption>
    </figure>
    <div class="lembar-utama">
      <p class="rubrik">Lembar komoditas &middot; ${esc(item.kategori)}</p>
      <h1>${esc(item.nama)}</h1>
      <dl class="taksonomi">
        <div><dt>Kode</dt><dd>${esc(item.id)}</dd></div>
        <div><dt>Kategori</dt><dd>${esc(item.kategori)}</dd></div>
        <div><dt>Status</dt><dd>${tandaStok(baris.status)}</dd></div>
      </dl>
      <div class="beli">
        <p class="beli-harga">${rupiah(item.hargaJualPerKg)}<small>/ kg</small></p>
        <p class="beli-stok">${if habis then "Stok habis. Batch baru muncul setelah pengadaan dicatat admin." else s"Stok tersedia <b>${stok(baris.stokKg)} kg</b>."}</p>
        <div class="beli-baris">
          <label class="isian">
            <span>Jumlah (kg)</span>
            <input id="qty-etalase" class="isian-qty" type="number" min="0" step="0.1" inputmode="decimal" data-draft="qtyetalase" value="${esc(model.draft.qtyEtalase)}">
          </label>
          <p class="beli-subtotal"><span>Subtotal</span><strong>$subtotal</strong></p>
        </div>
        <div class="beli-aksi">
          <button type="button" class="tombol utama besar" data-aksi="tambah-keranjang" data-id="${esc(item.id)}"${disabled(habis)}>Tambah ke keranjang</button>
          <a class="tombol besar" href="#/keranjang">Lihat keranjang</a>
        </div>
      </div>
    </div>
  </div>
  <div class="lembar-catatan">
    <section>
      <h2>Rincian komoditas</h2>
      <p>${esc(item.nama)} dijual per kilogram. Setiap pesanan divalidasi atomik: bila satu item kurang, pesanan tidak diproses sebagian.</p>
      <dl class="rincian-baris">
        <div><dt>Stok tersedia</dt><dd>${stok(baris.stokKg)} kg</dd></div>
        <div><dt>Harga jual</dt><dd>${rupiah(item.hargaJualPerKg)} / kg</dd></div>
        <div><dt>Penjual</dt><dd>PalawijoHub &middot; admin pemilik stok</dd></div>
      </dl>
    </section>
    <section>
      <h2>Diskon volume</h2>
      <dl class="diskon-baris">
        ${SalesLogic.tabelDiskon.map(a => s"<div><dt>${a.label}</dt><dd>otomatis pada total berat pesanan</dd></div>").mkString("\n        ")}
      </dl>
      <p class="redup kecil">Pembayaran dan pengiriman disepakati langsung dengan admin.</p>
    </section>
  </div>
</section>"""

  // ---------------------------------------------------------------------------
  // Keranjang dan checkout
  // ---------------------------------------------------------------------------

  private def ringkasanKeranjang(model: Model): String =
    val (subtotal, diskon, total) = State.totalKeranjang(model)
    val items = State.keranjangTerkini(model)
    val totalKg = items.foldLeft(0.0)((t, item) => t + item.qtyKg)
    val aturan = SalesLogic.aturanBerlaku(totalKg).map(a => s"${a.label} berlaku").getOrElse("Belum ada diskon volume")
    val diskonBaris = if diskon > 0.0 then s"""<div class="hitung-baris"><dt>Diskon volume</dt><dd>&minus;${rupiah(diskon)}</dd></div>""" else ""
    s"""<dl class="hitung">
  <div class="hitung-baris"><dt>Total berat</dt><dd>${stok(totalKg)} kg</dd></div>
  <div class="hitung-baris"><dt>Subtotal</dt><dd>${rupiah(subtotal)}</dd></div>
  $diskonBaris
  <p class="hitung-aturan">$aturan</p>
  <div class="hitung-baris bersih"><dt>Total tagihan</dt><dd>${rupiah(total)}</dd></div>
</dl>"""

  private def keranjang(model: Model): String =
    val stokPerItem = model.katalog.map(baris => baris.komoditas.id -> baris.stokKg).toMap
    val namaPerItem = model.katalog.map(baris => baris.komoditas.id -> baris.komoditas.nama).toMap

    val isi =
      if model.keranjang.isEmpty then
        s"""<div class="kosong-aksi">
  <strong>Keranjang masih kosong</strong>
  <p>Pilih palawija dari etalase, lalu atur jumlahnya di sini.</p>
  <a class="tombol utama kecil" href="#/etalase">Mulai belanja</a>
</div>"""
      else
        val barang = State.keranjangTerkini(model)
          .map { item =>
            val namaItem = namaPerItem.getOrElse(item.komoditasId, item.komoditasId)
            val kom = komoditasItem(model, item.komoditasId, namaItem)
            val tersedia = stokPerItem.getOrElse(item.komoditasId, 0.0)
            val penuh = item.qtyKg >= tersedia
            s"""<article class="keranjang-baris">
  <a class="keranjang-piring kat-${kelasKategori(kom.kategori)}" href="#/produk/${esc(item.komoditasId)}" aria-label="Lihat ${esc(namaItem)}">${ilustrasiKomoditas(kom)}</a>
  <div class="keranjang-nama">
    <span class="keranjang-kode">${esc(item.komoditasId)}</span>
    <a href="#/produk/${esc(item.komoditasId)}">${esc(namaItem)}</a>
    <span class="keranjang-meta">stok ${stok(tersedia)} kg &middot; ${rupiah(item.hargaPerKg)} / kg</span>
  </div>
  <div class="keranjang-qty">
    <div class="langkah-qty" role="group" aria-label="Jumlah ${esc(namaItem)}">
      <button type="button" data-aksi="ubah-qty-keranjang" data-id="${esc(item.komoditasId)}" data-delta="-1" aria-label="Kurangi jumlah ${esc(namaItem)}"${disabled(item.qtyKg <= 0.1)}>&minus;</button>
      <span>${stok(item.qtyKg)} kg</span>
      <button type="button" data-aksi="ubah-qty-keranjang" data-id="${esc(item.komoditasId)}" data-delta="1" aria-label="Tambah jumlah ${esc(namaItem)}"${disabled(penuh)}>+</button>
    </div>
  </div>
  <p class="keranjang-subtotal">${rupiah(item.qtyKg * item.hargaPerKg)}</p>
  <button type="button" class="tautan-aksi" data-aksi="hapus-item" data-id="${esc(item.komoditasId)}" aria-label="Hapus ${esc(namaItem)} dari keranjang">Hapus</button>
</article>"""
          }
          .mkString("\n    ")

        val (_, diskon, total) = State.totalKeranjang(model)
        val diskonBaris = if diskon > 0.0 then s"""<div class="hitung-baris"><dt>Diskon volume</dt><dd>&minus;${rupiah(diskon)}</dd></div>""" else ""
        s"""<div class="keranjang-buku">
  <div class="keranjang-kepala" aria-hidden="true">
    <span>Komoditas</span><span>Jumlah</span><span>Subtotal</span><span></span>
  </div>
  $barang
  <div class="keranjang-total">
    <button type="button" class="tautan-aksi" data-aksi="kosongkan-keranjang">Hapus semua</button>
    <dl class="hitung hitung-sempit">
      <div class="hitung-baris"><dt>Total (${model.keranjang.size} produk)</dt><dd>${rupiah(total)}</dd></div>
      $diskonBaris
    </dl>
    <a class="tombol utama" href="#/checkout">Checkout</a>
  </div>
</div>"""

    s"""<section class="halaman-sempit">
  <nav class="remah" aria-label="Jejak navigasi">
    <a href="#/etalase">Etalase</a><span aria-hidden="true">/</span><strong>Keranjang</strong>
  </nav>
  <header class="halaman-kepala">
    <div><p class="rubrik">Belanja</p><h1>Keranjang</h1></div>
    <p class="halaman-ket">Periksa jumlah, lalu lanjutkan ke checkout. Diskon volume dihitung dari total berat.</p>
  </header>
  $isi
</section>"""

  private def panelKekurangan(model: Model): String =
    if model.kekurangan.isEmpty then ""
    else
      val baris = model.kekurangan
        .map(k =>
          s"""<div class="kurang-baris">
  <span class="kurang-nama">${esc(k.nama)}</span>
  <span><i>diminta</i>${stok(k.dimintaKg)} kg</span>
  <span><i>tersedia</i>${stok(k.tersediaKg)} kg</span>
  <strong><i>kurang</i>${stok(k.kekuranganKg)} kg</strong>
</div>"""
        )
        .mkString("\n      ")
      s"""<aside class="kurang" role="alert">
  <div class="kurang-kepala">
    <p class="rubrik">Sinyal stok</p>
    <h2>Stok tidak mencukupi</h2>
    <p>Tidak ada data yang berubah. Pilih tindakan di bawah.</p>
  </div>
  <div class="kurang-daftar">
      $baris
  </div>
  <div class="kurang-aksi">
    <button type="button" class="tombol utama" data-aksi="checkout-wait"${disabled(model.mengirim)}>Tunggu pengadaan</button>
    <button type="button" class="tombol" data-aksi="batal-checkout"${disabled(model.mengirim)}>Batalkan pesanan</button>
  </div>
  <p class="kurang-ket">Tunggu pengadaan: pesanan disimpan berstatus <strong>Menunggu Pengadaan</strong> dengan harga satuan dan diskon yang sudah dibekukan; stok belum dipotong dan admin akan mencarikan barang dari pemasok. Batalkan: tidak ada pesanan yang dibuat.</p>
</aside>"""

  private def checkout(model: Model): String =
    if model.keranjang.isEmpty then
      s"""<section class="halaman-sempit">
  <div class="kosong-aksi">
    <strong>Keranjang masih kosong</strong>
    <p>Checkout membutuhkan minimal satu produk.</p>
    <a class="tombol utama kecil" href="#/etalase">Kembali ke etalase</a>
  </div>
</section>"""
    else
      val namaPerItem = model.katalog.map(baris => baris.komoditas.id -> baris.komoditas.nama).toMap
      val barang = State.keranjangTerkini(model)
        .map { item =>
          val namaItem = namaPerItem.getOrElse(item.komoditasId, item.komoditasId)
          val kom = komoditasItem(model, item.komoditasId, namaItem)
          s"""<li class="checkout-baris">
  <span class="checkout-piring kat-${kelasKategori(kom.kategori)}" aria-hidden="true">${ilustrasiKomoditas(kom)}</span>
  <span class="checkout-nama"><strong>${esc(namaItem)}</strong><small>${stok(item.qtyKg)} kg &times; ${rupiah(item.hargaPerKg)} / kg</small></span>
  <strong class="checkout-nilai">${rupiah(item.qtyKg * item.hargaPerKg)}</strong>
</li>"""
        }
        .mkString("\n        ")

      s"""<section class="halaman-sempit">
  <nav class="remah" aria-label="Jejak navigasi">
    <a href="#/etalase">Etalase</a><span aria-hidden="true">/</span><a href="#/keranjang">Keranjang</a><span aria-hidden="true">/</span><strong>Checkout</strong>
  </nav>
  <header class="halaman-kepala">
    <div><p class="rubrik">Checkout</p><h1>Selesaikan pesanan</h1></div>
    <p class="halaman-ket">Server memeriksa stok seluruh item secara atomik saat pesanan dikirim.</p>
  </header>
  <div class="checkout-grid">
    <div class="checkout-utama">
      ${panelKekurangan(model)}
      <section class="checkout-langkah">
        <p class="rubrik">01 &middot; Pemesan</p>
        <h2>Pesanan atas nama toko Anda</h2>
        <p class="redup">Nama toko pada akun dipakai sebagai nama pemesan; identitas ditentukan dari sesi server.</p>
      </section>
      <section class="checkout-langkah">
        <div class="langkah-kepala">
          <div><p class="rubrik">02 &middot; Isi</p><h2>Produk pesanan</h2></div>
          <a class="tautan-aksi" href="#/keranjang">Ubah</a>
        </div>
        <ul class="checkout-items">
        $barang
        </ul>
      </section>
      <section class="checkout-langkah">
        <p class="rubrik">03 &middot; Bayar</p>
        <h2>COD / transfer bank</h2>
        <p class="redup">Waktu dan cara pembayaran disepakati dengan admin setelah pesanan tercatat.</p>
      </section>
    </div>
    <aside class="checkout-ringkas">
      <p class="rubrik">Ringkasan</p>
      <h2>Total pesanan</h2>
      ${ringkasanKeranjang(model)}
      <button type="button" class="tombol utama blok besar" data-aksi="kirim-checkout"${disabled(model.mengirim)}>${if model.mengirim then "Memproses&hellip;" else "Buat pesanan"}</button>
      <a class="tautan-aksi" href="#/keranjang">&larr; Kembali ke keranjang</a>
    </aside>
  </div>
</section>"""

  // ---------------------------------------------------------------------------
  // Pesanan Saya: lembar pesanan
  // ---------------------------------------------------------------------------

  private def pesananSaya(model: Model): String =
    val daftar =
      if model.pesananSaya.isEmpty then
        kosong("Belum ada pesanan. Mulai dari etalase, lalu lakukan checkout.")
      else
        s"""<div class="nota-daftar">
    ${model.pesananSaya.map(notaPesanan(_, model.mengirim)).mkString("\n    ")}
  </div>"""
    s"""<section class="halaman">
  <header class="halaman-kepala">
    <div><p class="rubrik">Pesanan Saya</p><h1>Riwayat pesanan toko Anda</h1></div>
    <a class="tombol" href="#/etalase">Belanja lagi</a>
  </header>
  <p class="halaman-ket">Harga satuan dan diskon dibekukan saat checkout. Pesanan Menunggu Pengadaan dapat Anda batalkan kapan saja.</p>
  $daftar
</section>"""

  private def notaPesanan(pesanan: Api.PesananUser, mengirim: Boolean): String =
    val baris = pesanan.items
      .map(item =>
        s"""<li><span>${esc(item.nama)}</span><strong>${stok(item.qtyKg)} kg</strong><small>${rupiah(item.hargaPerKg)} / kg</small></li>"""
      )
      .mkString("\n      ")
    val total = pesanan.subtotal - pesanan.diskon
    val diskonBaris =
      if pesanan.diskon > 0.0 then s"""<div><dt>Diskon volume</dt><dd>&minus;${rupiah(pesanan.diskon)}</dd></div>"""
      else ""
    val aksi =
      if pesanan.status == StatusPesanan.MenungguPengadaan then
        s"""<button type="button" class="tombol kecil bahaya" data-aksi="batalkan-pesanan" data-id="${esc(pesanan.id)}"${disabled(mengirim)}>Batalkan</button>"""
      else ""
    s"""<article class="nota">
  <div class="nota-kepala">
    <p class="nota-id">${esc(pesanan.id)}</p>
    <p class="nota-tanggal">${esc(Format.tanggalIndonesia(pesanan.tanggal))}</p>
    ${tandaPesanan(pesanan.status)}
  </div>
  <ul class="nota-item">$baris</ul>
  <div class="nota-kaki">
    <dl class="nota-hitung">
      <div><dt>Subtotal</dt><dd>${rupiah(pesanan.subtotal)}</dd></div>
      $diskonBaris
      <div class="bersih"><dt>Total</dt><dd>${rupiah(total)}</dd></div>
    </dl>
    <div class="nota-aksi">$aksi</div>
  </div>
</article>"""

  // ---------------------------------------------------------------------------
  // Kerangka admin: meja operasional
  // ---------------------------------------------------------------------------

  private def ikonHalaman(halaman: Halaman): String =
    val isi = halaman match
      case Halaman.Dashboard  => """<path d="M4 20V10M10 20V4M16 20v-7M22 20H2"/>"""
      case Halaman.Inventaris => """<path d="M3 7.5 12 3l9 4.5-9 4.5-9-4.5Z"/><path d="M3 12l9 4.5 9-4.5"/><path d="M3 16.5 12 21l9-4.5"/>"""
      case Halaman.Pengadaan  => """<path d="M4 7h16l-1.5 13h-13L4 7Z"/><path d="M8 7V5a4 4 0 0 1 8 0v2"/><path d="M12 11v5"/><path d="M9.5 13.5h5"/>"""
      case Halaman.Pesanan    => """<path d="M6 3h12v18l-3-2-3 2-3-2-3 2V3Z"/><path d="M9 8h6"/><path d="M9 12h6"/>"""
      case Halaman.Pengemasan => """<path d="M3 8.5 12 4l9 4.5v7L12 20l-9-4.5v-7Z"/><path d="M3 8.5 12 13l9-4.5"/><path d="M12 13v7"/>"""
      case Halaman.Riwayat    => """<path d="M4 5h16v15H4z"/><path d="M8 3v4"/><path d="M16 3v4"/><path d="M4 10h16"/><path d="M8 14h3"/><path d="M8 17h6"/>"""
      case _                  => """<circle cx="12" cy="12" r="8"/>"""
    s"""<svg viewBox="0 0 24 24" width="18" height="18" fill="none" stroke="currentColor" stroke-width="1.7" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true">$isi</svg>"""

  private def kerangkaAdmin(model: Model, isiHalaman: String): String =
    val admin = model.pengguna.map(p => esc(p.nama)).getOrElse("Admin")
    val menungguKemas = model.admin.map(_.state.pesanan.count(_.status == StatusPesanan.Menunggu)).getOrElse(0)
    val menungguPengadaan = model.admin.map(_.state.pesanan.count(_.status == StatusPesanan.MenungguPengadaan)).getOrElse(0)
    val lotAktif = model.admin.map(_.state.lots.count(_.sisaKg > 0)).getOrElse(0)
    val jumlahPesanan = model.admin.map(_.state.pesanan.size).getOrElse(0)
    s"""<input type="checkbox" id="nav-admin" class="nav-saklar" aria-label="Tampilkan atau sembunyikan navigasi admin">
<label class="nav-latar" for="nav-admin" aria-hidden="true"></label>
<div class="meja">
  <header class="meja-kepala">
    ${kepalaJalan(model, "Meja operasional &middot; gudang dan pesanan")}
    <div class="meja-baris">
      ${kunciMerek("#/dashboard", "PalawijoHub, ke dashboard admin", "Meja operasional")}
      <p class="meja-lokasi">${if model.admin.isEmpty then "Menghubungkan" else "Tersambung"}</p>
      <div class="meja-akun">
        <span class="jurnal-akun"><strong>$admin</strong><small>Admin &middot; pemilik stok</small></span>
        <button type="button" class="tautan-aksi" data-aksi="keluar"${disabled(model.mengirim)}>Keluar</button>
      </div>
    </div>
    <nav class="rel" id="sidebar-admin" aria-label="Navigasi admin">
      <label class="nav-burger" for="nav-admin" aria-label="Buka navigasi admin" aria-controls="sidebar-admin">
        <span></span><span></span><span></span><em>Menu</em>
      </label>
      <div class="rel-daftar">
        ${Halaman.menuAdmin.map(halamanSisi(model.halaman, _, menungguKemas, menungguPengadaan)).mkString("\n        ")}
      </div>
    </nav>
  </header>
  <main class="meja-utama">
    ${pesanAktif(model)}
    $isiHalaman
  </main>
  <footer class="meja-kaki">
    <p><strong>PalawijoHub</strong> &middot; meja operasional admin.</p>
    ${capData(model.tanggalServer, List(s"$lotAktif lot aktif", s"$jumlahPesanan pesanan tercatat", "FIFO dan HPP rata-rata tertimbang"))}
  </footer>
</div>"""

  private def halamanSisi(aktif: Halaman, halaman: Halaman, menungguKemas: Int, menungguPengadaan: Int): String =
    val kelas = if aktif == halaman then "rel-taut aktif" else "rel-taut"
    val tanda = if aktif == halaman then " aria-current=\"page\"" else ""
    val jumlah = halaman match
      case Halaman.Pengemasan => menungguKemas
      case Halaman.Pesanan    => menungguPengadaan
      case _                  => 0
    val lencana = if jumlah > 0 then s"""<span class="rel-hitung">$jumlah</span>""" else ""
    s"""<a class="$kelas" href="#/${halaman.slug}"$tanda><span class="nav-no">${nomorBagian(halaman)}</span><span class="rel-ikon">${ikonHalaman(halaman)}</span><span class="rel-teks">${halaman.label}</span>$lencana</a>"""

  // ---------------------------------------------------------------------------
  // Dashboard: elevasi gudang
  // ---------------------------------------------------------------------------

  private def adminState(model: Model): AppState =
    model.admin.map(_.state).getOrElse(DataAwal.state)

  /** Komposisi fungsi (artikel 4.8): state disusun menjadi DataDashboard,
    * lalu data dirender tanpa menyentuh state lagi.
    */
  private def dashboard(model: Model): String =
    val susunDanRender = ReportLogic.susunDashboard _ andThen renderDashboard
    susunDanRender(adminState(model))

  /** Murni atas data: dipanggil lewat komposisi di atas, juga dapat diuji
    * langsung tanpa state.
    */
  def renderDashboard(data: ReportLogic.DataDashboard): String =
    val rekap = data.rekap
    val perhatian = rekap.stokMenipis + rekap.pesananMenunggu + rekap.menungguPengadaan

    val bay =
      s"""<section class="elevasi" aria-label="Ringkasan utama">
  <div class="bay bay-lebar">
    <p class="bay-label">Nilai persediaan</p>
    <p class="bay-angka">${rupiah(rekap.totalAset)}</p>
    <p class="bay-catatan">${data.lotAktif} lot aktif &middot; HPP rata-rata tertimbang</p>
  </div>
  <div class="bay">
    <p class="bay-label">Omzet</p>
    <p class="bay-angka">${rupiah(rekap.omzet)}</p>
    <p class="bay-catatan">${data.jumlahPesanan} pesanan tercatat</p>
  </div>
  <div class="bay">
    <p class="bay-label">Laba bersih</p>
    <p class="bay-angka">${rupiah(rekap.laba)}</p>
    <p class="bay-catatan">Setelah HPP, diskon, dan karung</p>
  </div>
  <div class="bay bay-sempit">
    <p class="bay-label">Perlu perhatian</p>
    <p class="bay-angka">$perhatian</p>
    <p class="bay-catatan">${rekap.stokMenipis} stok menipis &middot; ${rekap.menungguPengadaan} tunggu pengadaan &middot; ${rekap.pesananMenunggu} tunggu kemas</p>
  </div>
</section>"""

    val kekurangan =
      if data.kekurangan.isEmpty then kosong("Tidak ada pesanan yang menunggu pengadaan.")
      else
        val baris = data.kekurangan
          .map(k =>
            s"""<div class="tabel-baris">
  <span class="tabel-sel">${esc(k.nama)}</span>
  <span class="tabel-sel angka">${stok(k.dimintaKg)} kg</span>
  <span class="tabel-sel angka">${stok(k.tersediaKg)} kg</span>
  <span class="tabel-sel angka tegas">${stok(k.kekuranganKg)} kg</span>
  <span class="tabel-sel aksi"><button type="button" class="tombol kecil" data-aksi="siapkan-pengadaan" data-id="${esc(k.komoditasId)}" data-qty="${Format.input(k.kekuranganKg)}">Siapkan</button></span>
</div>"""
          )
          .mkString("\n      ")
        s"""<div class="tabel tabel-kekurangan">
  <div class="tabel-kepala" aria-hidden="true">
    <span class="tabel-sel">Komoditas</span><span class="tabel-sel angka">Kebutuhan</span><span class="tabel-sel angka">Tersedia</span><span class="tabel-sel angka">Kekurangan</span><span class="tabel-sel aksi"></span>
  </div>
      $baris
</div>"""

    val menungguPengadaan =
      if data.menungguPengadaan.isEmpty then ""
      else
        s"""<section class="blok">
  <div class="blok-kepala"><h2>Menunggu Pengadaan</h2><a class="tautan-aksi" href="#/pesanan">Proses</a></div>
  <ul class="antrean">
    ${data.menungguPengadaan.map(barisPesananRingkas).mkString("\n    ")}
  </ul>
</section>"""

    val restock =
      if data.restock.isEmpty then kosong("Semua komoditas berada di atas stok minimum.")
      else
        s"""<ul class="restock">
    ${data.restock.map(barisRestock).mkString("\n    ")}
  </ul>"""

    val menungguKemas =
      if data.menungguKemas.isEmpty then kosong("Tidak ada pesanan yang menunggu dikemas.")
      else
        s"""<ul class="antrean">
    ${data.menungguKemas.map(barisPesananRingkas).mkString("\n    ")}
</ul>"""

    val aktivitas =
      if data.aktivitas.isEmpty then kosong("Belum ada transaksi. Mulai dari pengadaan.")
      else
        s"""<ol class="aliran">
    ${data.aktivitas.map(barisAktivitas).mkString("\n    ")}
</ol>"""

    val kinerja =
      if data.kinerja.isEmpty then kosong("Kinerja komoditas muncul setelah ada pesanan.")
      else
        s"""<div class="tabel tabel-kinerja">
  <div class="tabel-kepala" aria-hidden="true">
    <span class="tabel-sel">Komoditas</span><span class="tabel-sel angka">Terjual</span><span class="tabel-sel angka">Omzet</span><span class="tabel-sel angka">Laba</span><span class="tabel-sel angka">Margin</span>
  </div>
  ${data.kinerja.map(barisKinerja).mkString("\n  ")}
</div>"""

    s"""<section class="halaman">
  <header class="halaman-kepala">
    <div><p class="rubrik">Dashboard &middot; ${esc(Format.tanggalIndonesia(data.aktivitas.headOption.map(_.tanggal).getOrElse("")))}</p><h1>Ringkasan operasional</h1></div>
    <div class="halaman-aksi">
      <a class="tombol" href="#/inventaris">Lihat inventaris</a>
      <a class="tombol utama" href="#/pengadaan">Catat pengadaan</a>
    </div>
  </header>
  <p class="halaman-ket">Stok, penjualan, dan laba dalam satu pandangan. Angka diturunkan dari buku besar, bukan diisi manual.</p>
$bay
<div class="elevasi-badan">
  <div class="elevasi-utama">
    <section class="blok">
      <div class="blok-kepala"><h2>Kekurangan stok</h2><a class="tautan-aksi" href="#/pesanan">Buka pesanan</a></div>
      $kekurangan
    </section>
    <section class="blok">
      <div class="blok-kepala"><h2>Aliran terbaru</h2><span class="rubrik">Pengadaan dan penjualan</span></div>
      $aktivitas
    </section>
    <section class="blok">
      <div class="blok-kepala"><h2>Kinerja penjualan</h2><span class="rubrik">Per komoditas</span></div>
      $kinerja
    </section>
  </div>
  <aside class="elevasi-sisi">
    $menungguPengadaan
    <section class="blok">
      <div class="blok-kepala"><h2>Restock disarankan</h2><span class="rubrik">Target 2&times; minimum</span></div>
      $restock
    </section>
    <section class="blok">
      <div class="blok-kepala"><h2>Menunggu kemas</h2><a class="tautan-aksi" href="#/pengemasan">Buka</a></div>
      $menungguKemas
    </section>
  </aside>
</div>
</section>"""

  private def barisPesananRingkas(pesanan: Pesanan): String =
    val kg = pesanan.items.foldLeft(0.0)((total, item) => total + item.qtyKg)
    s"""<li>
  <div><strong>${esc(pesanan.pelanggan)}</strong><small>${esc(pesanan.id)} &middot; ${stok(kg)} kg &middot; ${pesanan.items.size} item</small></div>
  <div class="antrean-nilai">${rupiah(pesanan.subtotal - pesanan.diskon)}</div>
</li>"""

  private def barisRestock(item: RekomendasiRestock): String =
    s"""<li>
  <div class="restock-utama">
    <p class="restock-nama">${esc(item.nama)} ${tandaStok(item.status)}</p>
    <p class="restock-meta">Stok ${stok(item.stokKg)} kg &middot; minimum ${angka(item.minimumKg)} kg &middot; target ${angka(item.targetKg)} kg</p>
  </div>
  <div class="restock-aksi">
    <strong>+${angka(item.saranKg)} kg</strong>
    <button type="button" class="tombol kecil" data-aksi="siapkan-pengadaan" data-id="${esc(item.komoditasId)}" data-qty="${Format.input(item.saranKg)}">Siapkan</button>
  </div>
</li>"""

  private def barisAktivitas(transaksi: Transaksi): String =
    val kelas = if transaksi.jenis == "Pengadaan" then "masuk" else "keluar"
    s"""<li class="aliran-baris">
  <span class="aliran-tanggal">${esc(Format.tanggalPendek(transaksi.tanggal))}</span>
  <span class="aliran-jenis $kelas">${esc(transaksi.jenis)}</span>
  <span class="aliran-teks">${esc(transaksi.ringkasan)}</span>
  <strong class="aliran-nilai">${rupiah(transaksi.nilai)}</strong>
</li>"""

  private def barisKinerja(kinerja: ReportLogic.KinerjaKomoditas): String =
    s"""<div class="tabel-baris">
  <span class="tabel-sel tegas">${esc(kinerja.nama)}</span>
  <span class="tabel-sel angka">${stok(kinerja.qtyKg)} kg</span>
  <span class="tabel-sel angka">${rupiah(kinerja.omzetBruto - kinerja.diskon)}</span>
  <span class="tabel-sel angka ${if kinerja.laba >= 0 then "positif" else "negatif"}">${rupiah(kinerja.laba)}</span>
  <span class="tabel-sel angka">${Format.persen(kinerja.marginPersen)}</span>
</div>"""

  // ---------------------------------------------------------------------------
  // Inventaris: kolom stratigrafi lot
  // ---------------------------------------------------------------------------

  private def inventaris(model: Model): String =
    val state = adminState(model)
    val ringkasan = InventoryLogic.ringkasStok(state.komoditas, state.lots)
    val hasil = InventoryLogic.cariKomoditas(
      ringkasan,
      InventoryLogic.predikatCari(model.draft.cari, model.draft.filterStok.status)
    )
    val dipilih = model.komoditasDipilih
      .flatMap(id => ringkasan.find(_.komoditas.id == id))
      .orElse(hasil.headOption)

    val filterOpsi = FilterStok.values.toList
      .map(filter =>
        s"""<option value="${filter.toString.toLowerCase}"${if filter == model.draft.filterStok then " selected" else ""}>${filter.label}</option>"""
      )
      .mkString

    val daftar =
      if hasil.isEmpty then kosong("Tidak ada komoditas yang cocok dengan pencarian.")
      else
        s"""<ol class="bor">
  ${hasil.map(barisInventaris(_, dipilih.map(_.komoditas.id))).mkString("\n  ")}
</ol>"""

    val detail = dipilih match
      case None        => s"""<section class="kartu-stok">${kosong("Pilih komoditas untuk melihat kartu stok.")}</section>"""
      case Some(baris) => detailKomoditas(model, state, baris, ringkasan)

    s"""<section class="halaman">
  <header class="halaman-kepala">
    <div><p class="rubrik">Inventaris</p><h1>Stok per lot</h1></div>
    <a class="tombol" href="#/pengadaan">Tambah stok</a>
  </header>
  <p class="halaman-ket">Stok, HPP, dan status dihitung dari lot yang tersisa. Klik komoditas untuk membuka kartu stok dan lapisan lotnya.</p>
  <div class="bor-toolbar">
    <label class="isian">
      <span>Cari komoditas</span>
      <input id="cari-inventaris" type="search" data-draft="cari" value="${esc(model.draft.cari)}" placeholder="Nama, kategori, atau kode&hellip;" autocomplete="off">
    </label>
    <label class="isian isian-sempit">
      <span>Status</span>
      <select id="filter-stok" data-filter="stok">$filterOpsi</select>
    </label>
    <p class="bor-meta"><strong>${hasil.size}</strong> dari ${ringkasan.size} komoditas &middot; nilai persediaan ${rupiah(InventoryLogic.nilaiPersediaan(state.lots))}</p>
  </div>
  <div class="bor-grid">
    <section class="bor-kolom" aria-label="Daftar komoditas">
      <p class="rubrik">Kolom bor &middot; ${hasil.size} komoditas</p>
      $daftar
    </section>
    $detail
  </div>
</section>"""

  private def barisInventaris(baris: RingkasanStok, terpilih: Option[String]): String =
    val item = baris.komoditas
    val aktif = if terpilih.contains(item.id) then " aktif" else ""
    s"""<li class="bor-baris$aktif">
  <a href="#/inventaris/${esc(item.id)}">
    <span class="bor-kode">${esc(item.id)}</span>
    <span class="bor-nama">${esc(item.nama)}<small>${esc(item.kategori)}</small></span>
    <span class="bor-stok">${stok(baris.stokKg)}<i>kg</i></span>
    <span class="bor-status">${tandaStok(baris.status)}</span>
    <span class="bor-hpp">HPP ${rupiah(baris.hppKg)}</span>
  </a>
</li>"""

  private def detailKomoditas(
      model: Model,
      state: AppState,
      baris: RingkasanStok,
      semua: List[RingkasanStok]
  ): String =
    val item = baris.komoditas
    val lots = InventoryLogic.lotKomoditas(state.lots, item.id).sortBy(_.tanggalMasuk).reverse
    val kartu = HistoryLogic.kartuStok(state.mutasi, item.id)
    val kartuTampil = kartu.filter(k => model.filterKartu.jenis.forall(_ == k.mutasi.jenis))
    val saran = InventoryLogic.rekomendasiRestock(semua).find(_.komoditasId == item.id)

    val opsiKartu = FilterKartu.values.toList
      .map(filter =>
        s"""<option value="${filter.toString.toLowerCase}"${if filter == model.filterKartu then " selected" else ""}>${filter.label}</option>"""
      )
      .mkString

    val lapisan =
      if lots.isEmpty then kosong("Belum ada lot untuk komoditas ini.")
      else
        s"""<div class="strata">
    ${lots.map(lapisLot).mkString("\n    ")}
  </div>
  <p class="strata-ket">Lapisan terbaru di atas. Lot tertua dipakai lebih dulu saat stok keluar (FIFO).</p>"""

    val ledger =
      if kartuTampil.isEmpty then kosong("Belum ada mutasi yang cocok dengan filter.")
      else
        s"""<div class="tabel tabel-ledger">
    <div class="tabel-kepala" aria-hidden="true">
      <span class="tabel-sel">Tanggal</span><span class="tabel-sel">Jenis</span><span class="tabel-sel angka">Qty</span><span class="tabel-sel angka">Saldo</span><span class="tabel-sel">Referensi</span>
    </div>
    ${kartuTampil.map(barisKartu).mkString("\n    ")}
  </div>"""

    s"""<section class="kartu-stok">
  <header class="kartu-kepala">
    <div>
      <p class="rubrik">Kartu stok &middot; ${esc(item.id)}</p>
      <h2>${esc(item.nama)}</h2>
    </div>
    ${tandaStok(baris.status)}
  </header>
  <dl class="kartu-angka">
    <div><dt>Stok saat ini</dt><dd>${stok(baris.stokKg)}<i>kg</i></dd></div>
    <div><dt>HPP rata-rata</dt><dd>${rupiah(baris.hppKg)}</dd></div>
    <div><dt>Harga jual</dt><dd>${rupiah(item.hargaJualPerKg)}</dd></div>
    <div><dt>Stok minimum</dt><dd>${angka(item.stokMinimumKg)}<i>kg</i></dd></div>
  </dl>
  <div class="kartu-form">
    <label class="isian">
      <span>Ubah harga jual per kg</span>
      <input id="hargajual-${esc(item.id)}" type="number" min="0" step="100" inputmode="numeric" data-draft="hargajual" value="${esc(model.draft.hargaJual)}" placeholder="${angka(item.hargaJualPerKg)}">
    </label>
    <label class="isian">
      <span>Ubah stok minimum (kg)</span>
      <input id="minimum-${esc(item.id)}" type="number" min="0" step="1" inputmode="decimal" data-draft="stokminimum" value="${esc(model.draft.stokMinimum)}" placeholder="${angka(item.stokMinimumKg)}">
    </label>
    <button type="button" class="tombol utama" data-aksi="simpan-komoditas" data-id="${esc(item.id)}"${disabled(model.mengirim)}>Simpan perubahan</button>
  </div>
  ${saran
      .map(r =>
        s"""<div class="saran"><p><strong>Saran restock +${angka(r.saranKg)} kg</strong><span>Target ${angka(r.targetKg)} kg agar kembali aman.</span></p><button type="button" class="tombol kecil" data-aksi="siapkan-pengadaan" data-id="${esc(item.id)}" data-qty="${Format.input(r.saranKg)}">Siapkan</button></div>"""
      )
      .getOrElse("")}
  <div class="kartu-bagian">
    <div class="blok-kepala"><h3>Lapisan lot</h3><span class="rubrik">${lots.count(_.sisaKg > 0)} lot aktif</span></div>
    $lapisan
  </div>
  <div class="kartu-bagian">
    <div class="blok-kepala">
      <h3>Buku besar mutasi</h3>
      <select class="pilih-kecil" data-filter="kartu" aria-label="Filter mutasi">$opsiKartu</select>
    </div>
    $ledger
  </div>
</section>"""

  private def lapisLot(lot: Lot): String =
    val asal = lot.pengadaanId.map(id => s"Pengadaan $id").getOrElse("Stok awal")
    val habis = if lot.sisaKg <= 0.0 then " habis" else ""
    s"""<article class="lapis$habis">
  <p class="lapis-id">${esc(lot.id)}</p>
  <p class="lapis-asal">${esc(asal)}</p>
  <dl class="lapis-data">
    <div><dt>Masuk</dt><dd>${stok(lot.qtyMasukKg)} kg</dd></div>
    <div><dt>Sisa</dt><dd>${stok(lot.sisaKg)} kg</dd></div>
    <div><dt>HPP</dt><dd>${rupiah(lot.hppPerKg)}</dd></div>
  </dl>
  <p class="lapis-tanggal">${esc(Format.tanggalPendek(lot.tanggalMasuk))}</p>
</article>"""

  private def barisKartu(baris: HistoryLogic.BarisKartu): String =
    val mutasi = baris.mutasi
    val kelas = mutasi.jenis match
      case JenisMutasi.Masuk  => "masuk"
      case JenisMutasi.Keluar => "keluar"
    val tanda = mutasi.jenis match
      case JenisMutasi.Masuk  => "+"
      case JenisMutasi.Keluar => "&minus;"
    s"""<div class="tabel-baris">
  <span class="tabel-sel">${esc(Format.tanggalPendek(mutasi.tanggal))}</span>
  <span class="tabel-sel"><span class="aliran-jenis $kelas">${mutasi.jenis}</span></span>
  <span class="tabel-sel angka">$tanda${stok(mutasi.qtyKg)} kg</span>
  <span class="tabel-sel angka">${stok(baris.saldoSetelah)} kg</span>
  <span class="tabel-sel">${esc(mutasi.referensi)}</span>
</div>"""

  // ---------------------------------------------------------------------------
  // Pengadaan: surat jalan masuk
  // ---------------------------------------------------------------------------

  private def pengadaan(model: Model): String =
    val state = adminState(model)
    val ringkasan = InventoryLogic.ringkasStok(state.komoditas, state.lots)
    val dipilihId =
      if model.draft.komoditasPengadaan.nonEmpty then model.draft.komoditasPengadaan
      else state.komoditas.headOption.map(_.id).getOrElse("")
    val dipilih = ringkasan.find(_.komoditas.id == dipilihId).orElse(ringkasan.headOption)
    val saran = InventoryLogic.rekomendasiRestock(ringkasan)
    val recent = state.pengadaan.reverse.take(8)

    val opsiKomoditas = state.komoditas
      .map(item =>
        s"""<option value="${esc(item.id)}"${if item.id == dipilihId then " selected" else ""}>${esc(item.nama)} (${esc(item.id)})</option>"""
      )
      .mkString

    val info = dipilih
      .map { baris =>
        s"""<dl class="intake-angka">
  <div><dt>Stok saat ini</dt><dd>${stok(baris.stokKg)}<i>kg</i></dd></div>
  <div><dt>HPP rata-rata</dt><dd>${rupiah(baris.hppKg)}</dd></div>
  <div><dt>Stok minimum</dt><dd>${angka(baris.komoditas.stokMinimumKg)}<i>kg</i></dd></div>
  <div><dt>Status</dt><dd>${tandaStok(baris.status)}</dd></div>
</dl>
<p class="redup kecil">HPP baru dihitung rata-rata tertimbang dari sisa lot lama dan lot masuk ini.</p>"""
      }
      .getOrElse("")

    val restockPanel =
      if saran.isEmpty then kosong("Tidak ada komoditas di bawah stok minimum.")
      else
        s"""<ul class="restock">
    ${saran.map(barisRestock).mkString("\n    ")}
  </ul>"""

    val riwayat =
      if recent.isEmpty then kosong("Belum ada pengadaan tercatat.")
      else
        s"""<div class="tabel tabel-pengadaan">
  <div class="tabel-kepala" aria-hidden="true">
    <span class="tabel-sel">Pengadaan</span><span class="tabel-sel">Tanggal</span><span class="tabel-sel">Komoditas</span><span class="tabel-sel angka">Qty</span><span class="tabel-sel angka">Harga beli</span><span class="tabel-sel angka">Total</span><span class="tabel-sel">Sumber</span>
  </div>
  ${recent.map(p => barisPengadaan(p, state)).mkString("\n  ")}
</div>"""

    s"""<section class="halaman">
  <header class="halaman-kepala">
    <div><p class="rubrik">Pengadaan</p><h1>Catat stok masuk</h1></div>
    <a class="tombol" href="#/inventaris">Buka inventaris</a>
  </header>
  <p class="halaman-ket">Setiap pembelian menjadi lot baru dengan HPP sendiri; pemasok dicatat sebagai sumber, bukan akun.</p>
  <div class="intake-grid">
    <section class="intake">
      <div class="intake-kepala">
        <p class="rubrik">Surat jalan masuk</p>
        <h2>Pembelian dari pemasok</h2>
      </div>
      <div class="intake-form">
        <label class="isian lebar">
          <span>Komoditas</span>
          <select id="komoditas-pengadaan" data-draft="komoditaspengadaan">$opsiKomoditas</select>
        </label>
        <label class="isian">
          <span>Jumlah (kg)</span>
          <input id="qty-pengadaan" type="number" min="0" step="0.1" inputmode="decimal" data-draft="qtypengadaan" value="${esc(model.draft.qtyPengadaan)}" placeholder="contoh 100">
        </label>
        <label class="isian">
          <span>Harga beli per kg</span>
          <input id="harga-pengadaan" type="number" min="0" step="1" inputmode="numeric" data-draft="hargapengadaan" value="${esc(model.draft.hargaPengadaan)}" placeholder="contoh 4800">
        </label>
        <label class="isian lebar">
          <span>Sumber / pemasok</span>
          <input id="sumber-pengadaan" type="text" maxlength="120" data-draft="sumber" value="${esc(model.draft.sumber)}" placeholder="contoh Kebun Mitra">
        </label>
      </div>
      $info
      <div class="intake-aksi">
        <button type="button" class="tombol utama" data-aksi="catat-pengadaan"${disabled(model.mengirim)}>${if model.mengirim then "Menyimpan&hellip;" else "Catat pengadaan"}</button>
        <span class="redup kecil">Transaksi ditulis ke SQLite sebelum snapshot dimuat ulang.</span>
      </div>
    </section>
    <aside class="intake-sisi">
      <div class="blok-kepala"><h2>Saran restock</h2><span class="rubrik">Prioritas</span></div>
      $restockPanel
    </aside>
  </div>
  <section class="blok">
    <div class="blok-kepala"><h2>Terakhir dicatat</h2><span class="rubrik">Riwayat pengadaan</span></div>
    $riwayat
  </section>
</section>"""

  private def barisPengadaan(p: Pengadaan, state: AppState): String =
    val nama = state.komoditas.find(_.id == p.komoditasId).map(_.nama).getOrElse(p.komoditasId)
    s"""<div class="tabel-baris">
  <span class="tabel-sel tegas">${esc(p.id)}</span>
  <span class="tabel-sel">${esc(Format.tanggalPendek(p.tanggal))}</span>
  <span class="tabel-sel">${esc(nama)}</span>
  <span class="tabel-sel angka">${stok(p.qtyKg)} kg</span>
  <span class="tabel-sel angka">${rupiah(p.hargaBeliPerKg)}</span>
  <span class="tabel-sel angka">${rupiah(p.qtyKg * p.hargaBeliPerKg)}</span>
  <span class="tabel-sel">${esc(p.sumber)}</span>
</div>"""

  // ---------------------------------------------------------------------------
  // Pesanan: papan kendali jalur
  // ---------------------------------------------------------------------------

  private def halamanPesanan(model: Model): String =
    val state = adminState(model)
    val kekurangan = SalesLogic.hitungKekurangan(state)
    val antrean = state.pesanan
      .filter(_.status == StatusPesanan.MenungguPengadaan)
      .sortBy(p => (p.tanggal, p.id))
    val nama = state.komoditas.map(item => item.id -> item.nama).toMap

    val papanKekurangan =
      if kekurangan.isEmpty then kosong("Tidak ada kekurangan: seluruh pesanan yang menunggu telah terpenuhi.")
      else
        val baris = kekurangan
          .map(k =>
            s"""<div class="tabel-baris">
  <span class="tabel-sel tegas">${esc(k.nama)}<small>${esc(k.komoditasId)}</small></span>
  <span class="tabel-sel angka">${stok(k.dimintaKg)} kg</span>
  <span class="tabel-sel angka">${stok(k.tersediaKg)} kg</span>
  <span class="tabel-sel angka negatif">${stok(k.kekuranganKg)} kg</span>
  <span class="tabel-sel aksi"><button type="button" class="tombol kecil" data-aksi="siapkan-pengadaan" data-id="${esc(k.komoditasId)}" data-qty="${Format.input(k.kekuranganKg)}">Siapkan pengadaan</button></span>
</div>"""
          )
          .mkString("\n      ")
        s"""<div class="tabel tabel-kekurangan">
  <div class="tabel-kepala" aria-hidden="true">
    <span class="tabel-sel">Komoditas</span><span class="tabel-sel angka">Kebutuhan</span><span class="tabel-sel angka">Tersedia</span><span class="tabel-sel angka">Kekurangan</span><span class="tabel-sel aksi"></span>
  </div>
      $baris
</div>"""

    val jalur =
      if antrean.isEmpty then kosong("Tidak ada pesanan yang menunggu pengadaan.")
      else
        s"""<div class="jalur">
    ${antrean.map(kartuAntreanPengadaan(_, nama, state, model.mengirim)).mkString("\n    ")}
  </div>"""

    val selesai = state.pesanan
      .filter(p => p.status == StatusPesanan.Dikemas || p.status == StatusPesanan.Selesai)
      .sortBy(p => (p.tanggal, p.id))
      .reverse
    val papanBerangkat =
      if selesai.isEmpty then kosong("Belum ada pesanan pada tahap pengemasan.")
      else
        val baris = selesai
          .map { p =>
            val kg = p.items.foldLeft(0.0)((total, item) => total + item.qtyKg)
            s"""<div class="tabel-baris">
  <span class="tabel-sel tegas">${esc(p.id)}</span>
  <span class="tabel-sel">${esc(p.pelanggan)}</span>
  <span class="tabel-sel">${esc(Format.tanggalPendek(p.tanggal))}</span>
  <span class="tabel-sel angka">${stok(kg)} kg</span>
  <span class="tabel-sel angka">${rupiah(p.subtotal - p.diskon)}</span>
  <span class="tabel-sel">${tandaPesanan(p.status)}</span>
</div>"""
          }
          .mkString("\n      ")
        s"""<div class="tabel tabel-selesai">
  <div class="tabel-kepala" aria-hidden="true">
    <span class="tabel-sel">Pesanan</span><span class="tabel-sel">Pelanggan</span><span class="tabel-sel">Tanggal</span><span class="tabel-sel angka">Berat</span><span class="tabel-sel angka">Total</span><span class="tabel-sel">Status</span>
  </div>
      $baris
</div>"""

    s"""<section class="halaman">
  <header class="halaman-kepala">
    <div><p class="rubrik">Pesanan &middot; kendali jalur</p><h1>Antrean &amp; kekurangan</h1></div>
    <a class="tombol" href="#/pengemasan">Buka pengemasan</a>
  </header>
  <p class="halaman-ket">Proses pesanan Menunggu Pengadaan berurutan menurut waktu masuk; server mengulang validasi atomik dan alokasi FIFO.</p>
  <section class="blok">
    <div class="blok-kepala"><h2>Kekurangan stok</h2><span class="rubrik">Kebutuhan pesanan dikurangi stok</span></div>
    $papanKekurangan
  </section>
  <section class="blok">
    <div class="blok-kepala"><h2>${antrean.size} pesanan Menunggu Pengadaan</h2><span class="rubrik">Antrean</span></div>
    $jalur
  </section>
  <section class="blok">
    <div class="blok-kepala"><h2>Pesanan Dikemas dan Selesai</h2><span class="rubrik">Papan keberangkatan</span></div>
    $papanBerangkat
  </section>
</section>"""

  private def kartuAntreanPengadaan(pesanan: Pesanan, nama: Map[String, String], state: AppState, mengirim: Boolean): String =
    val kg = pesanan.items.foldLeft(0.0)((total, item) => total + item.qtyKg)
    val itemBaris = pesanan.items
      .map(item =>
        s"""<li><span>${esc(nama.getOrElse(item.komoditasId, item.komoditasId))}</span><strong>${stok(item.qtyKg)} kg</strong><small>${rupiah(item.hargaPerKg)} / kg</small></li>"""
      )
      .mkString("\n      ")
    val kemasan = pesanan.kemasan.map(_.jumlahKarung).sum
    s"""<article class="kereta">
  <div class="kereta-kepala">
    <p class="kereta-id">${esc(pesanan.id)}</p>
    <p class="kereta-pelanggan">${esc(pesanan.pelanggan)}</p>
    <p class="kereta-meta">${esc(Format.tanggalPendek(pesanan.tanggal))} &middot; ${stok(kg)} kg &middot; $kemasan karung (rencana)</p>
    ${tandaPesanan(pesanan.status)}
  </div>
  <ul class="kereta-item">$itemBaris</ul>
  <div class="kereta-kaki">
    <p class="kereta-tagih"><span class="redup">Tagihan (dibekukan)</span><strong>${rupiah(pesanan.subtotal - pesanan.diskon)}</strong></p>
    <div class="kereta-aksi">
      <button type="button" class="tombol kecil utama" data-aksi="proses-pesanan" data-id="${esc(pesanan.id)}"${disabled(mengirim)}>Proses</button>
      <button type="button" class="tombol kecil bahaya" data-aksi="batalkan-pesanan" data-id="${esc(pesanan.id)}"${disabled(mengirim)}>Batalkan</button>
    </div>
  </div>
</article>"""

  // ---------------------------------------------------------------------------
  // Pengemasan: papan keberangkatan dan sinyal
  // ---------------------------------------------------------------------------

  private def pengemasan(model: Model): String =
    val state = adminState(model)
    val filterOpsi = FilterPesanan.values.toList
      .map(filter =>
        s"""<option value="${filter.toString.toLowerCase}"${if filter == model.filterPesanan then " selected" else ""}>${filter.label}</option>"""
      )
      .mkString
    val pesanan =
      if model.filterPesanan == FilterPesanan.Semua then
        state.pesanan
          .filter(p => p.status == StatusPesanan.Menunggu || p.status == StatusPesanan.Dikemas || p.status == StatusPesanan.Selesai)
      else state.pesanan.filter(model.filterPesanan.cocok)
    val pesananTampil = pesanan.reverse
    val nama = state.komoditas.map(item => item.id -> item.nama).toMap
    val perluDikemas = state.pesanan.count(_.status == StatusPesanan.Menunggu)

    val daftar =
      if pesananTampil.isEmpty then kosong("Tidak ada pesanan pada filter ini.")
      else
        s"""<div class="papan">
    ${pesananTampil.map(pesananKartu(_, state, nama, model.mengirim)).mkString("\n    ")}
  </div>"""

    s"""<section class="halaman">
  <header class="halaman-kepala">
    <div><p class="rubrik">Pengemasan &middot; papan keberangkatan</p><h1>Karung dan status</h1></div>
    <p class="halaman-aksi"><span class="sinyal">$perluDikemas menunggu</span></p>
  </header>
  <p class="halaman-ket">Kebutuhan karung dihitung saat pesanan dibuat (50 kg per karung, Rp2.500). Status hanya dapat maju satu langkah.</p>
  <div class="papan-spesifikasi">
    <dl class="intake-angka">
      <div><dt>Kapasitas</dt><dd>${angka(state.pengaturan.kapasitasKarung)} kg / karung</dd></div>
      <div><dt>Biaya</dt><dd>${rupiah(state.pengaturan.biayaKarung)}<i>/ karung</i></dd></div>
      <div><dt>Menunggu</dt><dd>${angka(state.pesanan.count(_.status == StatusPesanan.Menunggu).toDouble)}</dd></div>
      <div><dt>Menunggu Pengadaan</dt><dd>${angka(state.pesanan.count(_.status == StatusPesanan.MenungguPengadaan).toDouble)}</dd></div>
    </dl>
    <div class="papan-filter">
      <label class="isian isian-sempit">
        <span>Filter pesanan</span>
        <select class="pilih-kecil" data-filter="pesanan" aria-label="Filter pesanan">$filterOpsi</select>
      </label>
      <p class="redup kecil">Kapasitas dan biaya karung tetap mengikuti rancangan artikel (50 kg, Rp2.500). Pesanan Dikemas dapat diselesaikan setelah seluruh karung disiapkan.</p>
    </div>
  </div>
  <section class="blok">
    <div class="blok-kepala"><h2>${pesananTampil.size} pesanan ditampilkan</h2><span class="rubrik">Daftar pesanan</span></div>
    $daftar
  </section>
</section>"""

  private def pesananKartu(
      pesanan: Pesanan,
      state: AppState,
      nama: Map[String, String],
      mengirim: Boolean
  ): String =
    val totalKg = pesanan.items.foldLeft(0.0)((total, item) => total + item.qtyKg)
    val itemBaris = pesanan.items
      .map { item =>
        val k = pesanan.kemasan.find(_.komoditasId == item.komoditasId)
        val jumlah = k.map(_.jumlahKarung).getOrElse(0)
        val sisa = k.map(_.sisaKg).getOrElse(0.0)
        s"""<li><span>${esc(nama.getOrElse(item.komoditasId, item.komoditasId))}</span><strong>${stok(item.qtyKg)} kg</strong><small>$jumlah karung${if sisa > 0.0 then s" &middot; sisa ${stok(sisa)} kg" else ""}</small></li>"""
      }
      .mkString("\n      ")

    val aksi = pesanan.status match
      case StatusPesanan.Menunggu =>
        s"""<button type="button" class="tombol kecil utama" data-aksi="majukan-status" data-id="${esc(pesanan.id)}" data-nilai="dikemas"${disabled(mengirim)}>Dikemas</button>"""
      case StatusPesanan.Dikemas =>
        s"""<button type="button" class="tombol kecil utama" data-aksi="majukan-status" data-id="${esc(pesanan.id)}" data-nilai="selesai"${disabled(mengirim)}>Selesai</button>"""
      case StatusPesanan.Selesai =>
        s"""<span class="redup kecil">Sudah diserahkan</span>"""
      case _ =>
        s"""<span class="redup kecil">Tidak tersedia</span>"""

    val langkah = List(
      ("Menunggu", StatusPesanan.Menunggu),
      ("Dikemas", StatusPesanan.Dikemas),
      ("Selesai", StatusPesanan.Selesai)
    )
    val urutan = langkah.map(_._2).indexOf(pesanan.status)
    val lintasan = langkah
      .zipWithIndex
      .map { case ((label, _), i) =>
        val keadaan = if urutan < 0 then "" else if i < urutan then " lewat" else if i == urutan then " kini" else ""
        s"""<span class="sinyal-langkah$keadaan"><i aria-hidden="true"></i>$label</span>"""
      }
      .mkString

    s"""<article class="kereta">
  <div class="kereta-kepala">
    <p class="kereta-id">${esc(pesanan.id)}</p>
    <p class="kereta-pelanggan">${esc(pesanan.pelanggan)}</p>
    <p class="kereta-meta">${esc(Format.tanggalPendek(pesanan.tanggal))} &middot; ${stok(totalKg)} kg</p>
    ${tandaPesanan(pesanan.status)}
  </div>
  <div class="lintasan" aria-hidden="true">$lintasan</div>
  <ul class="kereta-item">$itemBaris</ul>
  <div class="kereta-kaki">
    <p class="kereta-tagih"><span class="redup">Tagihan</span><strong>${rupiah(pesanan.subtotal - pesanan.diskon)}</strong></p>
    <div class="kereta-aksi">$aksi</div>
  </div>
</article>"""

  // ---------------------------------------------------------------------------
  // Riwayat: buku besar
  // ---------------------------------------------------------------------------

  private def riwayat(model: Model): String =
    val state = adminState(model)
    val filterOpsi = FilterRiwayat.values.toList
      .map(filter =>
        s"""<option value="${filter.toString.toLowerCase}"${if filter == model.filterRiwayat then " selected" else ""}>${filter.label}</option>"""
      )
      .mkString
    val transaksi = HistoryLogic.gabungRiwayat(
      state.pengadaan,
      state.pesanan,
      state.komoditas,
      Format.angka,
      model.filterRiwayat.jenis
    )
    val totalNilai = transaksi.foldLeft(0.0)((total, item) => total + item.nilai)
    val pengadaan = transaksi.count(_.jenis == "Pengadaan")
    val penjualan = transaksi.count(_.jenis == "Penjualan")

    val tabel =
      if transaksi.isEmpty then kosong("Belum ada transaksi pada filter ini.")
      else
        s"""<div class="tabel tabel-riwayat">
  <div class="tabel-kepala" aria-hidden="true">
    <span class="tabel-sel">Tanggal</span><span class="tabel-sel">Jenis</span><span class="tabel-sel">Ringkasan</span><span class="tabel-sel angka">Nilai</span>
  </div>
  ${transaksi.map(barisTransaksi).mkString("\n  ")}
</div>"""

    s"""<section class="halaman">
  <header class="halaman-kepala">
    <div><p class="rubrik">Riwayat</p><h1>Jejak transaksi</h1></div>
    <a class="tombol" href="#/pengadaan">Catat pengadaan</a>
  </header>
  <p class="halaman-ket">Pengadaan dan penjualan digabung dari sumber aslinya, lalu diurutkan dari yang terbaru.</p>
  <dl class="intake-angka intake-tiga">
    <div><dt>Transaksi tampil</dt><dd>${angka(transaksi.size.toDouble)}<i>sesuai filter</i></dd></div>
    <div><dt>Pengadaan</dt><dd>${angka(pengadaan.toDouble)}<i>baris pembelian</i></dd></div>
    <div><dt>Penjualan</dt><dd>${angka(penjualan.toDouble)}<i>baris pesanan</i></dd></div>
    <div><dt>Total nilai</dt><dd>${rupiah(totalNilai)}<i>pada filter ini</i></dd></div>
  </dl>
  <div class="bor-toolbar">
    <label class="isian isian-sempit">
      <span>Jenis transaksi</span>
      <select id="filter-riwayat" data-filter="riwayat">$filterOpsi</select>
    </label>
  </div>
  $tabel
  <section class="zona-bahaya">
    <div>
      <p class="rubrik">Berbahaya</p>
      <h2>Reset data demo</h2>
      <p>Menghapus seluruh pengadaan, pesanan, dan mutasi tambahan, lalu mengembalikan tujuh komoditas awal. Akun dan sesi tidak berubah. Tindakan ini tidak dapat dibatalkan.</p>
    </div>
    <button type="button" class="tombol bahaya" data-aksi="minta-reset"${disabled(model.mengirim)}>Reset ke data awal</button>
  </section>
</section>"""

  private def barisTransaksi(transaksi: Transaksi): String =
    val kelas = if transaksi.jenis == "Pengadaan" then "masuk" else "keluar"
    s"""<div class="tabel-baris">
  <span class="tabel-sel">${esc(Format.tanggalIndonesia(transaksi.tanggal))}</span>
  <span class="tabel-sel"><span class="aliran-jenis $kelas">${esc(transaksi.jenis)}</span></span>
  <span class="tabel-sel">${esc(transaksi.ringkasan)}</span>
  <span class="tabel-sel angka">${rupiah(transaksi.nilai)}</span>
</div>"""
