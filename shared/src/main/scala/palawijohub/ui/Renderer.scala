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

  private def badgeStok(status: StatusStok): String =
    val kelas = status match
      case StatusStok.Aman    => "aman"
      case StatusStok.Menipis => "menipis"
      case StatusStok.Habis   => "habis"
    s"""<span class="badge $kelas">${status}</span>"""

  private def badgePesanan(status: StatusPesanan): String =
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
    s"""<span class="badge $kelas">${label}</span>"""

  private def kosong(teks: String): String =
    s"""<div class="empty"><span class="empty-mark" aria-hidden="true"></span><p>${esc(teks)}</p></div>"""

  private def disabled(nilai: Boolean): String = if nilai then " disabled" else ""

  private def kolom(nama: String, nilai: String, kelas: String = ""): String =
    s"""<div class="info"><span>${esc(nama)}</span><strong class="$kelas">${esc(nilai)}</strong></div>"""

  private def barisTotal(label: String, nilai: String): String =
    s"""<div class="total-row"><span>$label</span><strong>$nilai</strong></div>"""

  private def judulHalaman(eyebrow: String, judul: String, keterangan: String, aksi: String = ""): String =
    s"""<div class="page-head">
  <div>
    <span class="eyebrow">$eyebrow</span>
    <h1>$judul</h1>
    <p>$keterangan</p>
  </div>
  ${if aksi.nonEmpty then s"""<div class="page-actions">$aksi</div>""" else ""}
</div>"""

  private def section(eyebrow: String, judul: String, isi: String): String =
    s"""<section class="section">
  <div class="section-head"><span class="eyebrow">$eyebrow</span><h2>$judul</h2></div>
  $isi
</section>"""

  private def kartuStat(label: String, nilai: String, catatan: String, aksen: String): String =
    s"""<article class="stat $aksen">
  <span class="stat-label">$label</span>
  <strong class="stat-value">$nilai</strong>
  <span class="stat-note">$catatan</span>
</article>"""

  private def statusKelas(status: StatusStok): String = status match
    case StatusStok.Aman    => "aman"
    case StatusStok.Menipis => "menipis"
    case StatusStok.Habis   => "habis"

  private def labelStok(status: StatusStok): String = status match
    case StatusStok.Aman    => "Stok aman"
    case StatusStok.Menipis => "Stok menipis"
    case StatusStok.Habis   => "Stok habis"

  private def kelasKategori(kategori: String): String =
    kategori.toLowerCase match
      case "beras"    => "beras"
      case "jagung"   => "jagung"
      case "kacang"   => "kacang"
      case "umbi"     => "umbi"
      case "serealia" => "serealia"
      case _          => "lain"

  private def inisial(nama: String): String =
    nama.split("\\s+").filter(_.nonEmpty).take(2).map(kata => kata.head.toUpper).mkString

  private def pesanAktif(model: Model): String =
    model.pesan match
      case None => ""
      case Some(pesan) =>
        val kelas = pesan.jenis match
          case JenisPesan.Sukses => "sukses"
          case JenisPesan.Info   => "info"
          case JenisPesan.Galat  => "galat"
        s"""<div class="toast $kelas" role="status" aria-live="polite">
  <span>${esc(pesan.teks)}</span>
  <button type="button" class="toast-tutup" data-aksi="tutup-pesan" aria-label="Tutup pesan">&times;</button>
</div>"""

  private def kerangkaMemuat(): String =
    s"""<section class="loading" aria-busy="true">
  <div class="skeleton skeleton-judul"></div>
  <div class="skeleton-grid">
    <div class="skeleton skeleton-kartu"></div>
    <div class="skeleton skeleton-kartu"></div>
    <div class="skeleton skeleton-kartu"></div>
    <div class="skeleton skeleton-kartu"></div>
  </div>
  <div class="skeleton skeleton-panel"></div>
  <p>Memuat data dari server&hellip;</p>
</section>"""

  private def kerangkaGalat(model: Model): String =
    val teks = model.galatMuat.getOrElse("Data tidak dapat dimuat.")
    s"""<section class="panel error-panel">
  <span class="eyebrow">Koneksi terputus</span>
  <h1>Server belum dapat dihubungi</h1>
  <p>${esc(teks)}</p>
  <p class="muted">Pastikan backend Cask berjalan dan sesi Anda masih aktif, lalu coba lagi.</p>
  <button type="button" class="btn btn-utama" data-aksi="muat">Coba muat ulang</button>
  <button type="button" class="btn btn-garis" data-aksi="keluar">Keluar</button>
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
  // Kerangka
  // ---------------------------------------------------------------------------

  private def kerangkaAuth(model: Model, isiHalaman: String): String =
    s"""<div class="auth-shell">
  <aside class="auth-aside">
    <div class="auth-brand">
      <span class="logo logo-mark" aria-hidden="true">PH</span>
      <span>PalawijoHub</span>
    </div>
    <h1>Pasar palawija untuk pemilik toko offline</h1>
    <p>Admin memegang stok dan mencarikan barang dari pemasok; Anda cukup memesan dari satu sistem yang sama.</p>
    <ul class="poin-autentik">
      <li>Harga dan stok tersedia mengikuti lot nyata.</li>
      <li>Checkout atomik: saat stok kurang, pilih tunggu pengadaan atau batal.</li>
      <li>Stok keluar per lot dengan antrean FIFO dan diskon volume otomatis.</li>
    </ul>
  </aside>
  <main class="auth-card">
    ${pesanAktif(model)}
    $isiHalaman
  </main>
</div>"""

  private def kerangkaPengguna(model: Model, isiHalaman: String): String =
    val pengguna = model.pengguna.map(p => esc(p.nama)).getOrElse("")
    val diEtalase = model.halaman == Halaman.Etalase
    val diPesanan = model.halaman == Halaman.PesananSaya
    s"""<header class="site-header">
  <div class="header-inner">
    <a class="logo" href="#/etalase" aria-label="PalawijoHub, ke etalase">
      <span class="logo-mark" aria-hidden="true">PH</span>
      <span class="logo-text"><strong>PalawijoHub</strong><small>Pasar palawija</small></span>
    </a>
    <div class="header-search" role="search">
      <input id="cari-etalase" type="search" data-draft="carietalase" value="${esc(model.draft.cariEtalase)}" placeholder="Cari beras, jagung, kedelai&hellip;" autocomplete="off" aria-label="Cari produk">
    </div>
    <div class="header-actions">
      <nav class="header-nav" aria-label="Navigasi pengguna">
        <a href="#/etalase"${if diEtalase then " class=\"aktif\" aria-current=\"page\"" else ""}>Etalase</a>
        <a href="#/pesanan-saya"${if diPesanan then " class=\"aktif\" aria-current=\"page\"" else ""}>Pesanan Saya</a>
      </nav>
      <a class="header-cart" href="#/keranjang" aria-label="Keranjang, ${model.keranjang.size} produk">
        <svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" aria-hidden="true"><circle cx="9" cy="20" r="1.4"/><circle cx="18" cy="20" r="1.4"/><path d="M3 4h2l2.3 11.2a1.6 1.6 0 0 0 1.6 1.3h8.4a1.6 1.6 0 0 0 1.6-1.3L21 8H6"/></svg>
        <span class="header-cart-label">Keranjang</span>
        <span class="cart-badge">${model.keranjang.size}</span>
      </a>
      <span class="pill">${pengguna}</span>
      <button type="button" class="link-keluar" data-aksi="keluar"${disabled(model.mengirim)}>Keluar</button>
    </div>
  </div>
</header>
<main class="publik-main">
  ${pesanAktif(model)}
  $isiHalaman
</main>
<footer class="site-footer">
  <div class="footer-inner">
    <div><strong>PalawijoHub</strong> &middot; Pasar palawija langsung dari sumbernya</div>
    <div class="footer-muted">Harga dan stok mengikuti lot yang tercatat. Pembayaran dan pengiriman disepakati dengan admin.</div>
  </div>
</footer>"""

  private def kerangkaAdmin(model: Model, isiHalaman: String): String =
    val admin = model.pengguna.map(p => esc(p.nama)).getOrElse("Admin")
    val menungguKemas = model.admin.map(_.state.pesanan.count(_.status == StatusPesanan.Menunggu)).getOrElse(0)
    val menungguPengadaan = model.admin.map(_.state.pesanan.count(_.status == StatusPesanan.MenungguPengadaan)).getOrElse(0)
    s"""<div class="app-shell">
  <aside class="sidebar">
    <div class="sidebar-head">
      <a class="logo" href="#/dashboard" aria-label="PalawijoHub, ke dashboard admin">
        <span class="logo-mark" aria-hidden="true">PH</span>
        <span class="logo-text"><strong>PalawijoHub</strong><small>Workspace admin</small></span>
      </a>
    </div>
    <div class="shop-switch">
      <span class="shop-avatar" aria-hidden="true">PH</span>
      <span class="shop-meta"><strong>Admin PalawijoHub</strong><span>Pemilik stok</span></span>
    </div>
    <nav class="side-nav" aria-label="Navigasi admin">
      <span class="side-label">Operasional</span>
      ${Halaman.menuAdmin.map(halamanSisi(model.halaman, _, menungguKemas, menungguPengadaan)).mkString("\n      ")}
    </nav>
    <div class="side-foot">
      <span class="user-avatar" aria-hidden="true">AD</span>
      <span class="user-meta"><strong>${admin}</strong><span>Admin</span></span>
      <button type="button" class="link-keluar" data-aksi="keluar"${disabled(model.mengirim)}>Keluar</button>
    </div>
  </aside>
  <div class="workspace">
    <header class="workbar">
      <span class="crumb"><strong>${model.halaman.label}</strong></span>
      <span class="workbar-spacer"></span>
      <span class="workbar-status"><span class="dot" aria-hidden="true"></span>${if model.admin.isEmpty then "Menghubungkan" else "Tersambung"} &middot; ${esc(Format.tanggalIndonesia(model.tanggalServer))}</span>
    </header>
    <main class="workspace-main">
      ${pesanAktif(model)}
      $isiHalaman
    </main>
  </div>
</div>"""

  private def halamanSisi(aktif: Halaman, halaman: Halaman, menungguKemas: Int, menungguPengadaan: Int): String =
    val kelas = if aktif == halaman then "side-link aktif" else "side-link"
    val tanda = if aktif == halaman then " aria-current=\"page\"" else ""
    val jumlah = halaman match
      case Halaman.Pengemasan => menungguKemas
      case Halaman.Pesanan    => menungguPengadaan
      case _                  => 0
    val lencana =
      if jumlah > 0 then s"""<span class="side-count amber">$jumlah</span>"""
      else ""
    s"""<a class="$kelas" href="#/${halaman.slug}"$tanda>${halaman.label}$lencana</a>"""

  // ---------------------------------------------------------------------------
  // Halaman autentik
  // ---------------------------------------------------------------------------

  private def halamanMasuk(model: Model): String =
    s"""<h2>Masuk ke PalawijoHub</h2>
<p class="muted">Seluruh fitur memerlukan login; identitas ditentukan server dari sesi.</p>
<div class="auth-form">
  <div class="field">
    <label for="email">Email</label>
    <input id="email" type="email" data-draft="email" data-submit="masuk" value="${esc(model.draft.email)}" autocomplete="email" placeholder="nama@toko.id">
  </div>
  <div class="field">
    <label for="sandi">Kata sandi</label>
    <input id="sandi" type="password" data-draft="sandi" data-submit="masuk" value="${esc(model.draft.sandi)}" autocomplete="current-password">
  </div>
  <button type="button" class="btn btn-utama btn-blok" data-aksi="masuk"${disabled(model.mengirim)}>${if model.mengirim then "Memproses&hellip;" else "Masuk"}</button>
</div>
<div class="auth-hint">
  Akun demo &mdash; Admin: <code>admin@palawijohub.id</code> / <code>admin123</code><br>
  Toko: <code>toko@palawijohub.id</code> / <code>toko123</code>
</div>
<p class="auth-alt">Belum punya akun? <a href="#/daftar">Daftar</a></p>"""

  private def halamanDaftar(model: Model): String =
    s"""<h2>Daftar akun toko</h2>
<p class="muted">Pendaftaran membuat akun pemilik toko offline. Admin dikelola sistem.</p>
<div class="auth-form">
  <div class="field">
    <label for="namatoko">Nama toko</label>
    <input id="namatoko" type="text" maxlength="80" data-draft="namatoko" value="${esc(model.draft.namaToko)}" placeholder="contoh Toko Maju Jaya">
  </div>
  <div class="field">
    <label for="email-daftar">Email</label>
    <input id="email-daftar" type="email" data-draft="email" data-submit="daftar" value="${esc(model.draft.email)}" autocomplete="email" placeholder="nama@toko.id">
  </div>
  <div class="field">
    <label for="sandi-daftar">Kata sandi (minimal 6 karakter)</label>
    <input id="sandi-daftar" type="password" data-draft="sandi" data-submit="daftar" value="${esc(model.draft.sandi)}" autocomplete="new-password">
  </div>
  <button type="button" class="btn btn-utama btn-blok" data-aksi="daftar"${disabled(model.mengirim)}>${if model.mengirim then "Memproses&hellip;" else "Daftar"}</button>
</div>
<p class="auth-alt">Sudah punya akun? <a href="#/masuk">Masuk</a></p>"""

  // ---------------------------------------------------------------------------
  // Halaman pengguna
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
    val adaFilter = model.kategoriEtalase != "Semua" || model.draft.cariEtalase.trim.nonEmpty

    val chipKategori = ("Semua" :: kategori)
      .map { nama =>
        val aktif = model.kategoriEtalase == nama
        s"""<button type="button" class="chip${if aktif then " aktif" else ""}" data-aksi="pilih-kategori" data-nilai="${esc(nama)}" aria-pressed="$aktif">${esc(nama)}</button>"""
      }
      .mkString("\n      ")

    val daftar =
      if tampil.isEmpty then
        s"""<div class="empty-state">
  <strong>Produk tidak ditemukan</strong>
  <p>Coba kata kunci lain atau tampilkan semua kategori.</p>
  <button type="button" class="btn btn-garis btn-kecil" data-aksi="reset-etalase">Reset filter</button>
</div>"""
      else
        s"""<div class="product-grid">
    ${tampil.map(kartuProduk).mkString("\n    ")}
  </div>"""

    val totalStokSemua = model.katalog.foldLeft(0.0)((total, baris) => total + baris.stokKg)

    s"""<section class="hero">
  <div class="hero-inner">
    <div>
      <span class="eyebrow">Etalase PalawijoHub</span>
      <h1>Beli palawija per kilogram untuk toko Anda.</h1>
      <p class="hero-lead">Harga dan stok tersedia mengikuti katalog admin. Saat stok kurang, Anda dapat memilih menunggu pengadaan atau membatalkan pesanan.</p>
      <div class="hero-points">
        <span><strong>${model.katalog.size}</strong> komoditas</span>
        <span><strong>${stok(totalStokSemua)} kg</strong> stok tersedia</span>
        <span><strong>FIFO</strong> batch tertua dikirim dulu</span>
      </div>
    </div>
    <aside class="hero-card">
      <span class="hero-card-label">Cara belanja</span>
      <ol class="hero-steps">
        <li><span>1</span><div><strong>Pilih komoditas</strong><small>Harga per kg dan stok tampil apa adanya.</small></div></li>
        <li><span>2</span><div><strong>Masukkan keranjang</strong><small>Atur jumlah kilogram yang Anda butuhkan.</small></div></li>
        <li><span>3</span><div><strong>Checkout</strong><small>Stok cukup: pesanan langsung dibuat. Stok kurang: tunggu pengadaan atau batal.</small></div></li>
      </ol>
      <p class="hero-card-note">Pembayaran dan pengiriman disepakati dengan admin.</p>
    </aside>
  </div>
</section>
<section class="etalase-grid">
  <div class="katalog-utama">
    <div class="katalog-head">
      <div>
        <span class="section-kicker">Katalog</span>
        <h2>Pilih palawija</h2>
        <p class="muted">${tampil.size} dari ${model.katalog.size} komoditas &middot; total stok ${stok(totalStok)} kg</p>
      </div>
      ${if adaFilter then s"""<button type="button" class="btn btn-garis btn-kecil" data-aksi="reset-etalase">Reset filter</button>""" else ""}
    </div>
    <div class="katalog-tools">
      <div class="filter-row" role="group" aria-label="Filter kategori">
        $chipKategori
      </div>
    </div>
    $daftar
  </div>
</section>"""

  private def kartuProduk(baris: Api.ItemKatalog): String =
    val item = baris.komoditas
    val habis = baris.stokKg <= 0.0
    s"""<article class="product-card">
  <a class="product-media art-${kelasKategori(item.kategori)}" href="#/produk/${esc(item.id)}" aria-label="Lihat detail ${esc(item.nama)}">
    <span class="product-badges"><span class="badge badge-cat">${esc(item.kategori)}</span></span>
    <span class="product-art" aria-hidden="true">${esc(inisial(item.nama))}</span>
  </a>
  <div class="product-body">
    <span class="seller-line">Dikelola PalawijoHub</span>
    <h3 class="product-title"><a href="#/produk/${esc(item.id)}">${esc(item.nama)}</a></h3>
    <div class="price-row">
      <span class="price">${rupiah(item.hargaJualPerKg)} <small>/ kg</small></span>
      <span class="stock-note">${stok(baris.stokKg)} kg</span>
    </div>
    <div class="product-foot">
      <span class="badge ${statusKelas(baris.status)}">${labelStok(baris.status)}</span>
      <button type="button" class="btn btn-utama btn-kecil" data-aksi="tambah-keranjang" data-id="${esc(item.id)}" data-qty="1" aria-label="Tambah ${esc(item.nama)} ke keranjang"${disabled(habis)}>${if habis then "Habis" else "Tambah"}</button>
    </div>
  </div>
</article>"""

  private def produk(model: Model): String =
    model.katalog.find(_.komoditas.id == model.komoditasDipilih.getOrElse("")) match
      case None =>
        s"""<section class="product-page">
  <div class="empty-state">
    <strong>Produk tidak ditemukan</strong>
    <p>Komoditas mungkin sudah tidak ada di katalog.</p>
    <a class="btn btn-utama btn-kecil" href="#/etalase">Kembali ke etalase</a>
  </div>
</section>"""
      case Some(baris) =>
        val item = baris.komoditas
        val habis = baris.stokKg <= 0.0
        val qty = Validasi.bacaAngka(model.draft.qtyEtalase).filter(Validasi.angkaPositif)
        val subtotal = qty.map(q => q * item.hargaJualPerKg).map(rupiah).getOrElse("-")
        s"""<section class="product-page">
  <nav class="breadcrumb" aria-label="Jejak navigasi">
    <a href="#/etalase">Etalase</a><span class="sep">/</span><span>${esc(item.kategori)}</span><span class="sep">/</span><strong>${esc(item.nama)}</strong>
  </nav>
  <div class="detail-grid">
    <div>
      <div class="gallery-main art-${kelasKategori(item.kategori)}">
        <span class="badge badge-cat">${esc(item.kategori)}</span>
        <span class="product-art product-art-besar" aria-hidden="true">${esc(inisial(item.nama))}</span>
      </div>
      <div class="detail-seller">
        <span class="seller-avatar" aria-hidden="true">PH</span>
        <div class="detail-seller-info"><strong>PalawijoHub</strong><span>Admin pemilik stok</span></div>
        <span class="pill">Penjual tunggal</span>
      </div>
    </div>
    <div class="detail-info">
      <h1>${esc(item.nama)}</h1>
      <div class="detail-meta">
        <span>${esc(item.id)}</span>
        <span>Kategori ${esc(item.kategori)}</span>
        <span class="badge ${statusKelas(baris.status)}">${labelStok(baris.status)}</span>
      </div>
      <div class="buy-box">
        <div class="buy-price"><strong>${rupiah(item.hargaJualPerKg)}</strong><span>/ kg</span></div>
        <p class="buy-stock">${if habis then "Stok habis. Batch baru muncul setelah pengadaan dicatat admin." else s"Stok tersedia <b>${stok(baris.stokKg)} kg</b>."}</p>
        <div class="buy-row">
          <div class="field">
            <label for="qty-etalase">Jumlah (kg)</label>
            <input id="qty-etalase" class="qty-input" type="number" min="0" step="0.1" inputmode="decimal" data-draft="qtyetalase" value="${esc(model.draft.qtyEtalase)}">
          </div>
          <div class="buy-subtotal"><span>Subtotal</span><strong>$subtotal</strong></div>
        </div>
        <div class="buy-actions">
          <button type="button" class="btn btn-utama btn-lg" data-aksi="tambah-keranjang" data-id="${esc(item.id)}"${disabled(habis)}>Tambah ke keranjang</button>
          <a class="btn btn-garis btn-lg" href="#/keranjang">Lihat keranjang</a>
        </div>
        <div class="trust-row">
          <div class="trust-item"><strong>Stok lot nyata</strong><span>Angka diambil dari sisa lot yang tercatat admin.</span></div>
          <div class="trust-item"><strong>FIFO</strong><span>Batch tertua dikirim lebih dulu.</span></div>
          <div class="trust-item"><strong>Stok kurang?</strong><span>Pilih tunggu pengadaan atau batalkan saat checkout.</span></div>
        </div>
      </div>
    </div>
  </div>
  <div class="detail-section">
    <div class="panel-box">
      <h2>Rincian komoditas</h2>
      <p>${esc(item.nama)} dijual per kilogram. Setiap pesanan divalidasi atomik: bila satu item kurang, pesanan tidak diproses sebagian.</p>
      <div class="spec-list">
        <div class="spec-row"><span>Kode</span><strong>${esc(item.id)}</strong></div>
        <div class="spec-row"><span>Kategori</span><strong>${esc(item.kategori)}</strong></div>
        <div class="spec-row"><span>Stok tersedia</span><strong>${stok(baris.stokKg)} kg</strong></div>
        <div class="spec-row"><span>Harga jual</span><strong>${rupiah(item.hargaJualPerKg)} / kg</strong></div>
      </div>
    </div>
    <div class="panel-box">
      <h2>Diskon volume</h2>
      <ul class="diskon-list">
        ${SalesLogic.tabelDiskon.map(a => s"<li><strong>${a.label}</strong><span>otomatis pada total berat pesanan</span></li>").mkString("\n        ")}
      </ul>
      <p class="muted kecil">Pembayaran dan pengiriman disepakati langsung dengan admin.</p>
    </div>
  </div>
</section>"""

  private def ringkasanKeranjang(model: Model): String =
    val (subtotal, diskon, total) = State.totalKeranjang(model)
    val items = State.keranjangTerkini(model)
    val totalKg = items.foldLeft(0.0)((t, item) => t + item.qtyKg)
    val aturan = SalesLogic.aturanBerlaku(totalKg).map(a => s"${a.label} berlaku").getOrElse("Belum ada diskon volume")
    val diskonBaris = if diskon > 0.0 then barisTotal("Diskon volume", s"&minus;${rupiah(diskon)}") else ""
    s"""<div class="total-list">
  ${barisTotal("Total berat", s"${stok(totalKg)} kg")}
  ${barisTotal("Subtotal", rupiah(subtotal))}
  $diskonBaris
  <div class="total-aturan">$aturan</div>
  <div class="total-bersih">${barisTotal("Total tagihan", rupiah(total))}</div>
</div>"""

  private def keranjang(model: Model): String =
    val stokPerItem = model.katalog.map(baris => baris.komoditas.id -> baris.stokKg).toMap
    val namaPerItem = model.katalog.map(baris => baris.komoditas.id -> baris.komoditas.nama).toMap

    val isi =
      if model.keranjang.isEmpty then
        s"""<div class="empty-state empty-cart">
  <strong>Keranjang masih kosong</strong>
  <p>Pilih palawija dari etalase, lalu atur jumlahnya di sini.</p>
  <a class="btn btn-toko btn-kecil" href="#/etalase">Mulai belanja</a>
</div>"""
      else
        val barang = State.keranjangTerkini(model)
          .map { item =>
            val namaItem = namaPerItem.getOrElse(item.komoditasId, item.komoditasId)
            val tersedia = stokPerItem.getOrElse(item.komoditasId, 0.0)
            val penuh = item.qtyKg >= tersedia
            s"""<article class="cart-item">
  <div class="cart-produk">
    <a class="cart-thumb" href="#/produk/${esc(item.komoditasId)}" aria-label="Lihat ${esc(namaItem)}"><span aria-hidden="true">${esc(inisial(namaItem))}</span></a>
    <div class="cart-info">
      <span class="cart-meta">${esc(item.komoditasId)}</span>
      <a class="cart-name" href="#/produk/${esc(item.komoditasId)}">${esc(namaItem)}</a>
      <span class="cart-price">${rupiah(item.hargaPerKg)} / kg &middot; stok ${stok(tersedia)} kg</span>
    </div>
  </div>
  <div class="cart-harga"><strong>${rupiah(item.hargaPerKg)}</strong><small>/ kg</small></div>
  <div class="cart-jumlah">
    <div class="qty-stepper" role="group" aria-label="Jumlah ${esc(namaItem)}">
      <button type="button" data-aksi="ubah-qty-keranjang" data-id="${esc(item.komoditasId)}" data-delta="-1" aria-label="Kurangi jumlah ${esc(namaItem)}"${disabled(item.qtyKg <= 0.1)}>&minus;</button>
      <span>${stok(item.qtyKg)} kg</span>
      <button type="button" data-aksi="ubah-qty-keranjang" data-id="${esc(item.komoditasId)}" data-delta="1" aria-label="Tambah jumlah ${esc(namaItem)}"${disabled(penuh)}>+</button>
    </div>
  </div>
  <strong class="cart-subtotal">${rupiah(item.qtyKg * item.hargaPerKg)}</strong>
  <button type="button" class="cart-remove" data-aksi="hapus-item" data-id="${esc(item.komoditasId)}" aria-label="Hapus ${esc(namaItem)} dari keranjang">Hapus</button>
</article>"""
          }
          .mkString("\n    ")

        val (_, diskon, total) = State.totalKeranjang(model)
        val diskonBaris = if diskon > 0.0 then barisTotal("Diskon volume", s"&minus;${rupiah(diskon)}") else ""
        s"""<div class="cart-table">
  <div class="cart-table-head" aria-hidden="true">
    <span>Produk</span><span>Harga satuan</span><span>Jumlah</span><span>Total</span><span>Aksi</span>
  </div>
  $barang
  <div class="cart-checkout-bar">
    <div class="cart-bar-inner">
      <button type="button" class="hint-link" data-aksi="kosongkan-keranjang">Hapus semua</button>
      <div class="cart-bar-actions">
        <div class="cart-bar-total">
          <span>Total (<strong>${model.keranjang.size}</strong> produk)</span>
          $diskonBaris
          <strong>${rupiah(total)}</strong>
        </div>
        <a class="btn btn-toko btn-lg" href="#/checkout">Checkout</a>
      </div>
    </div>
  </div>
</div>"""

    s"""<section class="cart-page">
  <nav class="breadcrumb" aria-label="Jejak navigasi">
    <a href="#/etalase">Etalase</a><span class="sep">/</span><strong>Keranjang</strong>
  </nav>
  <div class="cart-head">
    <div><span class="section-kicker">Belanja</span><h1>Keranjang</h1><p class="muted">Periksa jumlah, lalu lanjutkan ke checkout.</p></div>
  </div>
  $isi
</section>"""

  private def panelKekurangan(model: Model): String =
    if model.kekurangan.isEmpty then ""
    else
      val baris = model.kekurangan
        .map(k =>
          s"""<tr>
  <td>${esc(k.nama)}</td>
  <td class="num">${stok(k.dimintaKg)} kg</td>
  <td class="num">${stok(k.tersediaKg)} kg</td>
  <td class="num">${stok(k.kekuranganKg)} kg</td>
</tr>"""
        )
        .mkString("\n      ")
      s"""<div class="alert galat" role="alert">
  <strong>Stok tidak mencukupi</strong> &mdash; tidak ada data yang berubah. Pilih tindakan di bawah.
</div>
<div class="table-wrap">
  <table class="table tabel-kekurangan">
    <thead><tr><th>Komoditas</th><th class="num">Diminta</th><th class="num">Tersedia</th><th class="num">Kekurangan</th></tr></thead>
    <tbody>
      $baris
    </tbody>
  </table>
</div>
<div class="pilihan-stok-kurang">
  <button type="button" class="btn btn-utama" data-aksi="checkout-wait"${disabled(model.mengirim)}>Tunggu pengadaan</button>
  <button type="button" class="btn btn-garis" data-aksi="batal-checkout"${disabled(model.mengirim)}>Batalkan pesanan</button>
</div>
<p class="ket-tunggu">Tunggu pengadaan: pesanan disimpan berstatus <strong>Menunggu Pengadaan</strong> dengan harga satuan dan diskon yang sudah dibekukan; stok belum dipotong dan admin akan mencarikan barang dari pemasok. Batalkan: tidak ada pesanan yang dibuat.</p>"""

  private def checkout(model: Model): String =
    if model.keranjang.isEmpty then
      s"""<section class="cart-page">
  <div class="empty-state empty-cart">
    <strong>Keranjang masih kosong</strong>
    <p>Checkout membutuhkan minimal satu produk.</p>
    <a class="btn btn-utama btn-kecil" href="#/etalase">Kembali ke etalase</a>
  </div>
</section>"""
    else
      val namaPerItem = model.katalog.map(baris => baris.komoditas.id -> baris.komoditas.nama).toMap
      val barang = State.keranjangTerkini(model)
        .map { item =>
          val namaItem = namaPerItem.getOrElse(item.komoditasId, item.komoditasId)
          s"""<li>
  <div class="checkout-produk">
    <a class="cart-thumb" href="#/produk/${esc(item.komoditasId)}" aria-label="Lihat ${esc(namaItem)}"><span aria-hidden="true">${esc(inisial(namaItem))}</span></a>
    <div><strong>${esc(namaItem)}</strong><small>${stok(item.qtyKg)} kg &times; ${rupiah(item.hargaPerKg)} / kg</small></div>
  </div>
  <strong>${rupiah(item.qtyKg * item.hargaPerKg)}</strong>
</li>"""
        }
        .mkString("\n        ")

      s"""<section class="cart-page checkout-page">
  <nav class="breadcrumb" aria-label="Jejak navigasi">
    <a href="#/etalase">Etalase</a><span class="sep">/</span><a href="#/keranjang">Keranjang</a><span class="sep">/</span><strong>Checkout</strong>
  </nav>
  <div class="cart-head">
    <div><span class="section-kicker">Checkout</span><h1>Selesaikan pesanan</h1><p class="muted">Server memeriksa stok seluruh item secara atomik saat pesanan dikirim.</p></div>
  </div>
  <div class="checkout-grid">
    <div class="checkout-main">
      ${panelKekurangan(model)}
      <section class="panel-box">
        <div class="checkout-card-head"><span class="checkout-step">1</span><h2>Pesanan atas nama</h2></div>
        <p class="muted">Nama toko pada akun Anda dipakai sebagai nama pemesan; identitas ditentukan dari sesi server.</p>
      </section>
      <section class="panel-box">
        <div class="checkout-card-head"><span class="checkout-step">2</span><h2>Produk pesanan</h2><a class="hint-link" href="#/keranjang">Ubah</a></div>
        <ul class="checkout-items">
        $barang
        </ul>
      </section>
      <section class="panel-box">
        <div class="checkout-card-head"><span class="checkout-step">3</span><h2>Pembayaran</h2></div>
        <div class="checkout-pay"><strong>COD / transfer bank</strong><span>Disepakati dengan admin</span></div>
      </section>
    </div>
    <aside class="panel cart-summary">
      <div class="panel-head"><div><span class="eyebrow">Ringkasan</span><h2>Total pesanan</h2></div></div>
      ${ringkasanKeranjang(model)}
      <button type="button" class="btn btn-toko btn-blok btn-lg" data-aksi="kirim-checkout"${disabled(model.mengirim)}>${if model.mengirim then "Memproses&hellip;" else "Buat pesanan"}</button>
      <a class="hint-link cart-lanjut" href="#/keranjang">&larr; Kembali ke keranjang</a>
    </aside>
  </div>
</section>"""

  private def pesananSaya(model: Model): String =
    val daftar =
      if model.pesananSaya.isEmpty then
        kosong("Belum ada pesanan. Mulai dari etalase, lalu lakukan checkout.")
      else
        s"""<div class="order-grid">
    ${model.pesananSaya.map(kartuPesananSaya(_, model.mengirim)).mkString("\n    ")}
  </div>"""
    s"""${judulHalaman(
        "Pesanan Saya",
        "Riwayat pesanan toko Anda",
        "Harga satuan dan diskon dibekukan saat checkout. Pesanan Menunggu Pengadaan dapat Anda batalkan kapan saja.",
        """<a class="btn btn-utama" href="#/etalase">Belanja lagi</a>"""
      )}
<section class="panel">$daftar</section>"""

  private def kartuPesananSaya(pesanan: Api.PesananUser, mengirim: Boolean): String =
    val baris = pesanan.items
      .map(item =>
        s"""<li><span>${esc(item.nama)}</span><strong>${stok(item.qtyKg)} kg</strong><small>${rupiah(item.hargaPerKg)} / kg</small></li>"""
      )
      .mkString("\n      ")
    val total = pesanan.subtotal - pesanan.diskon
    val diskonBaris =
      if pesanan.diskon > 0.0 then s"""<div><span class="muted">Diskon volume</span><strong>&minus;${rupiah(pesanan.diskon)}</strong></div>"""
      else ""
    val aksi =
      if pesanan.status == StatusPesanan.MenungguPengadaan then
        s"""<button type="button" class="btn btn-kecil btn-bahaya" data-aksi="batalkan-pesanan" data-id="${esc(pesanan.id)}"${disabled(mengirim)}>Batalkan</button>"""
      else ""
    s"""<article class="order-card">
  <div class="order-card-head">
    <div><strong>${esc(pesanan.id)}</strong><span>${esc(Format.tanggalIndonesia(pesanan.tanggal))}</span></div>
    ${badgePesanan(pesanan.status)}
  </div>
  <ul class="order-items">$baris</ul>
  <div class="order-card-foot">
    <div>
      <div><span class="muted">Subtotal</span><strong>${rupiah(pesanan.subtotal)}</strong></div>
      $diskonBaris
      <div><span class="muted">Total</span><strong>${rupiah(total)}</strong></div>
    </div>
    <div class="order-aksi">$aksi</div>
  </div>
</article>"""

  // ---------------------------------------------------------------------------
  // Dashboard admin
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
    val kpi =
      s"""<section class="stat-grid" aria-label="Ringkasan utama">
  ${kartuStat("Nilai persediaan", rupiah(rekap.totalAset), s"${data.lotAktif} lot aktif", "aset")}
  ${kartuStat("Omzet", rupiah(rekap.omzet), s"${data.jumlahPesanan} pesanan tercatat", "omzet")}
  ${kartuStat("Laba bersih", rupiah(rekap.laba), "Setelah HPP, diskon, dan karung", "laba")}
  ${kartuStat("Perlu perhatian", s"${rekap.stokMenipis + rekap.pesananMenunggu + rekap.menungguPengadaan}", s"${rekap.stokMenipis} stok menipis &middot; ${rekap.menungguPengadaan} tunggu pengadaan &middot; ${rekap.pesananMenunggu} tunggu kemas", "perhatian")}
</section>"""

    val kekurangan =
      if data.kekurangan.isEmpty then
        s"""<section class="panel">
  <div class="panel-head"><div><span class="eyebrow">F3</span><h2>Kekurangan stok</h2></div><a class="hint-link" href="#/pesanan">Buka pesanan</a></div>
  ${kosong("Tidak ada pesanan yang menunggu pengadaan.")}
</section>"""
      else
        val baris = data.kekurangan
          .map(k =>
            s"""<tr>
  <td>${esc(k.nama)}</td>
  <td class="num">${stok(k.dimintaKg)} kg</td>
  <td class="num">${stok(k.tersediaKg)} kg</td>
  <td class="num">${stok(k.kekuranganKg)} kg</td>
  <td class="aksi-sel"><button type="button" class="btn btn-kecil btn-garis" data-aksi="siapkan-pengadaan" data-id="${esc(k.komoditasId)}" data-qty="${Format.input(k.kekuranganKg)}">Siapkan</button></td>
</tr>"""
          )
          .mkString("\n      ")
        s"""<section class="panel">
  <div class="panel-head"><div><span class="eyebrow">F3</span><h2>Kekurangan stok</h2></div><a class="hint-link" href="#/pesanan">Buka pesanan</a></div>
  <div class="table-wrap">
  <table class="table tabel-kekurangan">
    <thead><tr><th>Komoditas</th><th class="num">Kebutuhan</th><th class="num">Tersedia</th><th class="num">Kekurangan</th><th></th></tr></thead>
    <tbody>
      $baris
    </tbody>
  </table>
  </div>
</section>"""

    val menungguPengadaan =
      if data.menungguPengadaan.isEmpty then ""
      else
        s"""<section class="panel">
  <div class="panel-head"><div><span class="eyebrow">Antrean</span><h2>Pesanan Menunggu Pengadaan</h2></div><a class="hint-link" href="#/pesanan">Proses di halaman Pesanan</a></div>
  <ul class="order-list">
    ${data.menungguPengadaan.map(barisPesananRingkas).mkString("\n    ")}
  </ul>
</section>"""

    val restock =
      if data.restock.isEmpty then
        s"""<section class="panel">
  <div class="panel-head"><div><span class="eyebrow">Rekomendasi</span><h2>Restock terjadwal</h2></div></div>
  ${kosong("Semua komoditas berada di atas stok minimum.")}
</section>"""
      else
        s"""<section class="panel">
  <div class="panel-head"><div><span class="eyebrow">Rekomendasi</span><h2>Restock yang disarankan</h2></div><span class="hint">Target dua kali stok minimum</span></div>
  <ul class="restock-list">
    ${data.restock.map(barisRestock).mkString("\n    ")}
  </ul>
</section>"""

    val menungguKemas =
      if data.menungguKemas.isEmpty then
        s"""<section class="panel">
  <div class="panel-head"><div><span class="eyebrow">Antrean</span><h2>Pesanan menunggu kemas</h2></div><a class="hint-link" href="#/pengemasan">Buka pengemasan</a></div>
  ${kosong("Tidak ada pesanan yang menunggu dikemas.")}
</section>"""
      else
        s"""<section class="panel">
  <div class="panel-head"><div><span class="eyebrow">Antrean</span><h2>Pesanan menunggu kemas</h2></div><a class="hint-link" href="#/pengemasan">Buka pengemasan</a></div>
  <ul class="order-list">
    ${data.menungguKemas.map(barisPesananRingkas).mkString("\n    ")}
  </ul>
</section>"""

    val aktivitas =
      if data.aktivitas.isEmpty then kosong("Belum ada transaksi. Mulai dari pengadaan.")
      else
        s"""<div class="activity-list">
    ${data.aktivitas.map(barisAktivitas).mkString("\n    ")}
  </div>"""

    val kinerja =
      if data.kinerja.isEmpty then kosong("Kinerja komoditas muncul setelah ada pesanan.")
      else
        s"""<div class="table-wrap">
  <table class="table">
    <thead><tr><th>Komoditas</th><th class="num">Terjual</th><th class="num">Omzet</th><th class="num">Laba</th><th class="num">Margin</th></tr></thead>
    <tbody>
      ${data.kinerja.map(barisKinerja).mkString("\n      ")}
    </tbody>
  </table>
</div>"""

    s"""${judulHalaman(
        "Dashboard",
        "Ringkasan operasional",
        "Stok, penjualan, dan laba dalam satu pandangan. Angka diturunkan dari buku besar, bukan diisi manual.",
        s"""<a class="btn btn-garis" href="#/inventaris">Lihat inventaris</a><a class="btn btn-utama" href="#/pengadaan">Catat pengadaan</a>"""
      )}
$kpi
${section("F3", "Kekurangan stok pesanan", kekurangan)}
${section("Perlu tindakan", "Restock dan antrean", s"""<div class="dua-kolom">$restock$menungguKemas</div>""")}
$menungguPengadaan
${section("Jejak operasional", "Aktivitas terbaru", s"""<section class="panel">$aktivitas</section>""")}
${section("Kontribusi komoditas", "Kinerja penjualan", s"""<section class="panel">$kinerja</section>""")}"""

  private def barisPesananRingkas(pesanan: Pesanan): String =
    val kg = pesanan.items.foldLeft(0.0)((total, item) => total + item.qtyKg)
    s"""<li>
  <div><strong>${esc(pesanan.pelanggan)}</strong><small>${esc(pesanan.id)} &middot; ${stok(kg)} kg &middot; ${pesanan.items.size} item</small></div>
  <div class="kanan">${rupiah(pesanan.subtotal - pesanan.diskon)} ${badgePesanan(pesanan.status)}</div>
</li>"""

  private def barisRestock(item: RekomendasiRestock): String =
    s"""<li>
  <div class="restock-main">
    <div class="restock-nama">${esc(item.nama)} ${badgeStok(item.status)}</div>
    <div class="restock-meta">Stok ${stok(item.stokKg)} kg &middot; minimum ${angka(item.minimumKg)} kg &middot; target ${angka(item.targetKg)} kg</div>
  </div>
  <div class="restock-aksi">
    <strong>+${angka(item.saranKg)} kg</strong>
    <button type="button" class="btn btn-kecil btn-garis" data-aksi="siapkan-pengadaan" data-id="${esc(item.komoditasId)}" data-qty="${Format.input(item.saranKg)}">Siapkan</button>
  </div>
</li>"""

  private def barisAktivitas(transaksi: Transaksi): String =
    val kelas = if transaksi.jenis == "Pengadaan" then "masuk" else "keluar"
    s"""<div class="activity">
  <span class="activity-tanggal">${esc(Format.tanggalPendek(transaksi.tanggal))}</span>
  <span class="activity-jenis $kelas">${esc(transaksi.jenis)}</span>
  <span class="activity-teks">${esc(transaksi.ringkasan)}</span>
  <strong class="activity-nilai">${rupiah(transaksi.nilai)}</strong>
</div>"""

  private def barisKinerja(kinerja: ReportLogic.KinerjaKomoditas): String =
    s"""<tr>
  <td><strong>${esc(kinerja.nama)}</strong></td>
  <td class="num">${stok(kinerja.qtyKg)} kg</td>
  <td class="num">${rupiah(kinerja.omzetBruto - kinerja.diskon)}</td>
  <td class="num ${if kinerja.laba >= 0 then "positif" else "negatif"}">${rupiah(kinerja.laba)}</td>
  <td class="num">${Format.persen(kinerja.marginPersen)}</td>
</tr>"""

  // ---------------------------------------------------------------------------
  // Inventaris admin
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

    val tabel =
      if hasil.isEmpty then kosong("Tidak ada komoditas yang cocok dengan pencarian.")
      else
        s"""<div class="table-wrap">
  <table class="table table-inventaris">
    <thead><tr><th>Komoditas</th><th class="num">Stok</th><th class="num">HPP</th><th class="num">Harga jual</th><th>Status</th><th></th></tr></thead>
    <tbody>
      ${hasil.map(barisInventaris(_, dipilih.map(_.komoditas.id))).mkString("\n      ")}
    </tbody>
  </table>
</div>"""

    val detail = dipilih match
      case None        => s"""<section class="panel detail-panel">${kosong("Pilih komoditas untuk melihat kartu stok.")}</section>"""
      case Some(baris) => detailKomoditas(model, state, baris, ringkasan)

    s"""${judulHalaman(
        "Inventaris",
        "Stok per lot",
        "Stok, HPP, dan status dihitung dari lot yang tersisa. Klik komoditas untuk membuka kartu stok.",
        s"""<a class="btn btn-garis" href="#/pengadaan">Catat stok masuk</a>"""
      )}
<section class="toolbar panel">
  <div class="field cari-field">
    <label for="cari-inventaris">Cari komoditas</label>
    <input id="cari-inventaris" type="search" data-draft="cari" value="${esc(model.draft.cari)}" placeholder="Nama, kategori, atau kode&hellip;" autocomplete="off">
  </div>
  <div class="field">
    <label for="filter-stok">Status</label>
    <select id="filter-stok" data-filter="stok">$filterOpsi</select>
  </div>
  <div class="toolbar-meta">
    <span><strong>${hasil.size}</strong> dari ${ringkasan.size} komoditas</span>
    <span class="muted">Nilai persediaan ${rupiah(InventoryLogic.nilaiPersediaan(state.lots))}</span>
  </div>
</section>
<div class="split">
  <section class="panel list-panel"><div class="panel-head"><div><h2>Daftar komoditas</h2></div><span class="hint">HPP rata-rata tertimbang</span></div>$tabel</section>
  $detail
</div>"""

  private def barisInventaris(baris: RingkasanStok, terpilih: Option[String]): String =
    val item = baris.komoditas
    val aktif = if terpilih.contains(item.id) then " class=\"baris-aktif\"" else ""
    s"""<tr$aktif>
  <td><a class="nama-link" href="#/inventaris/${esc(item.id)}"><strong>${esc(item.nama)}</strong><small>${esc(item.id)} &middot; ${esc(item.kategori)}</small></a></td>
  <td class="num">${stok(baris.stokKg)} kg</td>
  <td class="num">${rupiah(baris.hppKg)}</td>
  <td class="num">${rupiah(item.hargaJualPerKg)}</td>
  <td>${badgeStok(baris.status)}</td>
  <td class="aksi-sel"><a class="btn btn-kecil btn-garis" href="#/inventaris/${esc(item.id)}">Kartu stok</a></td>
</tr>"""

  private def detailKomoditas(
      model: Model,
      state: AppState,
      baris: RingkasanStok,
      semua: List[RingkasanStok]
  ): String =
    val item = baris.komoditas
    val lots = InventoryLogic.lotKomoditas(state.lots, item.id).sortBy(_.tanggalMasuk)
    val kartu = HistoryLogic.kartuStok(state.mutasi, item.id)
    val kartuTampil = kartu.filter(k => model.filterKartu.jenis.forall(_ == k.mutasi.jenis))
    val saran = InventoryLogic.rekomendasiRestock(semua).find(_.komoditasId == item.id)

    val opsiKartu = FilterKartu.values.toList
      .map(filter =>
        s"""<option value="${filter.toString.toLowerCase}"${if filter == model.filterKartu then " selected" else ""}>${filter.label}</option>"""
      )
      .mkString

    val tabelLot =
      if lots.isEmpty then kosong("Belum ada lot untuk komoditas ini.")
      else
        s"""<div class="table-wrap">
  <table class="table">
    <thead><tr><th>Lot</th><th class="num">Masuk</th><th class="num">Sisa</th><th class="num">HPP</th><th>Tanggal</th></tr></thead>
    <tbody>
      ${lots.map(barisLot).mkString("\n      ")}
    </tbody>
  </table>
</div>"""

    val tabelKartu =
      if kartuTampil.isEmpty then kosong("Belum ada mutasi yang cocok dengan filter.")
      else
        s"""<div class="table-wrap">
  <table class="table">
    <thead><tr><th>Tanggal</th><th>Jenis</th><th class="num">Qty</th><th class="num">Saldo</th><th>Referensi</th></tr></thead>
    <tbody>
      ${kartuTampil.map(barisKartu).mkString("\n      ")}
    </tbody>
  </table>
</div>"""

    s"""<aside class="panel detail-panel">
  <div class="panel-head">
    <div><span class="eyebrow">Kartu stok</span><h2>${esc(item.nama)}</h2><p class="muted">${esc(item.id)} &middot; ${esc(item.kategori)}</p></div>
    ${badgeStok(baris.status)}
  </div>
  <div class="info-grid">
    ${kolom("Stok saat ini", s"${stok(baris.stokKg)} kg")}
    ${kolom("HPP rata-rata", rupiah(baris.hppKg))}
    ${kolom("Harga jual", rupiah(item.hargaJualPerKg))}
    ${kolom("Stok minimum", s"${angka(item.stokMinimumKg)} kg")}
  </div>
  <div class="mini-form">
    <div class="field">
      <label for="hargajual-${esc(item.id)}">Ubah harga jual per kg</label>
      <input id="hargajual-${esc(item.id)}" type="number" min="0" step="100" inputmode="numeric" data-draft="hargajual" value="${esc(model.draft.hargaJual)}" placeholder="${angka(item.hargaJualPerKg)}">
    </div>
    <div class="field">
      <label for="minimum-${esc(item.id)}">Ubah stok minimum (kg)</label>
      <input id="minimum-${esc(item.id)}" type="number" min="0" step="1" inputmode="decimal" data-draft="stokminimum" value="${esc(model.draft.stokMinimum)}" placeholder="${angka(item.stokMinimumKg)}">
    </div>
    <button type="button" class="btn btn-garis" data-aksi="simpan-komoditas" data-id="${esc(item.id)}"${disabled(model.mengirim)}>Simpan perubahan</button>
  </div>
  ${saran
      .map(r =>
        s"""<div class="callout"><div><strong>Saran restock +${angka(r.saranKg)} kg</strong><span>Target ${angka(r.targetKg)} kg agar kembali aman.</span></div><button type="button" class="btn btn-kecil btn-utama" data-aksi="siapkan-pengadaan" data-id="${esc(item.id)}" data-qty="${Format.input(r.saranKg)}">Siapkan</button></div>"""
      )
      .getOrElse("")}
  <div class="subhead"><h3>Lot stok</h3><span class="hint">${lots.count(_.sisaKg > 0)} lot aktif</span></div>
  $tabelLot
  <div class="subhead"><h3>Buku besar mutasi</h3><select class="select-kecil" data-filter="kartu" aria-label="Filter mutasi">$opsiKartu</select></div>
  $tabelKartu
</aside>"""

  private def barisLot(lot: Lot): String =
    val asal = lot.pengadaanId.map(id => s"Pengadaan $id").getOrElse("Stok awal")
    s"""<tr>
  <td><strong>${esc(lot.id)}</strong><small class="muted">${esc(asal)}</small></td>
  <td class="num">${stok(lot.qtyMasukKg)} kg</td>
  <td class="num">${stok(lot.sisaKg)} kg</td>
  <td class="num">${rupiah(lot.hppPerKg)}</td>
  <td>${esc(Format.tanggalPendek(lot.tanggalMasuk))}</td>
</tr>"""

  private def barisKartu(baris: HistoryLogic.BarisKartu): String =
    val mutasi = baris.mutasi
    val kelas = mutasi.jenis match
      case JenisMutasi.Masuk  => "masuk"
      case JenisMutasi.Keluar => "keluar"
    val tanda = mutasi.jenis match
      case JenisMutasi.Masuk  => "+"
      case JenisMutasi.Keluar => "&minus;"
    s"""<tr>
  <td>${esc(Format.tanggalPendek(mutasi.tanggal))}</td>
  <td><span class="activity-jenis $kelas">${mutasi.jenis}</span></td>
  <td class="num">$tanda${stok(mutasi.qtyKg)} kg</td>
  <td class="num">${stok(baris.saldoSetelah)} kg</td>
  <td>${esc(mutasi.referensi)}</td>
</tr>"""

  // ---------------------------------------------------------------------------
  // Pengadaan admin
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
        s"""<div class="info-grid">
  ${kolom("Stok saat ini", s"${stok(baris.stokKg)} kg")}
  ${kolom("HPP rata-rata", rupiah(baris.hppKg))}
  ${kolom("Stok minimum", s"${angka(baris.komoditas.stokMinimumKg)} kg")}
  ${kolom("Status", baris.status.toString)}
</div>
<p class="muted">HPP baru dihitung rata-rata tertimbang dari sisa lot lama dan lot masuk ini.</p>"""
      }
      .getOrElse("")

    val restockPanel =
      if saran.isEmpty then kosong("Tidak ada komoditas di bawah stok minimum.")
      else
        s"""<ul class="restock-list">
    ${saran.map(barisRestock).mkString("\n    ")}
  </ul>"""

    val riwayat =
      if recent.isEmpty then kosong("Belum ada pengadaan tercatat.")
      else
        s"""<div class="table-wrap">
  <table class="table">
    <thead><tr><th>Pengadaan</th><th>Tanggal</th><th>Komoditas</th><th class="num">Qty</th><th class="num">Harga beli</th><th class="num">Total</th><th>Sumber</th></tr></thead>
    <tbody>
      ${recent.map(p => barisPengadaan(p, state)).mkString("\n      ")}
    </tbody>
  </table>
</div>"""

    s"""${judulHalaman(
        "Pengadaan",
        "Catat stok masuk",
        "Setiap pembelian menjadi lot baru dengan HPP sendiri; pemasok dicatat sebagai sumber, bukan akun.",
        s"""<a class="btn btn-garis" href="#/inventaris">Buka inventaris</a>"""
      )}
<div class="dua-kolom dua-kolom-form">
  <section class="panel">
    <div class="panel-head"><div><span class="eyebrow">Form pengadaan</span><h2>Pembelian dari pemasok</h2></div></div>
    <div class="form-grid">
      <div class="field span-2">
        <label for="komoditas-pengadaan">Komoditas</label>
        <select id="komoditas-pengadaan" data-draft="komoditaspengadaan">$opsiKomoditas</select>
      </div>
      <div class="field">
        <label for="qty-pengadaan">Jumlah (kg)</label>
        <input id="qty-pengadaan" type="number" min="0" step="0.1" inputmode="decimal" data-draft="qtypengadaan" value="${esc(model.draft.qtyPengadaan)}" placeholder="contoh 100">
      </div>
      <div class="field">
        <label for="harga-pengadaan">Harga beli per kg</label>
        <input id="harga-pengadaan" type="number" min="0" step="1" inputmode="numeric" data-draft="hargapengadaan" value="${esc(model.draft.hargaPengadaan)}" placeholder="contoh 4800">
      </div>
      <div class="field span-2">
        <label for="sumber-pengadaan">Sumber / pemasok</label>
        <input id="sumber-pengadaan" type="text" maxlength="120" data-draft="sumber" value="${esc(model.draft.sumber)}" placeholder="contoh Kebun Mitra">
      </div>
    </div>
    $info
    <div class="form-aksi">
      <button type="button" class="btn btn-utama" data-aksi="catat-pengadaan"${disabled(model.mengirim)}>${if model.mengirim then "Menyimpan&hellip;" else "Catat pengadaan"}</button>
      <span class="muted">Transaksi ditulis ke SQLite sebelum snapshot dimuat ulang.</span>
    </div>
  </section>
  <section class="panel">
    <div class="panel-head"><div><span class="eyebrow">Prioritas</span><h2>Saran restock</h2></div></div>
    $restockPanel
  </section>
</div>
${section("Riwayat pengadaan", "Terakhir dicatat", s"""<section class="panel">$riwayat</section>""")}"""

  private def barisPengadaan(p: Pengadaan, state: AppState): String =
    val nama = state.komoditas.find(_.id == p.komoditasId).map(_.nama).getOrElse(p.komoditasId)
    s"""<tr>
  <td><strong>${esc(p.id)}</strong></td>
  <td>${esc(Format.tanggalPendek(p.tanggal))}</td>
  <td>${esc(nama)}</td>
  <td class="num">${stok(p.qtyKg)} kg</td>
  <td class="num">${rupiah(p.hargaBeliPerKg)}</td>
  <td class="num">${rupiah(p.qtyKg * p.hargaBeliPerKg)}</td>
  <td>${esc(p.sumber)}</td>
</tr>"""

  // ---------------------------------------------------------------------------
  // Pesanan admin (F3)
  // ---------------------------------------------------------------------------

  private def halamanPesanan(model: Model): String =
    val state = adminState(model)
    val ringkasan = InventoryLogic.ringkasStok(state.komoditas, state.lots)
    val kekurangan = SalesLogic.hitungKekurangan(state)
    val antrean = state.pesanan
      .filter(_.status == StatusPesanan.MenungguPengadaan)
      .sortBy(p => (p.tanggal, p.id))
    val nama = state.komoditas.map(item => item.id -> item.nama).toMap

    val tabelKekurangan =
      if kekurangan.isEmpty then kosong("Tidak ada kekurangan: seluruh pesanan yang menunggu telah terpenuhi.")
      else
        val baris = kekurangan
          .map(k =>
            s"""<tr>
  <td><strong>${esc(k.nama)}</strong><small class="muted">${esc(k.komoditasId)}</small></td>
  <td class="num">${stok(k.dimintaKg)} kg</td>
  <td class="num">${stok(k.tersediaKg)} kg</td>
  <td class="num">${stok(k.kekuranganKg)} kg</td>
  <td class="aksi-sel"><button type="button" class="btn btn-kecil btn-garis" data-aksi="siapkan-pengadaan" data-id="${esc(k.komoditasId)}" data-qty="${Format.input(k.kekuranganKg)}">Siapkan pengadaan</button></td>
</tr>"""
          )
          .mkString("\n      ")
        s"""<div class="table-wrap">
  <table class="table tabel-kekurangan">
    <thead><tr><th>Komoditas</th><th class="num">Kebutuhan</th><th class="num">Tersedia</th><th class="num">Kekurangan</th><th></th></tr></thead>
    <tbody>
      $baris
    </tbody>
  </table>
</div>"""

    val daftarAntrean =
      if antrean.isEmpty then kosong("Tidak ada pesanan yang menunggu pengadaan.")
      else
        s"""<div class="order-grid">
    ${antrean.map(kartuAntreanPengadaan(_, nama, state, model.mengirim)).mkString("\n    ")}
  </div>"""

    val selesai = state.pesanan
      .filter(p => p.status == StatusPesanan.Dikemas || p.status == StatusPesanan.Selesai)
      .sortBy(p => (p.tanggal, p.id))
      .reverse
    val tabelSelesai =
      if selesai.isEmpty then kosong("Belum ada pesanan pada tahap pengemasan.")
      else
        val baris = selesai
          .map { p =>
            val kg = p.items.foldLeft(0.0)((total, item) => total + item.qtyKg)
            s"""<tr>
  <td><strong>${esc(p.id)}</strong></td>
  <td>${esc(p.pelanggan)}</td>
  <td>${esc(Format.tanggalPendek(p.tanggal))}</td>
  <td class="num">${stok(kg)} kg</td>
  <td class="num">${rupiah(p.subtotal - p.diskon)}</td>
  <td>${badgePesanan(p.status)}</td>
</tr>"""
          }
          .mkString("\n      ")
        s"""<div class="table-wrap">
  <table class="table">
    <thead><tr><th>Pesanan</th><th>Pelanggan</th><th>Tanggal</th><th class="num">Berat</th><th class="num">Total</th><th>Status</th></tr></thead>
    <tbody>$baris</tbody>
  </table>
</div>"""

    s"""${judulHalaman(
        "Pesanan",
        "Antrean & kekurangan",
        "Proses pesanan Menunggu Pengadaan berurutan menurut waktu masuk; server mengulang validasi atomik dan alokasi FIFO.",
        s"""<a class="btn btn-garis" href="#/pengemasan">Buka pengemasan</a>"""
      )}
${section("F3", "Kekurangan stok (kebutuhan pesanan dikurangi stok)", s"""<section class="panel">$tabelKekurangan</section>""")}
${section("Antrean", s"${antrean.size} pesanan Menunggu Pengadaan", s"""<section class="panel">$daftarAntrean</section>""")}
${section("Tahap pengemasan", "Pesanan Dikemas dan Selesai", s"""<section class="panel">$tabelSelesai</section>""")}"""

  private def kartuAntreanPengadaan(pesanan: Pesanan, nama: Map[String, String], state: AppState, mengirim: Boolean): String =
    val kg = pesanan.items.foldLeft(0.0)((total, item) => total + item.qtyKg)
    val itemBaris = pesanan.items
      .map(item =>
        s"""<li><span>${esc(nama.getOrElse(item.komoditasId, item.komoditasId))}</span><strong>${stok(item.qtyKg)} kg</strong><small>${rupiah(item.hargaPerKg)} / kg</small></li>"""
      )
      .mkString("\n      ")
    val kemasan = pesanan.kemasan.map(_.jumlahKarung).sum
    s"""<article class="order-card">
  <div class="order-card-head">
    <div><strong>${esc(pesanan.id)}</strong><span>${esc(pesanan.pelanggan)}</span><small>${esc(Format.tanggalPendek(pesanan.tanggal))} &middot; ${stok(kg)} kg &middot; $kemasan karung (rencana)</small></div>
    ${badgePesanan(pesanan.status)}
  </div>
  <ul class="order-items">$itemBaris</ul>
  <div class="order-card-foot">
    <div><span class="muted">Tagihan (dibekukan)</span><strong>${rupiah(pesanan.subtotal - pesanan.diskon)}</strong></div>
    <div class="order-aksi">
      <button type="button" class="btn btn-kecil btn-utama" data-aksi="proses-pesanan" data-id="${esc(pesanan.id)}"${disabled(mengirim)}>Proses</button>
      <button type="button" class="btn btn-kecil btn-bahaya" data-aksi="batalkan-pesanan" data-id="${esc(pesanan.id)}"${disabled(mengirim)}>Batalkan</button>
    </div>
  </div>
</article>"""

  // ---------------------------------------------------------------------------
  // Pengemasan admin (F4)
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
        s"""<div class="order-grid">
    ${pesananTampil.map(pesananKartu(_, state, nama, model.mengirim)).mkString("\n    ")}
  </div>"""

    s"""${judulHalaman(
        "Pengemasan",
        "Karung dan status",
        "Kebutuhan karung dihitung saat pesanan dibuat (50 kg per karung, Rp2.500). Status hanya dapat maju satu langkah.",
        s"""<span class="pill">${perluDikemas} menunggu</span>"""
      )}
<div class="dua-kolom dua-kolom-form">
  <section class="panel">
    <div class="panel-head"><div><span class="eyebrow">Pengaturan</span><h2>Kapasitas karung</h2></div><span class="pill">${angka(state.pengaturan.kapasitasKarung)} kg / karung</span></div>
    <div class="info-grid">
      ${kolom("Kapasitas", s"${angka(state.pengaturan.kapasitasKarung)} kg / karung")}
      ${kolom("Biaya", rupiah(state.pengaturan.biayaKarung) + " / karung")}
      ${kolom("Menunggu", angka(state.pesanan.count(_.status == StatusPesanan.Menunggu).toDouble))}
      ${kolom("Menunggu Pengadaan", angka(state.pesanan.count(_.status == StatusPesanan.MenungguPengadaan).toDouble))}
    </div>
    <p class="muted">Kapasitas dan biaya karung tetap mengikuti rancangan artikel (50 kg, Rp2.500).</p>
  </section>
  <section class="panel">
    <div class="panel-head"><div><span class="eyebrow">Antrean</span><h2>Filter pesanan</h2></div>
      <select class="select-kecil" data-filter="pesanan" aria-label="Filter pesanan">$filterOpsi</select>
    </div>
    <p class="muted">Pesanan berstatus Dikemas sudah dapat diselesaikan setelah seluruh karung disiapkan.</p>
  </section>
</div>
${section("Daftar pesanan", s"${pesananTampil.size} pesanan ditampilkan", s"""<section class="panel">$daftar</section>""")}"""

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
        s"""<button type="button" class="btn btn-kecil btn-utama" data-aksi="majukan-status" data-id="${esc(pesanan.id)}" data-nilai="dikemas"${disabled(mengirim)}>Dikemas</button>"""
      case StatusPesanan.Dikemas =>
        s"""<button type="button" class="btn btn-kecil btn-utama" data-aksi="majukan-status" data-id="${esc(pesanan.id)}" data-nilai="selesai"${disabled(mengirim)}>Selesai</button>"""
      case StatusPesanan.Selesai =>
        s"""<span class="muted kecil">Sudah diserahkan</span>"""
      case _ =>
        s"""<span class="muted kecil">Tidak tersedia</span>"""

    s"""<article class="order-card">
  <div class="order-card-head">
    <div><strong>${esc(pesanan.id)}</strong><span>${esc(pesanan.pelanggan)}</span><small>${esc(Format.tanggalPendek(pesanan.tanggal))} &middot; ${stok(totalKg)} kg</small></div>
    ${badgePesanan(pesanan.status)}
  </div>
  <ul class="order-items">$itemBaris</ul>
  <div class="order-card-foot">
    <div><span class="muted">Tagihan</span><strong>${rupiah(pesanan.subtotal - pesanan.diskon)}</strong></div>
    <div class="order-aksi">$aksi</div>
  </div>
</article>"""

  // ---------------------------------------------------------------------------
  // Riwayat admin (F6)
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
        s"""<div class="table-wrap">
  <table class="table table-riwayat">
    <thead><tr><th>Tanggal</th><th>Jenis</th><th>Ringkasan</th><th class="num">Nilai</th></tr></thead>
    <tbody>
      ${transaksi.map(barisTransaksi).mkString("\n      ")}
    </tbody>
  </table>
</div>"""

    s"""${judulHalaman(
        "Riwayat",
        "Jejak transaksi",
        "Pengadaan dan penjualan digabung dari sumber aslinya, lalu diurutkan dari yang terbaru.",
        s"""<a class="btn btn-garis" href="#/pengadaan">Catat pengadaan</a>"""
      )}
<section class="stat-grid stat-grid-tiga">
  ${kartuStat("Transaksi tampil", angka(transaksi.size.toDouble), "Sesuai filter", "aset")}
  ${kartuStat("Pengadaan", angka(pengadaan.toDouble), "Baris pembelian", "omzet")}
  ${kartuStat("Penjualan", angka(penjualan.toDouble), "Baris pesanan", "laba")}
</section>
<section class="toolbar panel">
  <div class="field">
    <label for="filter-riwayat">Jenis transaksi</label>
    <select id="filter-riwayat" data-filter="riwayat">$filterOpsi</select>
  </div>
  <div class="toolbar-meta">
    <span>Total nilai tampil <strong>${rupiah(totalNilai)}</strong></span>
  </div>
</section>
<section class="panel">$tabel</section>
<section class="panel danger-panel">
  <div>
    <span class="eyebrow">Berbahaya</span>
    <h2>Reset data demo</h2>
    <p>Menghapus seluruh pengadaan, pesanan, dan mutasi tambahan, lalu mengembalikan tujuh komoditas awal. Akun dan sesi tidak berubah. Tindakan ini tidak dapat dibatalkan.</p>
  </div>
  <button type="button" class="btn btn-bahaya" data-aksi="minta-reset"${disabled(model.mengirim)}>Reset ke data awal</button>
</section>"""

  private def barisTransaksi(transaksi: Transaksi): String =
    val kelas = if transaksi.jenis == "Pengadaan" then "masuk" else "keluar"
    s"""<tr>
  <td class="nowrap">${esc(Format.tanggalIndonesia(transaksi.tanggal))}</td>
  <td><span class="activity-jenis $kelas">${esc(transaksi.jenis)}</span></td>
  <td>${esc(transaksi.ringkasan)}</td>
  <td class="num">${rupiah(transaksi.nilai)}</td>
</tr>"""
