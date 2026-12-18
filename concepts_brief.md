# Konsep: Satu Buku Besar — PalawijoHub v4

Ringkasan hasil tujuh tinjauan (design, codebase, zoom-out, comprehension,
readiness, structural, inventive) atas hipotesis "layout seperti buku".

## Ringkasan

Situs ini menjadi **satu buku besar yang dijilid**: setiap layar adalah lembar
dari volume yang sama, bukan empat kulit berbeda. Yang membuatnya buku bukan
kolom margin atau nomor halaman palsu, melainkan **geometri lembar**: kepala
jalan (running head) dengan nomor bagian dan tanggal, daftar isi bernomor,
pembuka halaman dengan nomor bagian, garis rambut, angka tabular, dan lembar
cetak yang benar-benar bersih.

Hipotesis awal enam bagian dipangkas menjadi tiga yang bertahan. Yang dipangkas
bukan karena sulit, tetapi karena terbukti kostum: kolom margin hanya ada di
desktop (jadi di ponsel — perangkat yang dipakai pemilik toko — buku itu
hilang), nomor halaman tidak punya halaman, dan kolofon yang menyebut nama
huruf adalah desainer berbicara pada dirinya sendiri.

## Analisis

**Kontradiksi inti (inventive).** Buku ingin satu pembaca berjalan maju dalam
urutan yang digubah; buku besar operasional adalah permukaan keadaan serentak
yang ditanyai dalam urutan apa pun, berkali-kali sejam, oleh beberapa tangan.
Nilainya justru pada kolom yang tidak bergeser. Jadi ukuran buku (66ch, irama
prosa) salah untuk tabel; kepadatan buku besar salah untuk seluruh halaman.
Resolusinya: **margin adalah buku, ukuran adalah buku besar, nomor adalah
posisi** — dan karena aplikasi ini tidak punya paginasi, nomor yang jujur adalah
nomor bagian, bukan folio.

**Buku sudah ada di sini (codebase, structural, zoom-out).** `jurnal-pita`
adalah kepala jalan. `lembar-folio` adalah folio. `indeks-baris` dengan nomor
dan hitungan hidup sudah menjadi daftar isi. `jurnal-kaki` sudah menjadi
kolofon. `sampul-edisi` sudah menyebut edisi. `rel-taut` + `rel-hitung` sudah
menjadi daftar isi admin dengan lencana. Menambah lapisan baru berarti
mengganti nama yang sudah ada — bukan menambah struktur.

**Kontrak yang mengikat (readiness, codebase).** Tes menolak kata `HPP`,
`Laba`, `LOT-01` di halaman pembeli; `querySelector` mengambil elemen pertama,
jadi bingkai tidak boleh memuat `data-aksi`, `id`, atau `.cart-badge` kedua;
`renderDashboard(data)` dipanggil langsung oleh tes tanpa `Model`, jadi bingkai
tidak boleh masuk ke dalamnya; CSP `style-src 'self'` melarang gaya inline
untuk titik-titik pemandu.

**Cacat nyata yang ditemukan.** Pita admin `--hutan` adalah satu-satunya
elemen yang dijamin gagal cetak: latar dibuang peramban, teks kertas tetap
terang, hasilnya putih di atas putih (design, readiness — dua tinjauan terpisah
menemukannya sendiri). Ini bukan soal selera; ini bug.

## Tujuan dan Bukan Tujuan

Tujuan:
- Satu identitas lembar untuk ketiga kerangka (auth, pembeli, admin).
- Nomor bagian yang stabil, diturunkan dari `Halaman.menuAdmin` — tanpa state baru.
- Kepala jalan + cap data di kaki setiap lembar.
- Lembar cetak yang jujur untuk kartu stok, pesanan, dan pengadaan.
- Admin tidak lagi berupa pita gelap; kontras teks diukur ulang.

Bukan tujuan:
- Paginasi, nomor halaman, atau navigasi maju-mundur.
- Kolom margin dengan catatan pinggir.
- Mengubah logika bisnis, skema, API, rute, atau pemilih yang diuji.
- Serif untuk teks isi (menurunkan kepadatan di tempat yang paling butuh).

## Alternatif yang Ditimbang

1. **Kolom margin + catatan pinggir dari data nyata.** Ditolak. Di 1280 ia
   mengambil 250–320px dari tabel yang butuh lebar itu; di 390 ia tidak ada,
   sehingga informasi yang sama hanya hidup di desktop. Itu inkonsistensi model
   informasi, bukan bingkai. Selain itu catatan pinggir cenderung mengulang
   angka yang sudah ada di badan — dua sumber kebenaran yang bisa basi.
2. **Daftar isi dengan titik pemandu.** Ditolak. Titik pemandu butuh `::before`
   yang sudah dipakai injeksi label tabel di ≤680px, membungkus buruk di 390,
   dan menambah derau glif tanpa menjadi tab stop. Nomor bagian saja cukup.
3. **Kolofon menyebut P052, Space Grotesk, Nimbus Mono.** Ditolak. Pemilik toko
   pukul enam pagi tidak peduli huruf apa ini; "edisi" bahkan aktif menyesatkan
   karena datanya hidup. Diganti **cap data**: kapan snapshot diambil dan dari
   apa angkanya diturunkan.
4. **Serif untuk teks isi.** Ditolak. Menurunkan baris per layar di tempat
   kepadatan justru bernilai. Serif tetap untuk judul dan angka besar.
5. **Nota pesanan sebagai dokumen cetak tersendiri (zoom-out).** Diterima
   sebagian: bukan rute baru, tetapi lembar cetak yang membuat nota, kereta, dan
   kartu stok tercetak sebagai halaman bersih. Satu berkas CSS, tanpa markup
   baru, tanpa rute baru.

## Keputusan dan Tahapan

**Keputusan.**

- **Pita admin menjadi kertas, bukan balok.** Latar ivory, kata merek tinta
  hutan, garis ganda rambut. Pita gelap dihapus; kontras teks kecil dipindah ke
  token tinta, dan fokus didefinisikan eksplisit (garis hutan 2px).
- **Kepala jalan dipakai bersama.** Admin memakai pola `jurnal-pita` yang sudah
  ada: kiri nomor bagian + nama, kanan tanggal server. Satu kelas, dua pemakai.
- **Nomor bagian dari `menuAdmin`.** `01 Dashboard` … `06 Riwayat`,
  `01 Etalase`, `02 Pesanan Saya`. Muncul di kepala jalan, di nav, dan di rubrik
  pembuka. Tidak ada state baru; rute dalam (`#/inventaris/PAW-01`) tetap
  menghasilkan nomor yang sama karena `Rute.dariHash` menciutkannya.
- **Cap data di kaki.** Menggantikan kalimat pemasaran: `Data per <tanggal> ·
  <n> lot aktif · <n> pesanan`. Halaman pembeli tidak menyebut HPP, laba, atau
  kode lot (kontrak tes).
- **Lembar cetak.** `@page`, kepala monokrom, kontrol disembunyikan, tabel tidak
  terpotong, `break-inside: avoid` pada baris dan nota, kepala jalan tercetak
  dengan tanggal. Ini menjadikan "seperti buku" literal dan berguna: pemilik
  toko bisa mencetak kartu stok atau nota pesanan.
- **Tiga catatan sampul menjadi alur nyata.** Daftar `01/02/03` di halaman masuk
  sudah berupa daftar bernomor; isinya diganti alur yang selama ini tidak bisa
  ditebak pengguna baru: pemasok → stok per lot → pesanan per kg → karung 50 kg.
  Tanpa markup baru.

**Dipangkas, dan alasannya:** kolom margin, catatan pinggir, folio, titik
pemandu, kolofon huruf, serif untuk isi, dan normalisasi posisi abstrak di
tujuh halaman. Semuanya kostum atau churn tata letak tanpa perubahan hierarki.

**Tahapan.**

1. Pita admin jadi kertas + kepala jalan bersama. Verifikasi: `scripts/test.sh`
   (16 uji perender) dan alur jsdom 13 langkah.
2. Nomor bagian di nav dan rubrik pembuka. Verifikasi: `.cart-badge` tetap satu
   dan bernilai `1`; tidak ada `data-aksi` baru di bingkai.
3. Cap data di kaki pembeli dan admin. Verifikasi: `!contains("HPP" | "Laba" |
   "LOT-01")` pada Etalase dan Produk.
4. Lembar cetak. Verifikasi: cetak manual A4; tidak ada uji otomatis untuk ini —
   batas yang harus disebut di laporan akhir.
5. Tangkapan layar 1440/1280/768/390 dan pemeriksaan limpahan horizontal.

Tahap paling mungkin gagal adalah tahap 2, karena semantik "elemen pertama"
pada `querySelector` tidak terlihat saat meninjau dan hanya muncul sebagai klik
jsdom pada simpul yang salah.
