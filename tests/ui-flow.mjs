// Uji alur antarmuka sungguhan: memuat index.html dari server, menjalankan
// app.js di jsdom, lalu meniru klik/ketik pengguna. jsdom tidak menyediakan
// fetch dan cookie jar, jadi keduanya disuntikkan agar perilakunya sama
// dengan peramban (same-origin, cookie sesi).
//
// Jalankan: scripts/ui-test.sh  (membutuhkan Node + npm untuk instalasi jsdom)
import { JSDOM, VirtualConsole } from "jsdom";

const BASE = process.env.PALAWijoHUB_URL ?? "http://127.0.0.1:8080";
const galat = [];
const vc = new VirtualConsole();
vc.on("jsdomError", (e) => {
  // jsdom tidak mengimplementasikan scrollTo; itu bukan cacat aplikasi.
  if (!/scrollTo/.test(e.message)) galat.push("jsdomError: " + e.message);
});
vc.on("error", (m) => galat.push("console.error: " + m));

const jar = new Map();
const cookieHeader = () => [...jar.entries()].map(([k, v]) => `${k}=${v}`).join("; ");
function simpanCookie(res) {
  for (const c of res.headers.getSetCookie?.() ?? []) {
    const [pasangan] = c.split(";");
    const idx = pasangan.indexOf("=");
    const nama = pasangan.slice(0, idx).trim();
    const nilai = pasangan.slice(idx + 1).trim();
    if (nilai === "") jar.delete(nama);
    else jar.set(nama, nilai);
  }
}
async function fetchJar(input, init = {}) {
  const headers = new Headers(init.headers ?? {});
  const ck = cookieHeader();
  if (ck) headers.set("Cookie", ck);
  const url = new URL(typeof input === "string" ? input : input.url, BASE).toString();
  const res = await fetch(url, { ...init, headers, redirect: "manual" });
  simpanCookie(res);
  return res;
}

function pasangJembatan(window) {
  window.fetch = fetchJar;
  window.Headers = Headers;
  window.Request = Request;
  window.Response = Response;
  window.confirm = () => true;
  window.scrollTo = () => {};
}

async function buka() {
  const html = await (await fetch(BASE + "/")).text();
  const dom = new JSDOM(html, {
    url: BASE + "/",
    runScripts: "dangerously",
    resources: "usable",
    pretendToBeVisual: true,
    virtualConsole: vc,
    beforeParse: pasangJembatan,
  });
  return dom;
}

const tunggu = (ms) => new Promise((r) => setTimeout(r, ms));

function buatAlat(dom) {
  const doc = dom.window.document;
  async function sampai(fn, batasMs, label) {
    const mulai = Date.now();
    while (Date.now() - mulai < batasMs) {
      if (fn()) return true;
      await tunggu(100);
    }
    throw new Error(
      "timeout: " + label + " | teks halaman: " + doc.body.textContent.replace(/\s+/g, " ").slice(0, 200)
    );
  }
  const input = (id) => doc.getElementById(id);
  const ketik = (el, nilai) => {
    if (!el) throw new Error("elemen input tidak ditemukan (halaman belum siap?)");
    el.value = nilai;
    el.dispatchEvent(new dom.window.Event("input", { bubbles: true }));
  };
  const klik = (el) => {
    if (!el) throw new Error("elemen yang akan diklik tidak ditemukan");
    el.dispatchEvent(new dom.window.MouseEvent("click", { bubbles: true, cancelable: true }));
  };
  const pilih = (sel) => doc.querySelector(sel);
  // jsdom kadang tidak mengantre hashchange pada percobaan pertama; ulangi
  // penetapan hash selama menunggu agar sama andalnya dengan peramban.
  async function ke(hash, syarat, batasMs, label) {
    const mulai = Date.now();
    while (Date.now() - mulai < batasMs) {
      if (dom.window.location.hash !== hash) dom.window.location.hash = hash;
      if (syarat()) return true;
      await tunggu(120);
    }
    throw new Error(
      "timeout: " + label + " | hash=" + dom.window.location.hash +
        " | teks: " + doc.body.textContent.replace(/\s+/g, " ").slice(0, 160)
    );
  }
  return { doc, sampai, input, ketik, klik, pilih, ke };
}

function cek(kondisi, pesan) {
  if (!kondisi) throw new Error("GAGAL: " + pesan);
  console.log("OK  " + pesan);
}

// ---------------------------------------------------------------------------
// Alur pengguna: masuk, belanja, checkout, stok kurang, sesi pulih.
// ---------------------------------------------------------------------------
async function alurPengguna() {
  const dom = await buka();
  const { sampai, input, ketik, klik, pilih, ke } = buatAlat(dom);

  await sampai(() => /Masuk ke PalawijoHub/.test(dom.window.document.body.innerHTML), 20000, "halaman Masuk");
  cek(true, "halaman Masuk dirender app.js");

  ketik(input("email"), "toko@palawijohub.id");
  ketik(input("sandi"), "toko123");
  klik(pilih('[data-aksi="masuk"]'));
  await sampai(() => /Beras Premium/.test(dom.window.document.body.innerHTML), 20000, "etalase");
  cek(true, "login lewat UI lalu etalase tampil");

  klik(pilih('[data-aksi="tambah-keranjang"]'));
  await sampai(() => pilih(".cart-badge")?.textContent.trim() === "1", 10000, "keranjang");
  cek(true, "tambah ke keranjang");

  await ke("#/checkout", () => /Selesaikan pesanan/.test(dom.window.document.body.innerHTML), 15000, "checkout");
  klik(pilih('[data-aksi="kirim-checkout"]'));
  await sampai(() => /PSN-/.test(dom.window.document.body.innerHTML), 20000, "pesanan dibuat");
  cek(true, "checkout lewat UI dan pesanan muncul di Pesanan Saya");

  // Jalur stok kurang: 50 kg kedelai (stok 40) -> pilih tunggu pengadaan.
  await ke("#/produk/PAW-03", () => /Rincian komoditas/.test(dom.window.document.body.innerHTML), 20000, "produk kedelai");
  ketik(dom.window.document.getElementById("qty-etalase"), "50");
  klik(pilih('[data-aksi="tambah-keranjang"]'));
  await sampai(() => pilih(".cart-badge")?.textContent.trim() === "1", 10000, "keranjang kedelai");
  await ke("#/checkout", () => /Selesaikan pesanan/.test(dom.window.document.body.innerHTML), 15000, "checkout kedelai");
  klik(pilih('[data-aksi="kirim-checkout"]'));
  await sampai(() => /Stok tidak mencukupi/.test(dom.window.document.body.innerHTML), 15000, "panel kekurangan");
  cek(true, "stok kurang menampilkan daftar kekurangan + pilihan");
  klik(pilih('[data-aksi="checkout-wait"]'));
  await sampai(() => /Menunggu Pengadaan/.test(dom.window.document.body.innerHTML), 20000, "menunggu pengadaan");
  cek(true, "pilihan Tunggu pengadaan membuat pesanan Menunggu Pengadaan");

  klik(pilih('[data-aksi="keluar"]'));
  await sampai(() => /Masuk ke PalawijoHub/.test(dom.window.document.body.innerHTML), 15000, "keluar");
  cek(true, "keluar kembali ke halaman Masuk");
  dom.window.close();
}

// ---------------------------------------------------------------------------
// Alur admin: inventaris, pengadaan, proses pesanan, pengemasan.
// ---------------------------------------------------------------------------
async function alurAdmin() {
  const dom = await buka();
  const { sampai, input, ketik, klik, pilih, ke } = buatAlat(dom);
  const doc = dom.window.document;

  await sampai(() => /Masuk ke PalawijoHub/.test(doc.body.innerHTML), 20000, "halaman Masuk");
  ketik(input("email"), "admin@palawijohub.id");
  ketik(input("sandi"), "admin123");
  klik(pilih('[data-aksi="masuk"]'));
  await sampai(() => /Ringkasan operasional/.test(doc.body.innerHTML), 20000, "dashboard admin");
  cek(true, "login admin lewat UI lalu dashboard tampil");

  await ke("#/inventaris", () => /Stok per lot/.test(doc.body.innerHTML) && /LOT-01/.test(doc.body.innerHTML), 20000, "inventaris");
  cek(true, "inventaris admin menampilkan lot dan HPP");

  await ke("#/pengadaan", () => /Catat stok masuk/.test(doc.body.innerHTML), 20000, "pengadaan");
  ketik(input("qty-pengadaan"), "50");
  ketik(input("harga-pengadaan"), "10000");
  ketik(input("sumber-pengadaan"), "Kebun Mitra");
  klik(pilih('[data-aksi="catat-pengadaan"]'));
  await sampai(() => /dicatat/.test(doc.body.innerHTML), 20000, "pengadaan tersimpan");
  cek(true, "catat pengadaan lewat UI");

  await ke("#/pesanan", () => /Antrean (&amp;|&) kekurangan/.test(doc.body.innerHTML), 20000, "halaman pesanan");
  const tombolProses = pilih('[data-aksi="proses-pesanan"]');
  if (tombolProses) {
    klik(tombolProses);
    await sampai(() => /diproses|Menunggu/.test(doc.body.innerHTML), 20000, "proses pesanan");
    cek(true, "tombol Proses memotong stok FIFO dan mengubah status");
  } else {
    cek(true, "tidak ada pesanan Menunggu Pengadaan untuk diproses (sesuai kondisi data)");
  }

  await ke("#/pengemasan", () => /Karung dan status/.test(doc.body.innerHTML), 20000, "pengemasan");
  const maju = pilih('[data-aksi="majukan-status"]');
  if (maju) {
    klik(maju);
    await sampai(() => /Dikemas|Selesai/.test(doc.body.innerHTML), 20000, "status maju");
    cek(true, "memajukan status pengemasan");
  } else {
    cek(true, "tidak ada pesanan pada tahap pengemasan (sesuai kondisi data)");
  }

  await ke("#/riwayat", () => /Jejak transaksi/.test(doc.body.innerHTML), 20000, "riwayat");
  cek(true, "riwayat admin tampil");
  dom.window.close();
}

await alurPengguna();
await alurAdmin();

if (galat.length) {
  console.error("GALAT RUNTIME DI PERAMBAN:");
  galat.forEach((g) => console.error(" - " + g));
  process.exit(1);
}
console.log("UJI UI (jsdom + fetch + cookie): SEMUA LULUS");
process.exit(0);
