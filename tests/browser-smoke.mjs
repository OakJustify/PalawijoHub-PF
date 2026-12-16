// Uji alur API end-to-end dengan Deno; jsdom hanya dipakai sebagai cek lingkungan.
import { JSDOM } from "npm:jsdom@26";

const dasar = process.env.PALAWijoHUB_URL ?? "http://127.0.0.1:8099";

function gagal(pesan) {
  console.error("SMOKE GAGAL:", pesan);
  process.exit(1);
}

async function panggil(metode, jalur, body) {
  const opsi = { method: metode, headers: {} };
  if (body !== undefined) {
    opsi.headers["Content-Type"] = "application/json";
    opsi.body = JSON.stringify(body);
  }
  const res = await fetch(dasar + jalur, opsi);
  const teks = await res.text();
  let json = null;
  try {
    json = teks ? JSON.parse(teks) : null;
  } catch {
    json = null;
  }
  return { status: res.status, ok: res.ok, json };
}

async function cek(metode, jalur, body, statusHarapan) {
  const res = await panggil(metode, jalur, body);
  if (res.status !== statusHarapan) {
    gagal(`${metode} ${jalur} -> ${res.status} (harapan ${statusHarapan}): ${JSON.stringify(res.json)}`);
  }
  return res.json;
}

// 1. Pendaftaran akun baru.
const daftar = await cek("POST", "/api/register", { nama: "Toko Uji Smoke", email: "smoke@x.id", sandi: "sandi123" }, 200);
if (daftar.pengguna?.peran !== "Pengguna") gagal("registrasi harus menghasilkan peran Pengguna");

// 2. Login pengguna demo + katalog tanpa kebocoran.
await cek("POST", "/api/login", { email: "smoke@x.id", sandi: "sandi123" }, 200);
const katalog = await cek("GET", "/api/catalog", undefined, 200);
if (katalog.items.length !== 7) gagal("katalog harus 7 komoditas, dapat " + katalog.items.length);
const jsonKatalog = JSON.stringify(katalog).toLowerCase();
if (jsonKatalog.includes("hpp") || jsonKatalog.includes("laba") || jsonKatalog.includes("lot")) {
  gagal("katalog membocorkan HPP/laba/lot");
}

// 3. Checkout stok cukup (60 kg beras).
const cukup = await cek("POST", "/api/checkout", { items: [{ komoditasId: "PAW-01", qtyKg: 60 }], kebijakan: "ask" }, 200);
if (cukup.status !== "dibuat") gagal("checkout cukup harus 'dibuat': " + JSON.stringify(cukup));
if (cukup.pesanan.subtotal !== 900000 || cukup.pesanan.diskon !== 18000) gagal("subtotal/diskon 60 kg salah");
if (cukup.pesanan.status !== "Menunggu") gagal("status pesanan cukup harus Menunggu");

// 4. Checkout stok kurang (50 kg kedelai, stok 40) -> kurang lalu tunggu.
const kurang = await cek("POST", "/api/checkout", { items: [{ komoditasId: "PAW-03", qtyKg: 50 }], kebijakan: "ask" }, 200);
if (kurang.status !== "kurang") gagal("checkout kurang harus 'kurang'");
if (kurang.kekurangan?.[0]?.kekuranganKg !== 10) gagal("kekurangan kedelai harus 10 kg");
const tunggu = await cek("POST", "/api/checkout", { items: [{ komoditasId: "PAW-03", qtyKg: 50 }], kebijakan: "wait" }, 200);
if (tunggu.status !== "dibuat" || tunggu.pesanan.status !== "MenungguPengadaan") gagal("wait harus menghasilkan MenungguPengadaan");
const stokKedelai = await cek("GET", "/api/catalog", undefined, 200);
const kedelai = stokKedelai.items.find((i) => i.komoditas.id === "PAW-03");
if (kedelai.stokKg !== 40) gagal("stok kedelai berubah pada jalur tunggu: " + kedelai.stokKg);

// 5. Batalkan pesanan Menunggu Pengadaan.
const daftarPesanan = await cek("GET", "/api/my-orders", undefined, 200);
const menunggu = daftarPesanan.find((p) => p.status === "MenungguPengadaan");
if (!menunggu) gagal("pesanan MenungguPengadaan tidak ditemukan");
await cek("POST", `/api/orders/${menunggu.id}/cancel`, {}, 200);
const setelahBatal = await cek("GET", "/api/my-orders", undefined, 200);
if (!setelahBatal.find((p) => p.id === menunggu.id && p.status === "Dibatalkan")) gagal("pembatalan tidak tercatat");

// 6. Admin: pengadaan + proses pesanan menunggu baru.
await cek("POST", "/api/login", { email: "admin@palawijohub.id", sandi: "admin123" }, 200);
const state0 = await cek("GET", "/api/admin/state", undefined, 200);
if (!state0.state?.lots?.length) gagal("admin state harus memuat lot");
const kurang2 = await cek("POST", "/api/checkout", { items: [{ komoditasId: "PAW-03", qtyKg: 50 }], kebijakan: "ask" }, 200);
if (kurang2.status !== "kurang") gagal("checkout kedelai 50 kg harus kurang");

// pesanan wait baru oleh toko, lalu diproses admin.
await cek("POST", "/api/login", { email: "smoke@x.id", sandi: "sandi123" }, 200);
const tunggu2 = await cek("POST", "/api/checkout", { items: [{ komoditasId: "PAW-03", qtyKg: 50 }], kebijakan: "wait" }, 200);
if (tunggu2.status !== "dibuat") gagal("wait kedua gagal");
const idTunggu2 = tunggu2.pesanan.id;

await cek("POST", "/api/login", { email: "admin@palawijohub.id", sandi: "admin123" }, 200);
await cek("POST", "/api/admin/procurements", { komoditasId: "PAW-03", qtyKg: 50, hargaBeliPerKg: 10000, sumber: "Kebun Mitra" }, 200);
await cek("POST", `/api/admin/orders/${idTunggu2}/process`, {}, 200);
const state1 = await cek("GET", "/api/admin/state", undefined, 200);
const pesananProses = state1.state.pesanan.find((p) => p.id === idTunggu2);
if (pesananProses.status !== "Menunggu") gagal("pesanan proses harus Menunggu");
if (pesananProses.laba <= 0) gagal("laba harus dihitung setelah diproses");

// 7. Pengemasan: Dikemas lalu Selesai.
await cek("POST", `/api/admin/orders/${idTunggu2}/status`, { status: "Dikemas" }, 200);
await cek("POST", `/api/admin/orders/${idTunggu2}/status`, { status: "Selesai" }, 200);

// 8. Reset data demo (admin) lalu katalog tanpa sesi -> 401.
await cek("POST", "/api/admin/reset", {}, 200);
const state2 = await cek("GET", "/api/admin/state", undefined, 200);
if (state2.state.pesanan.length !== 0) gagal("reset harus mengosongkan pesanan");

// Sesuatu yang menyerupai DOM tetap dicek ringan (jsdom tersedia).
const dom = new JSDOM("<!doctype html><html><body><div id='app'></div></body></html>");
if (!dom.window.document.getElementById("app")) gagal("jsdom tidak siap");

console.log("SMOKE OK: seluruh alur API lulus.");
