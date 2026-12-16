package palawijohub.backend

import java.sql.{Connection, DriverManager, ResultSet, Types}
import java.time.{LocalDate, ZoneId}
import palawijohub.domain.*

/** Skema SQLite, pemuatan snapshot, akun/sesi, dan operasi tulis tingkat
  * baris. Nilai dari pengguna selalu dikirim lewat prepared statement dan
  * tidak pernah dirangkai menjadi SQL; kueri pembacaan tanpa argumen memakai
  * Statement biasa.
  */
object Database:

  Class.forName("org.sqlite.JDBC")

  private val zona = ZoneId.of("Asia/Jakarta")

  def hariIni: String = LocalDate.now(zona).toString

  def koneksi(url: String): Connection =
    val conn = DriverManager.getConnection(url)
    val stmt = conn.createStatement()
    try
      stmt.execute("PRAGMA foreign_keys = ON")
      stmt.execute("PRAGMA busy_timeout = 5000")
    finally stmt.close()
    conn

  def inisialisasi(conn: Connection): Unit =
    val ddl = """
      CREATE TABLE IF NOT EXISTS users (
        id INTEGER PRIMARY KEY AUTOINCREMENT,
        email TEXT NOT NULL UNIQUE,
        nama TEXT NOT NULL,
        peran TEXT NOT NULL,
        sandi_hash TEXT NOT NULL,
        dibuat TEXT NOT NULL
      );
      CREATE TABLE IF NOT EXISTS sessions (
        token_hash TEXT PRIMARY KEY,
        user_id INTEGER NOT NULL REFERENCES users(id) ON DELETE CASCADE,
        dibuat TEXT NOT NULL
      );
      CREATE TABLE IF NOT EXISTS commodities (
        id TEXT PRIMARY KEY,
        nama TEXT NOT NULL,
        kategori TEXT NOT NULL,
        harga_jual_per_kg REAL NOT NULL,
        stok_minimum_kg REAL NOT NULL
      );
      CREATE TABLE IF NOT EXISTS procurements (
        id TEXT PRIMARY KEY,
        komoditas_id TEXT NOT NULL REFERENCES commodities(id),
        qty_kg REAL NOT NULL,
        harga_beli_per_kg REAL NOT NULL,
        tanggal TEXT NOT NULL,
        sumber TEXT NOT NULL
      );
      CREATE TABLE IF NOT EXISTS lots (
        id TEXT PRIMARY KEY,
        komoditas_id TEXT NOT NULL REFERENCES commodities(id),
        qty_masuk_kg REAL NOT NULL,
        sisa_kg REAL NOT NULL,
        hpp_per_kg REAL NOT NULL,
        tanggal_masuk TEXT NOT NULL,
        pengadaan_id TEXT REFERENCES procurements(id)
      );
      CREATE TABLE IF NOT EXISTS orders (
        id TEXT PRIMARY KEY,
        tanggal TEXT NOT NULL,
        user_id INTEGER NOT NULL REFERENCES users(id),
        pelanggan TEXT NOT NULL,
        status TEXT NOT NULL,
        subtotal REAL NOT NULL,
        diskon REAL NOT NULL,
        biaya_kemasan REAL NOT NULL,
        laba REAL NOT NULL
      );
      CREATE TABLE IF NOT EXISTS order_items (
        order_id TEXT NOT NULL REFERENCES orders(id) ON DELETE CASCADE,
        komoditas_id TEXT NOT NULL REFERENCES commodities(id),
        qty_kg REAL NOT NULL,
        harga_per_kg REAL NOT NULL,
        hpp_per_kg REAL NOT NULL,
        PRIMARY KEY (order_id, komoditas_id)
      );
      CREATE TABLE IF NOT EXISTS order_packaging (
        order_id TEXT NOT NULL REFERENCES orders(id) ON DELETE CASCADE,
        komoditas_id TEXT NOT NULL,
        jumlah_karung INTEGER NOT NULL,
        sisa_kg REAL NOT NULL,
        PRIMARY KEY (order_id, komoditas_id)
      );
      CREATE TABLE IF NOT EXISTS lot_allocations (
        order_id TEXT NOT NULL REFERENCES orders(id) ON DELETE CASCADE,
        komoditas_id TEXT NOT NULL,
        lot_id TEXT NOT NULL REFERENCES lots(id),
        qty_kg REAL NOT NULL,
        hpp_per_kg REAL NOT NULL,
        PRIMARY KEY (order_id, komoditas_id, lot_id)
      );
      CREATE TABLE IF NOT EXISTS stock_movements (
        id INTEGER PRIMARY KEY AUTOINCREMENT,
        tanggal TEXT NOT NULL,
        jenis TEXT NOT NULL,
        komoditas_id TEXT NOT NULL REFERENCES commodities(id),
        lot_id TEXT NOT NULL REFERENCES lots(id),
        qty_kg REAL NOT NULL,
        referensi TEXT NOT NULL
      );
      CREATE TABLE IF NOT EXISTS settings (
        kunci TEXT PRIMARY KEY,
        nilai TEXT NOT NULL
      );
      CREATE INDEX IF NOT EXISTS idx_lots_komoditas ON lots(komoditas_id);
      CREATE INDEX IF NOT EXISTS idx_movements_komoditas ON stock_movements(komoditas_id);
      CREATE INDEX IF NOT EXISTS idx_orders_tanggal ON orders(tanggal);
      CREATE INDEX IF NOT EXISTS idx_orders_user ON orders(user_id);
      CREATE INDEX IF NOT EXISTS idx_sessions_user ON sessions(user_id);
      CREATE INDEX IF NOT EXISTS idx_alloc_order ON lot_allocations(order_id);
      CREATE INDEX IF NOT EXISTS idx_procurements_tanggal ON procurements(tanggal);
    """
    val stmt = conn.createStatement()
    try
      ddl.split(";").map(_.trim).filter(_.nonEmpty).foreach(stmt.execute)
    finally stmt.close()

  def kosong(conn: Connection): Boolean =
    val rs = conn.createStatement().executeQuery("SELECT COUNT(*) FROM commodities")
    try rs.next() && rs.getInt(1) == 0
    finally rs.close()

  /** Akun demo dibuat sekali; reset data bisnis tidak menyentuhnya. */
  def penggunaKosong(conn: Connection): Boolean =
    val rs = conn.createStatement().executeQuery("SELECT COUNT(*) FROM users")
    try rs.next() && rs.getInt(1) == 0
    finally rs.close()

  def seedAkun(conn: Connection): Unit =
    if penggunaKosong(conn) then
      val ps = conn.prepareStatement(
        "INSERT INTO users(email, nama, peran, sandi_hash, dibuat) VALUES (?, ?, ?, ?, ?)"
      )
      try
        val akun = List(
          ("admin@palawijohub.id", "Admin PalawijoHub", Peran.Admin.toString, "admin123"),
          ("toko@palawijohub.id", "Toko Maju Jaya", Peran.Pengguna.toString, "toko123")
        )
        akun.foreach { case (email, nama, peran, sandi) =>
          ps.setString(1, email)
          ps.setString(2, nama)
          ps.setString(3, peran)
          ps.setString(4, Auth.hashSandi(sandi))
          ps.setString(5, hariIni)
          ps.addBatch()
        }
        ps.executeBatch()
      finally ps.close()

  /** Mengisi data simulasi awal. Dipakai saat database pertama kali dibuat
    * dan saat admin meminta reset; akun dan sesi tidak disentuh.
    */
  def seedDataAwal(conn: Connection): Unit =
    val hapus = List(
      "DELETE FROM stock_movements",
      "DELETE FROM lot_allocations",
      "DELETE FROM order_packaging",
      "DELETE FROM order_items",
      "DELETE FROM orders",
      "DELETE FROM lots",
      "DELETE FROM procurements",
      "DELETE FROM commodities",
      "DELETE FROM settings",
      "DELETE FROM sqlite_sequence WHERE name = 'stock_movements'"
    )
    val stmt = conn.createStatement()
    try hapus.foreach(stmt.execute)
    finally stmt.close()

    val psK = conn.prepareStatement(
      "INSERT INTO commodities(id, nama, kategori, harga_jual_per_kg, stok_minimum_kg) VALUES (?, ?, ?, ?, ?)"
    )
    try
      DataAwal.komoditas.foreach { item =>
        psK.setString(1, item.id)
        psK.setString(2, item.nama)
        psK.setString(3, item.kategori)
        psK.setDouble(4, item.hargaJualPerKg)
        psK.setDouble(5, item.stokMinimumKg)
        psK.addBatch()
      }
      psK.executeBatch()
    finally psK.close()

    val psL = conn.prepareStatement(
      "INSERT INTO lots(id, komoditas_id, qty_masuk_kg, sisa_kg, hpp_per_kg, tanggal_masuk, pengadaan_id) VALUES (?, ?, ?, ?, ?, ?, ?)"
    )
    try
      DataAwal.lots.foreach { lot =>
        psL.setString(1, lot.id)
        psL.setString(2, lot.komoditasId)
        psL.setDouble(3, lot.qtyMasukKg)
        psL.setDouble(4, lot.sisaKg)
        psL.setDouble(5, lot.hppPerKg)
        psL.setString(6, lot.tanggalMasuk)
        lot.pengadaanId match
          case Some(id) => psL.setString(7, id)
          case None     => psL.setNull(7, Types.VARCHAR)
        psL.addBatch()
      }
      psL.executeBatch()
    finally psL.close()

    val psM = conn.prepareStatement(
      "INSERT INTO stock_movements(tanggal, jenis, komoditas_id, lot_id, qty_kg, referensi) VALUES (?, ?, ?, ?, ?, ?)"
    )
    try
      DataAwal.mutasi.foreach { mutasi =>
        psM.setString(1, mutasi.tanggal)
        psM.setString(2, mutasi.jenis.toString)
        psM.setString(3, mutasi.komoditasId)
        psM.setString(4, mutasi.lotId)
        psM.setDouble(5, mutasi.qtyKg)
        psM.setString(6, mutasi.referensi)
        psM.addBatch()
      }
      psM.executeBatch()
    finally psM.close()

    simpanPengaturan(conn, DataAwal.state.pengaturan)

  // ---------------------------------------------------------------------------
  // Pemuatan
  // ---------------------------------------------------------------------------

  def muatState(conn: Connection): AppState =
    AppState(
      muatKomoditas(conn),
      muatLots(conn),
      muatPengadaan(conn),
      muatPesanan(conn),
      muatMutasi(conn),
      muatPengaturan(conn)
    )

  private def muatKomoditas(conn: Connection): List[Komoditas] =
    val rs = conn
      .createStatement()
      .executeQuery("SELECT id, nama, kategori, harga_jual_per_kg, stok_minimum_kg FROM commodities ORDER BY id")
    val hasil = List.newBuilder[Komoditas]
    try
      while rs.next() do
        hasil += Komoditas(
          rs.getString("id"),
          rs.getString("nama"),
          rs.getString("kategori"),
          rs.getDouble("harga_jual_per_kg"),
          rs.getDouble("stok_minimum_kg")
        )
    finally rs.close()
    hasil.result()

  private def muatLots(conn: Connection): List[Lot] =
    val rs = conn
      .createStatement()
      .executeQuery(
        "SELECT id, komoditas_id, qty_masuk_kg, sisa_kg, hpp_per_kg, tanggal_masuk, pengadaan_id " +
          "FROM lots ORDER BY tanggal_masuk, id"
      )
    val hasil = List.newBuilder[Lot]
    try
      while rs.next() do
        hasil += Lot(
          rs.getString("id"),
          rs.getString("komoditas_id"),
          rs.getDouble("qty_masuk_kg"),
          rs.getDouble("sisa_kg"),
          rs.getDouble("hpp_per_kg"),
          rs.getString("tanggal_masuk"),
          Option(rs.getString("pengadaan_id"))
        )
    finally rs.close()
    hasil.result()

  private def muatPengadaan(conn: Connection): List[Pengadaan] =
    val rs = conn
      .createStatement()
      .executeQuery(
        "SELECT id, komoditas_id, qty_kg, harga_beli_per_kg, tanggal, sumber FROM procurements ORDER BY tanggal, id"
      )
    val hasil = List.newBuilder[Pengadaan]
    try
      while rs.next() do
        hasil += Pengadaan(
          rs.getString("id"),
          rs.getString("komoditas_id"),
          rs.getDouble("qty_kg"),
          rs.getDouble("harga_beli_per_kg"),
          rs.getString("tanggal"),
          rs.getString("sumber")
        )
    finally rs.close()
    hasil.result()

  private final case class BarisItem(orderId: String, komoditasId: String, qtyKg: Double, hargaPerKg: Double, hppPerKg: Double)
  private final case class BarisKemasan(orderId: String, komoditasId: String, jumlahKarung: Int, sisaKg: Double)

  private def muatPesanan(conn: Connection): List[Pesanan] =
    val itemRs = conn
      .createStatement()
      .executeQuery(
        "SELECT order_id, komoditas_id, qty_kg, harga_per_kg, hpp_per_kg FROM order_items ORDER BY order_id, komoditas_id"
      )
    val itemBuilder = List.newBuilder[BarisItem]
    try
      while itemRs.next() do
        itemBuilder += BarisItem(
          itemRs.getString("order_id"),
          itemRs.getString("komoditas_id"),
          itemRs.getDouble("qty_kg"),
          itemRs.getDouble("harga_per_kg"),
          itemRs.getDouble("hpp_per_kg")
        )
    finally itemRs.close()

    val kemasanRs = conn
      .createStatement()
      .executeQuery(
        "SELECT order_id, komoditas_id, jumlah_karung, sisa_kg FROM order_packaging ORDER BY order_id, komoditas_id"
      )
    val kemasanBuilder = List.newBuilder[BarisKemasan]
    try
      while kemasanRs.next() do
        kemasanBuilder += BarisKemasan(
          kemasanRs.getString("order_id"),
          kemasanRs.getString("komoditas_id"),
          kemasanRs.getInt("jumlah_karung"),
          kemasanRs.getDouble("sisa_kg")
        )
    finally kemasanRs.close()

    val items = itemBuilder.result().groupBy(_.orderId)
    val kemasan = kemasanBuilder.result().groupBy(_.orderId)

    val rs = conn
      .createStatement()
      .executeQuery(
        "SELECT id, tanggal, user_id, pelanggan, status, subtotal, diskon, biaya_kemasan, laba FROM orders ORDER BY tanggal, id"
      )
    val hasil = List.newBuilder[Pesanan]
    try
      while rs.next() do
        val id = rs.getString("id")
        hasil += Pesanan(
          id = id,
          tanggal = rs.getString("tanggal"),
          userId = rs.getLong("user_id"),
          pelanggan = rs.getString("pelanggan"),
          items = items.getOrElse(id, Nil).map(b => ItemPesanan(b.komoditasId, b.qtyKg, b.hargaPerKg, b.hppPerKg)),
          kemasan = kemasan.getOrElse(id, Nil).map(b => Kemasan(b.komoditasId, b.jumlahKarung, b.sisaKg)),
          status = StatusPesanan.values
            .find(_.toString == rs.getString("status"))
            .getOrElse(StatusPesanan.MenungguPengadaan),
          subtotal = rs.getDouble("subtotal"),
          diskon = rs.getDouble("diskon"),
          biayaKemasan = rs.getDouble("biaya_kemasan"),
          laba = rs.getDouble("laba")
        )
    finally rs.close()
    hasil.result()

  private def muatMutasi(conn: Connection): List[MutasiStok] =
    val rs = conn
      .createStatement()
      .executeQuery(
        "SELECT id, tanggal, jenis, komoditas_id, lot_id, qty_kg, referensi FROM stock_movements ORDER BY id"
      )
    val hasil = List.newBuilder[MutasiStok]
    try
      while rs.next() do
        hasil += MutasiStok(
          rs.getLong("id"),
          rs.getString("tanggal"),
          JenisMutasi.values.find(_.toString == rs.getString("jenis")).getOrElse(JenisMutasi.Masuk),
          rs.getString("komoditas_id"),
          rs.getString("lot_id"),
          rs.getDouble("qty_kg"),
          rs.getString("referensi")
        )
    finally rs.close()
    hasil.result()

  private def muatPengaturan(conn: Connection): Pengaturan =
    val nilai = scala.collection.mutable.Map.empty[String, String]
    val rs = conn.createStatement().executeQuery("SELECT kunci, nilai FROM settings")
    try
      while rs.next() do nilai(rs.getString("kunci")) = rs.getString("nilai")
    finally rs.close()
    Pengaturan(
      kapasitasKarung = nilai.get("kapasitasKarung").flatMap(_.toDoubleOption).getOrElse(50.0),
      biayaKarung = nilai.get("biayaKarung").flatMap(_.toDoubleOption).getOrElse(2500.0)
    )

  // ---------------------------------------------------------------------------
  // Akun dan sesi
  // ---------------------------------------------------------------------------

  private def penggunaDariRs(rs: ResultSet): Pengguna =
    Pengguna(
      rs.getLong("id"),
      rs.getString("email"),
      rs.getString("nama"),
      Peran.values.find(_.toString == rs.getString("peran")).getOrElse(Peran.Pengguna)
    )

  def penggunaDariEmail(conn: Connection, email: String): Option[(Pengguna, String)] =
    val ps = conn.prepareStatement(
      "SELECT id, email, nama, peran, sandi_hash FROM users WHERE email = ?"
    )
    try
      ps.setString(1, email.trim.toLowerCase)
      val rs = ps.executeQuery()
      try
        if rs.next() then Some((penggunaDariRs(rs), rs.getString("sandi_hash"))) else None
      finally rs.close()
    finally ps.close()

  def penggunaDariId(conn: Connection, id: Long): Option[Pengguna] =
    val ps = conn.prepareStatement("SELECT id, email, nama, peran FROM users WHERE id = ?")
    try
      ps.setLong(1, id)
      val rs = ps.executeQuery()
      try
        if rs.next() then Some(penggunaDariRs(rs)) else None
      finally rs.close()
    finally ps.close()

  def penggunaSemua(conn: Connection): List[Pengguna] =
    val rs = conn.createStatement().executeQuery("SELECT id, email, nama, peran FROM users ORDER BY id")
    val hasil = List.newBuilder[Pengguna]
    try
      while rs.next() do hasil += penggunaDariRs(rs)
    finally rs.close()
    hasil.result()

  def penggunaTambah(conn: Connection, email: String, nama: String, peran: Peran, sandiHash: String): Pengguna =
    val ps = conn.prepareStatement(
      "INSERT INTO users(email, nama, peran, sandi_hash, dibuat) VALUES (?, ?, ?, ?, ?)"
    )
    try
      ps.setString(1, email)
      ps.setString(2, nama)
      ps.setString(3, peran.toString)
      ps.setString(4, sandiHash)
      ps.setString(5, hariIni)
      ps.executeUpdate()
    finally ps.close()
    penggunaDariEmail(conn, email).map(_._1).getOrElse(
      throw new IllegalStateException("Akun tidak dapat dibaca setelah dibuat.")
    )

  def buatSesi(conn: Connection, userId: Long, tokenHash: String): Unit =
    val ps = conn.prepareStatement("INSERT INTO sessions(token_hash, user_id, dibuat) VALUES (?, ?, ?)")
    try
      ps.setString(1, tokenHash)
      ps.setLong(2, userId)
      ps.setString(3, hariIni)
      ps.executeUpdate()
    finally ps.close()

  def hapusSesi(conn: Connection, tokenHash: String): Unit =
    val ps = conn.prepareStatement("DELETE FROM sessions WHERE token_hash = ?")
    try
      ps.setString(1, tokenHash)
      ps.executeUpdate()
    finally ps.close()

  def penggunaDariTokenHash(conn: Connection, tokenHash: String): Option[Pengguna] =
    val ps = conn.prepareStatement(
      "SELECT u.id, u.email, u.nama, u.peran FROM sessions s JOIN users u ON u.id = s.user_id " +
        "WHERE s.token_hash = ? AND s.dibuat >= date('now', '-7 day')"
    )
    try
      ps.setString(1, tokenHash)
      val rs = ps.executeQuery()
      try
        if rs.next() then Some(penggunaDariRs(rs)) else None
      finally rs.close()
    finally ps.close()

  // ---------------------------------------------------------------------------
  // Operasi tulis
  // ---------------------------------------------------------------------------

  def simpanPengadaan(conn: Connection, pengadaan: Pengadaan): Unit =
    val ps = conn.prepareStatement(
      "INSERT INTO procurements(id, komoditas_id, qty_kg, harga_beli_per_kg, tanggal, sumber) VALUES (?, ?, ?, ?, ?, ?)"
    )
    try
      ps.setString(1, pengadaan.id)
      ps.setString(2, pengadaan.komoditasId)
      ps.setDouble(3, pengadaan.qtyKg)
      ps.setDouble(4, pengadaan.hargaBeliPerKg)
      ps.setString(5, pengadaan.tanggal)
      ps.setString(6, pengadaan.sumber)
      ps.executeUpdate()
    finally ps.close()

  def simpanLot(conn: Connection, lot: Lot): Unit =
    val ps = conn.prepareStatement(
      "INSERT INTO lots(id, komoditas_id, qty_masuk_kg, sisa_kg, hpp_per_kg, tanggal_masuk, pengadaan_id) VALUES (?, ?, ?, ?, ?, ?, ?)"
    )
    try
      ps.setString(1, lot.id)
      ps.setString(2, lot.komoditasId)
      ps.setDouble(3, lot.qtyMasukKg)
      ps.setDouble(4, lot.sisaKg)
      ps.setDouble(5, lot.hppPerKg)
      ps.setString(6, lot.tanggalMasuk)
      lot.pengadaanId match
        case Some(id) => ps.setString(7, id)
        case None     => ps.setNull(7, Types.VARCHAR)
      ps.executeUpdate()
    finally ps.close()

  def perbaruiSisaLot(conn: Connection, lots: List[Lot]): Unit =
    val ps = conn.prepareStatement("UPDATE lots SET sisa_kg = ? WHERE id = ?")
    try
      lots.foreach { lot =>
        ps.setDouble(1, lot.sisaKg)
        ps.setString(2, lot.id)
        ps.addBatch()
      }
      ps.executeBatch()
    finally ps.close()

  def simpanMutasi(conn: Connection, mutasi: MutasiStok): Unit =
    val ps = conn.prepareStatement(
      "INSERT INTO stock_movements(tanggal, jenis, komoditas_id, lot_id, qty_kg, referensi) VALUES (?, ?, ?, ?, ?, ?)"
    )
    try
      ps.setString(1, mutasi.tanggal)
      ps.setString(2, mutasi.jenis.toString)
      ps.setString(3, mutasi.komoditasId)
      ps.setString(4, mutasi.lotId)
      ps.setDouble(5, mutasi.qtyKg)
      ps.setString(6, mutasi.referensi)
      ps.executeUpdate()
    finally ps.close()

  def simpanPesanan(conn: Connection, pesanan: Pesanan): Unit =
    val ps = conn.prepareStatement(
      "INSERT INTO orders(id, tanggal, user_id, pelanggan, status, subtotal, diskon, biaya_kemasan, laba) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?)"
    )
    try
      ps.setString(1, pesanan.id)
      ps.setString(2, pesanan.tanggal)
      ps.setLong(3, pesanan.userId)
      ps.setString(4, pesanan.pelanggan)
      ps.setString(5, pesanan.status.toString)
      ps.setDouble(6, pesanan.subtotal)
      ps.setDouble(7, pesanan.diskon)
      ps.setDouble(8, pesanan.biayaKemasan)
      ps.setDouble(9, pesanan.laba)
      ps.executeUpdate()
    finally ps.close()

    val psItem = conn.prepareStatement(
      "INSERT INTO order_items(order_id, komoditas_id, qty_kg, harga_per_kg, hpp_per_kg) VALUES (?, ?, ?, ?, ?)"
    )
    try
      pesanan.items.foreach { item =>
        psItem.setString(1, pesanan.id)
        psItem.setString(2, item.komoditasId)
        psItem.setDouble(3, item.qtyKg)
        psItem.setDouble(4, item.hargaPerKg)
        psItem.setDouble(5, item.hppPerKg)
        psItem.addBatch()
      }
      psItem.executeBatch()
    finally psItem.close()

    val psKemasan = conn.prepareStatement(
      "INSERT INTO order_packaging(order_id, komoditas_id, jumlah_karung, sisa_kg) VALUES (?, ?, ?, ?)"
    )
    try
      pesanan.kemasan.foreach { kemasan =>
        psKemasan.setString(1, pesanan.id)
        psKemasan.setString(2, kemasan.komoditasId)
        psKemasan.setInt(3, kemasan.jumlahKarung)
        psKemasan.setDouble(4, kemasan.sisaKg)
        psKemasan.addBatch()
      }
      psKemasan.executeBatch()
    finally psKemasan.close()

  /** Jejak lot yang benar-benar terpakai per item pesanan. */
  def simpanAlokasi(conn: Connection, pesananId: String, baris: List[(String, Alokasi)]): Unit =
    val ps = conn.prepareStatement(
      "INSERT INTO lot_allocations(order_id, komoditas_id, lot_id, qty_kg, hpp_per_kg) VALUES (?, ?, ?, ?, ?)"
    )
    try
      baris.foreach { case (komoditasId, alokasi) =>
        ps.setString(1, pesananId)
        ps.setString(2, komoditasId)
        ps.setString(3, alokasi.lotId)
        ps.setDouble(4, alokasi.qtyKg)
        ps.setDouble(5, alokasi.hppPerKg)
        ps.addBatch()
      }
      ps.executeBatch()
    finally ps.close()

  /** Menyimpan hasil proses pesanan Menunggu Pengadaan: laba dan HPP per
    * item yang baru diketahui setelah lot terpakai.
    */
  def perbaruiHasilProses(conn: Connection, pesanan: Pesanan): Unit =
    val ps = conn.prepareStatement("UPDATE orders SET laba = ? WHERE id = ?")
    try
      ps.setDouble(1, pesanan.laba)
      ps.setString(2, pesanan.id)
      ps.executeUpdate()
    finally ps.close()
    val pi = conn.prepareStatement(
      "UPDATE order_items SET hpp_per_kg = ? WHERE order_id = ? AND komoditas_id = ?"
    )
    try
      pesanan.items.foreach { item =>
        pi.setDouble(1, item.hppPerKg)
        pi.setString(2, pesanan.id)
        pi.setString(3, item.komoditasId)
        pi.addBatch()
      }
      pi.executeBatch()
    finally pi.close()

  def perbaruiStatus(conn: Connection, pesananId: String, status: StatusPesanan): Unit =
    val ps = conn.prepareStatement("UPDATE orders SET status = ? WHERE id = ?")
    try
      ps.setString(1, status.toString)
      ps.setString(2, pesananId)
      ps.executeUpdate()
    finally ps.close()

  def simpanPengaturan(conn: Connection, pengaturan: Pengaturan): Unit =
    val ps = conn.prepareStatement(
      "INSERT INTO settings(kunci, nilai) VALUES (?, ?) ON CONFLICT(kunci) DO UPDATE SET nilai = excluded.nilai"
    )
    try
      ps.setString(1, "kapasitasKarung")
      ps.setString(2, pengaturan.kapasitasKarung.toString)
      ps.addBatch()
      ps.setString(1, "biayaKarung")
      ps.setString(2, pengaturan.biayaKarung.toString)
      ps.addBatch()
      ps.executeBatch()
    finally ps.close()

  def simpanKomoditas(conn: Connection, komoditasId: String, hargaJualPerKg: Double, stokMinimumKg: Double): Unit =
    val ps = conn.prepareStatement(
      "UPDATE commodities SET harga_jual_per_kg = ?, stok_minimum_kg = ? WHERE id = ?"
    )
    try
      ps.setDouble(1, hargaJualPerKg)
      ps.setDouble(2, stokMinimumKg)
      ps.setString(3, komoditasId)
      ps.executeUpdate()
    finally ps.close()
