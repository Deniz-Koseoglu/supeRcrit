## Ekstraksiyon Veritabanı

Ekstraksiyon Veritabanı, ekstraksiyon denemelerinizi (SFE, SWE veya diğer prosesler) tek bir yerde kaydeder: neyin, hangi koşullarda ve hangi sonuçla ekstrakte edildiğini. Hammadde lotundan ekstrakta kadar izlenebilirlik sağlar ve zamanla koşulları karşılaştırmak ve model eğitmek için bir veri setine dönüşür.

### Deneme kaydetme

**Deneme Ekle** bir form açar. * ile işaretli alanlar zorunludur: **Tarih**, **Hammadde**, **Proses**, **Yüklenen Kütle (g)**, **Basınç (bar)** ve **Sıcaklık (°C)**. Diğer alanlar isteğe bağlıdır:

- **Operatör**, **Lot / Parti**, **Kullanılan Kısım** (yaprak, tohum, kök ...), **Partikül Boyutu (mm)**, **Nem (%)** ve **Ön İşlem** hammaddeyi tanımlar.
- **Çözücü Akışı** ve **Akış Birimi** (kg/h, g/min, mL/min, L/h), **Eş çözücü** ve **Eş çözücü (%)** ile **Ekstraksiyon Süresi (dk)** prosesi tanımlar.
- **Toplam Verim (%)**, **Separatör Koşulları**, **Ekstrakt Görünümü**, **Analiz Sonuçları** ve **Notlar** sonucu tanımlar. Analiz sonuçlarını serbest metin olarak yazın, ör. `carnosic acid=12.3 %; carnosol=2.1 %`.

Kaydederken geçerli aralıklar kontrol edilir (ör. basınç 1–1000 bar, sıcaklık 0–400 °C, verimler ve yüzdeler 0–100). Form, kaydetmeden önce tüm sorunları listeler.

**Verim bazı.** Toplam verim ve eğri verimleri **yüklenen hammaddenin yüzdesidir** (yaş baz: ekstrakt kütlesi / yüklenen kütle × 100). Kinetik modüller "%" yanıt birimi için aynı bazı kullanır.

### Ekstraksiyon eğrisi

Bir denemeye ekstraksiyon eğrisi eklenebilir: **süre (dk)** ve **kümülatif verim (%)**, isteğe bağlı olarak üçüncü sütun **kümülatif çözücü (kg)**.

- İki veya üç sütunu doğrudan Excel'den eğri kutusuna **yapıştırın**. Başlık satırı yok sayılır; sekme, noktalı virgül veya boşlukla ayrılmış değerlerde ondalık virgül kullanılabilir.
- Ya da aynı sütunları içeren bir CSV / TXT dosyası **yükleyin**.

Kutunun yanında bir önizleme grafiği ve kısa bir özet (nokta sayısı, son verim) görünür. Süreler benzersiz ve negatif olmayan, verimler 0 ile 100 % arasında olmalıdır.

### Düzenleme, çoğaltma, silme

Tablodan bir satır seçin, ardından:

- **Düzenle** denemeyi değiştirir (Deneme No ve oluşturma zamanı korunur, değiştirme zamanı güncellenir).
- **Çoğalt** aynı koşullarla tekrar deneme için bugünün tarihli bir kopya açar.
- **Sil** seçili denemeleri onaydan sonra kaldırır (birden çok satır seçilebilir).

### Gezinme ve filtreleme

Tablonun her sütununun üstünde bir filtre (metin arama, değer aralıkları, proses listesi) ve genel bir arama kutusu vardır. Bir satırı tıklayınca tüm alanları ve eğrisi tablonun altında gösterilir. Durum satırı toplam deneme sayısını, filtrelerden geçenleri ve seçili olanları gösterir.

### Özet

**Özet** sekmesi toplam verimi **basınç**, **sıcaklık** veya **S/F**'ye (kg hammadde başına kg çözücü) karşı çizer; renklendirme hammadde, proses, operatör veya lota göre yapılır. Tablo filtrelerinden geçen denemeler kullanılır. Eğri karşılaştırması, tabloda seçili denemelerin eğrilerini süreye veya S/F'ye karşı gösterir.

S/F, varsa eğrinin kümülatif çözücü sütununun son değerinden alınır; yoksa akış × ekstraksiyon süresidir. Kütlesel akışlar (kg/h, g/min) her zaman dönüştürülür; hacimsel akışlar (mL/min, L/h) yalnızca SWE için (su, 1 kg/L), çünkü pompalanan CO₂'nin yoğunluğu bilinmez.

### İçe ve dışa aktarma

- **İçe Aktar**, şablon sütunlarını içeren bir CSV dosyasını veya bu modülden dışa aktarılmış bir JSON dosyasını okur. **CSV Şablonunu İndir** tam sütun adlarını ve bir örnek satırı verir (örneği kendi denemelerinizle değiştirin). Virgül veya noktalı virgülle ayrılmış dosyalar ve ondalık virgül kabul edilir. `curve` sütununda eğri, `;` ile ayrılmış `süre:verim` çiftleri olarak yazılır (veya `süre:verim:solvent_kg`), ör. `0:0;30:3.6;60:5.0`.
- **uid**'si veritabanında bulunan denemeler güncellenir; diğerleri eklenir (Deneme No'ları doluysa yeni numara alırlar). Doğrulamayı geçemeyen satırlar atlanır ve içe aktarma raporunda listelenir.
- **Dışa Aktar ▾ → Export CSV** denemeleri şablonla aynı sütunlarla yazar (dışa aktarılan CSV düzenlenip tekrar içe aktarılabilir). **JSON Dışa Aktar** eğrileri dizi olarak içerir. **Dışa Aktar ▾ → Export PDF** deneme tablolarını, ekstraksiyon eğrilerini ve verim-basınç grafiğini içeren bir rapor oluşturur.
- **Dışa aktarma / rapor kapsamı** hangi denemelerin dışa aktarılacağını belirler: seçili denemeler, tablo filtrelerinden geçenler veya tümü.

### Eğriyi kinetik modüllere gönderme

Eğrisi olan tek bir deneme seçin ve **İki Bölgeli Desorpsiyona Gönder** veya **Kırık ve Sağlam Hücrelere Gönder** düğmesine basın. Uygulama o modüle geçer ve eğriyi Manuel Giriş tablosuna yükler (Time, Yield ve varsa *Use Solvent Data* açık olarak gram cinsinden çözücü). Yanıt birimi % yapılır; denemenin basıncı, sıcaklığı, yüklenen kütlesi ve akışı (Kırık ve Sağlam Hücreler'de ayrıca nem ve partikül çapı) kopyalanır. Diğer model girdilerini kontrol edip modeli her zamanki gibi oluşturun.

### Verilerin saklandığı yer

Denemeler her değişiklikten sonra otomatik olarak supeRcrit kullanıcı veri klasöründeki (`run_db` alt klasörü) `run_db.rds` dosyasına kaydedilir. Önceki sürüm `run_db.rds.bak` olarak saklanır. Bir proje dosyası (.scproj) kaydedildiğinde denemeler onun içine de yazılır. Bir proje açıldığında veritabanınıza dokunulmadan projenin denemeleri gösterilir; bir bilgi çubuğu **Veritabanıma kaydet** (birleştir) veya **Veritabanıma dön** seçeneklerini sunar.
