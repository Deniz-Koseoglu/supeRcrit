## Faz Davranışı

GC(A)-EOS ile **CO2 + çözünen** faz davranışını hesaplayın. CO2 her zaman hafif bileşendir; **çözünenler**, **Bileşenler ve Parametreler** aracında oluşturduğunuz bileşenlerdir.

**Çözünenler**

Oturum listesinden **1 veya 2** çözünen işaretleyin. **Örnekleri Yükle**, yerleşik örnek bileşenleri ekler; **Seçilenleri Oturumdan Kaldır**, işaretli olanları siler. Seçilen tüm çözünenler aynı EOS modelini kullanmalıdır (listenin altında gösterilir) — bir GC-EOS bileşenini bir GCA-EOS bileşeniyle birleştirmek engellenir.

**Koşullar**

- **Sıcaklık** (°C) ve **basınç** (bar) — flaş ve P-x,y diyagramı için. Aralık rozetleri, bir değer geçerli aralığın dışında olduğunda **kırmızıya** döner ve çalıştırmayı engeller.
- **Besleme bileşimi** — CO2 ve çözünen(ler)in toplam **mol** (veya onay kutusuyla **kütle**) kesirleri, flaş için kullanılır; otomatik olarak normalize edilir.
- **Kritik eğri sıcaklık aralığı** — kritik eğri sekmesi için sıcaklık taraması.

**Sonuçlar (sekmeler)**

Üç hesaplama koşulları paylaşır ve sekmeler hâlinde gösterilir; her biri ilk görüntülemede hesaplanır:

- **Flaş** — CO2 + çözünen(ler) beslemesini denge fazlarına (1, 2 veya 3) ayırır ve dağılım katsayılarını *K = y/x* raporlar. İki çözünenle bağıl uçuculuk *K*₂/*K*₃ gösterilir. Bir kararlılık testi, var olduğunda üç fazlı buhar–sıvı–sıvı ayrımına geçer.
- **P–x,y Diyagramı** *(yalnızca ikili)* — sabit sıcaklıkta, basınca karşı kabarcık (sıvı *x*) ve çiy (buhar *y*) eğrileri, karışımın **kritik noktası** işaretlenmiş olarak.
- **Kritik Eğri** *(yalnızca ikili)* — karışımın kritik basıncının sıcaklığa bağlı değişimi.

P–x,y ve kritik eğri sekmeleri tek bir çözünen gerektirir (ikili CO2 + çözünen sistemi); iki çözünenle bir not gösterirler.

**Notlar**

- Sıcaklıklar varsayılan olarak °C, basınçlar bar cinsindendir; **Ayarlar**'da seçilen başka bir görüntüleme birimi (K / °F, MPa / psi / atm) girdilerde, tablolarda, diyagramlarda ve dışa aktarımlarda kullanılır. Diyagramlar etkileşimlidir (tam nokta için fareyle üzerine gelin).
- "Yakınsamadı" sonucu genellikle koşulların iki fazlı bölgenin dışında olduğu anlamına gelir (örneğin kritik eğrinin üzerinde).

**Separatör Dizisi**

Ekstraktörden çıkan CO2 bakımından zengin ekstraktın kademeli basınç düşürülmesini simüle eder. **Akış bileşimini** (CO2 dahil mol veya kütle kesirleri; ör. %97,5 mol CO2), çözünenlerin molar kütlelerini (kütle bazlı sonuçlar için), **EOS modelini** (varsayılan: bileşenlerin modeli) ve akış sırasına göre **1–4 separatörü** (basınç, sıcaklık) girin. Her separatör ideal bir denge flaşıdır: sıvı faz(lar)ı o separatörün fraksiyonu olarak toplanır, buhar devam eder; son separatörden çıkan buhar **CO2 geri dönüşüdür**.

- **Separatörler** tablosu — faz sayısı, sıvı akışı, sıvıda çözünmüş CO2 ve her fraksiyonun CO2'siz bileşimi (mol%, molar kütleler verilirse ağ.% da).
- **Dağılım** — her bileşenin beslemesinin her separatörde geri kazanılan ve geri dönüşle kaybedilen payı, yığılmış çubuk grafikle.
- **İlk separatör basıncını tara** — diziyi ilk separatör basıncının bir aralığında tekrarlar ve her çözünenin S1'deki geri kazanımını ile hedef çözünenin oradaki saflığını çizer; ağır bir fraksiyonu hafif olandan en iyi ayıran basamağı seçmeye yardımcı olur.
