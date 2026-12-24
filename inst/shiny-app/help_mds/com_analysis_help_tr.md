## Üretim Maliyeti (COM) Analizi

Bu modül, süperkritik akışkan ekstraksiyonu (SFE), karşı akımlı süperkritik ekstraksiyon (CC-SFE) veya subkritik su ekstraksiyonu (SWE) süreçleri için **Üretim Maliyetini (COM)** **Turton et al. (1998)** metodolojisine göre hesaplar.

### Proses Türleri

**SFE** — Katı ham maddeden kesikli süperkritik CO₂ ekstraksiyonu. Materyal bir kaba yüklenir, CO₂ sabit yataktan geçer ve ayrık ekstraksiyon döngüleri sayılır.

**CC-SFE** — Sıvı beslemeden karşı akımlı süperkritik CO₂ ekstraksiyonu. Besleme ve CO₂ zıt yönlerde sürekli akar. Ayrık döngü yoktur; aylık üretim sürekli çalışma saatlerinden hesaplanır.

**SWE** — Katı ham maddeden subkritik su ekstraksiyonu. SFE'ye benzer ancak ana çözücü olarak basınçlı su kullanır.

### COM Formülü

Turton et al. katsayıları etkinleştirildiğinde:

$$COM = 0.304 \times FCI + 2.73 \times COL + 1.23 \times (CRM + CUT)$$

Bu, FCI'nin sabit sermaye yatırımı (CAPEX) olduğu yıllık bir formüldür. 0,304 katsayısı amortismanı, bakımı ve sermayeyle ilgili diğer giderleri zaten içerir; bu nedenle aylık hesapta 0,304 × CAPEX / 12 kullanılır ve ayrıca girilen amortisman, bakım ve diğer sabit gider değerleri eklenmez.

Aksi takdirde COM, kullanıcı tanımlı katsayılarla tüm maliyet bileşenlerinin ağırlıklı toplamıdır.

### Hammadde Maliyeti (CRM)

Kesikli modlarda aylık ekstraksiyon döngü sayısı:

$$N_{ex} = \frac{W_{sh} \times W_{hr}}{(T_{ex} + T_{aux})/60} \times W_{days}$$

CC-SFE için aylık besleme hacmi: *M*<sub>feed</sub> = *F*<sub>feed</sub> × *T*<sub>monthly</sub> / 1000 (kg)

### Enerji Maliyeti (CUT)

Ana güç artı kurutma, öğütme ve buharlaştırma için yardımcı güç.

### İşçilik Maliyeti (COL)

$$COL = W_{sh} \times W_{pers} \times W_{pay}$$

### Ekonomik Göstergeler

$$SC = COM / Y_{month} \qquad GPr = (Y_{month} \times SP_{kg}) - COM$$

$$NPr = GPr \times (1 - taxrate) \qquad PBK = CAPEX / ((NPr + DEP) \times 12)$$

Burada *DEP*, COM içindeki aylık amortismandır; geri ödemenin nakit kâra göre hesaplanması için geri eklenir.

### Para birimi

**Para birimi** seçici (Hesaplama Modu) yalnızca girdi, tablo, grafik ve dışa aktarım etiketlerini değiştirir (USD, EUR, TRY, RUB, GBP, CNY veya herhangi bir 3 harfli kod). Tüm tutarlar bu para biriminde kabul edilir; dönüştürme yapılmaz.

Basınç ve sıcaklıklar, girdilerde, tablolarda ve dışa aktarımlarda **Ayarlar**'da seçilen birimlerle (bar, MPa, psi veya atm; °C, K veya °F) girilir ve gösterilir. Hesaplamalar her zaman bar ve °C ile yapılır; bu nedenle sonuçlar seçilen birimlere bağlı değildir.

### Yatırım

**Yatırım** sekmesi son hesaplamadan yıllık vergi sonrası nakit akışı oluşturur (*com_cashflow*): 0. yıl = −CAPEX − işletme sermayesi; ardından ciro − nakit maliyetler (amortisman hariç) − kurumlar vergisi; kapasiteye ulaşma, fiyat/maliyet artışı, işletme sermayesi ve hurda değeri dahil. **NBD**, **İVO**, basit ve **indirgenmiş geri ödeme** ile **kârlılık endeksi**, kümülatif indirgenmiş nakit akışı ve ekstraksiyon eğrisi için her ekstraksiyon süresindeki NBD gösterilir (varsayılan olarak en yüksek NBD'li süre seçilir).

$$NBD = \sum_{t=0}^{N} \frac{CF_t}{(1+r)^t}$$

**Kalıntı üzerinde ikinci aşama** paneli iki aşamalı biyorafineri hesaplar (*biorefinery_com*): 2. aşama (ör. subkritik su) 1. aşama kalıntısını ücretsiz olarak, kendi sermayesi, işçiliği ve yardımcı hizmetleri olan ayrı bir hat olarak işler.

### Duyarlılık ve Risk

**Tornado** (*com_sensitivity*): seçilen her girdi tek tek ±% değiştirilir; çubuklar NBD, özgül maliyet veya aylık kârdaki değişimi gösterir. **Monte Carlo** (*com_montecarlo*): en fazla 6 girdi düzgün, üçgen veya normal dağılımlardan çekilir (temel değerin ±%'si veya mutlak sınırlar); histogram, kümülatif dağılım, P(NBD > 0) ve yüzdelikler gösterilir. Fiyat, verim, ücret, CAPEX ve ana güç girdileri hızlı vektörel yolu kullanır (1000 çekiliş yaklaşık bir saniyede).

### CAPEX tahmini ve tesis çizelgesi

**CAPEX tahmin et** (*capex_estimate*), referans bir endüstriyel SFE tesisini (2 × 400 L, 300 bar, 2006'da 1,65 milyon US$) altıda-onu kuralı, basınç faktörü, CEPCI endeksi ve Lang faktörü ile ölçekler — ABD doları cinsinden büyüklük mertebesi tahmini (−%30 / +%50). **Tesis çizelgesi** (*vessel_schedule*) birden çok ekstraktör için aylık parti sayısını ve yıllık kapasiteyi verir; kademeli tesiste etkin döngü hazırlık süresi τ − t (τ = max(t, (t + değişim)/N)) maliyet modelinin aynı parti sayısını saymasını sağlar.

### Enerji ve CO₂

**Enerji ve CO₂** sekmesi (*sfe_energy*), Span–Wagner özelliklerinden CO₂ geri dönüşümlü bir partinin enerji dengesini hesaplar (pompa veya kompresör, ısıtıcılar, ayırıcılar, kondenser, isteğe bağlı kurutma ve yardımcı çözücü buharlaştırma) ve seçilebilir şebeke emisyon faktörleri ve yakıtlarla kg ekstrakt başına kWh ve kg CO₂e verir. **Yardımcı hizmet güç girdisi olarak kullan** (*sfe_energy_to_cut*) sonucu ana güç, kurutma ve buharlaştırma güç girdilerine yazar.

### Ayarları DoE Arzu Edilirliğe gönderme

**Dışa Aktar ▸ Ayarları DoE Arzu Edilirliğe gönder**, geçerli maliyet girdilerini (*Hesapla*'nın kullanacağı girdilerin aynısı, ekstraksiyon süresi ve verim dahil) **DoE Arzu Edilirlik** modülüne aktarır ve modülü açar. Orada **Maliyet hedefi** paneli DoE faktörlerini (basınç, sıcaklık, ekstraksiyon süresi, akışlar) bu girdilerle eşleştirir ve her aday noktada tahmini verimle yeniden hesaplanan kg ekstrakt başına özgül maliyeti genel arzu edilirliğe ekler.

### Kaynaklar

**Turton, R., Bailie, R.C., Whiting, W.B., Shaeiwitz, J.A.** (1998), *Analysis, Synthesis and Design of Chemical Process, PTR*, Prentice Hall, Upper Saddle River, NJ, USA.
