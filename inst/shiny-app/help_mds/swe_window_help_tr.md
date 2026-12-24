## SWE Sıcaklık Penceresi

Bu modül, ısıya duyarlı bir hedef bileşiğin bozunmasını ve yan ürün (ör. HMF) oluşumunu sınırlar içinde tutarken en yüksek verimi veren alt-kritik su ekstraksiyonu (SWE) sıcaklığını ve süresini bulur. Üç adımda çalışır: (1) birkaç sıcaklıkta ölçülen ekstraksiyon eğrilerini uydurma, (2) hız sabitlerini Arrhenius denklemiyle tanımlama, (3) sıcaklık-süre ızgarasında arama.

### Kinetik model: bozunmalı iki bölgeli desorpsiyon

Toplam içerik *c*₀'ın *f* oranı hızlı bölgede (hız *k*₁), geri kalanı yavaş bölgede (hız *k*₂) bulunur. Hedef bileşik birinci derece *k*d hızıyla bozunur.

**Paralel şema** (dinamik, akışlı SWE; ekstrakte edilen bileşik akışla taşınır ve bozulmaz):

$$Y(t) = c_0\left[f\frac{k_1}{k_1+k_d}\left(1-e^{-(k_1+k_d)t}\right) + (1-f)\frac{k_2}{k_2+k_d}\left(1-e^{-(k_2+k_d)t}\right)\right]$$

**Ardışık şema** (statik/kesikli SWE; ekstrakt sıcak çözeltide kalır ve orada bozunur):

$$Y(t) = c_0\sum_i f_i\frac{k_i}{k_i-k_d}\left(e^{-k_d t}-e^{-k_i t}\right)$$

Paralel eğri *c*₀'ın altında bir platoya ulaşır; ardışık eğri bir maksimumdan geçer ve sonra düşer. *k*d = 0 olduğunda her ikisi de İki Bölgeli Desorpsiyon modülünün modeline indirgenir.

**Tanımlanabilirlik.** Paralel şemada bir eğri yalnızca iki genlik ve iki görünür hız (*k*ᵢ + *k*d) gösterir; bu nedenle *c*₀ ve *k*d birlikte uydurulamaz: *k*d'yi uydurmak için toplam içerik *c*₀'ı (tüketici bir ekstraksiyondan veya toplam içerik analizinden) girin ya da *k*d'yi sabitleyin. Anlamlı bir *k*d için *c*₀ verim platosunu aşmalıdır. Ardışık şemada *k*d, maksimumdan sonraki düşüşten belirlenir.

### Veriler

Geniş tablo: ilk sütun süre (dk), ardından her sıcaklık için bir kümülatif verim sütunu. Sıcaklık listesi sütunları yeniden adlandırır/ekler/kaldırır; yüklenen dosyalarda sıcaklıklar sütun adlarından okunur (ör. *Yield_120C*). Verimler ve *c*₀ aynı birimde olmalıdır (mg/g, % vb.). Örnekler yayımlanmış SWE eğrileridir (paket verisi *swex*).

### Arrhenius

$$\ln k = \ln A - \frac{E_a}{RT}$$

denklemi *k*₁, *k*₂ ve (uydurulduysa) *k*d için sıcaklıklar üzerinden doğrusal en küçük kareler ile uydurulur (en az iki sıcaklık; R² üç sıcaklıktan itibaren verilir). A 1/dk, Ea kJ/mol birimindedir.

### Çalışma penceresi

Hız sabitleri Arrhenius uyumlarından veya manuel A/Ea değerlerinden alınır. Model bir sıcaklık × süre ızgarasında hesaplanır. Bozunan miktar *c*₀'ın seçilen yüzdesini ve yan ürün düzeyi *P* sınırını aşmıyorsa nokta **uygundur**:

- sıfırıncı derece: *P* = *k*b·*t* (kayıp hızı *k*l ile: *P* = (*k*b/*k*l)(1 − e^(−*k*l·*t*)));
- öncül *S*₀'dan birinci derece: *P* = *S*₀(1 − e^(−*k*b·*t*)) (kayıpla: *S*₀·*k*b/(*k*l − *k*b)·(e^(−*k*b·*t*) − e^(−*k*l·*t*))).

Optimum, en yüksek verimli uygun noktadır (eşitlikte: daha kısa süre, sonra daha düşük sıcaklık). Gri alanlar uygun değildir; kırmızı çizgi yan ürün sınırı, turuncu kesikli çizgi bozunma sınırıdır.

### Su özellikleri

Yoğunluk (IAPWS tabanlı), bağıl geçirgenlik (Uematsu & Franck 1980), iyonlaşma çarpımı pKw (Bandura & Lvov 2006, IAPWS R11), yoğunluk ve sıcaklık için düzeltilmiş Hansen parametreleri ve oda sıcaklığındaki geçirgenliği en yakın organik çözücü — doyma basıncında veya verilen basınçta. Sıcak su, sıcaklık arttıkça daha az polar hale gelir (250 °C'de ε ≈ 27, etanole benzer).

### Kaynaklar

Hawthorne, S.B. ve ark. (2002), iki bölgeli desorpsiyon modeli (İki Bölgeli Desorpsiyon yardımına bakın). Uematsu, M., Franck, E.U. (1980), *J. Phys. Chem. Ref. Data* 9, 1291–1306. Bandura, A.V., Lvov, S.N. (2006), *J. Phys. Chem. Ref. Data* 35, 15–30. Hansen, C.M. (2007), *Hansen Solubility Parameters: A User's Handbook*, 2nd ed., CRC Press.
