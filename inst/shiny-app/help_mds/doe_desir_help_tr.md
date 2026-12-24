## DOE Arzu Edilirlik Optimizasyonu

Bu modül, **Derringer-Suich arzu edilirlik fonksiyonu** yaklaşımını (**Derringer & Suich, 1980**) kullanarak çoklu yanıt optimizasyonu gerçekleştirir. Daha önce analiz edilmiş DOE modellerinden birden fazla yanıt değişkeni için hedefleri aynı anda karşılayan faktör ayarlarını bulur.

### İş Akışı

**1. Analiz Seçimi:** Kaydedilmiş DOE Analiz sonuçlarını seçin.

**2. Arzu Edilirlik Ayarları:** Her yanıt için hedefi (maksimize, minimize veya hedef değer), kabul edilebilir aralığı şekil ağırlıklarını ve önemi (1–5) ayarlayın.

**3. Faktör Aralıkları:** Her faktör için arama alanını tanımlayın.

**4. Optimizasyon:** Optimizer **genel arzu edilirliği** *D*'yi maksimize eden ayarları arar:

$$D = \left(\prod_{i=1}^{n} d_i^{w_i}\right)^{1/\sum w_i}$$

burada *d*ᵢ bireysel arzu edilirlik (0–1) ve *w*ᵢ *i*. yanıtın önemidir.

### Önem

Her yanıtın 1 (en az) ile 5 (en önemli) arasında bir **Önem** değeri vardır. Bu, yukarıdaki ağırlıklı geometrik ortalamadaki *w*ᵢ üssüdür; böylece daha önemli bir yanıt uzlaşmayı kendi hedefine doğru çeker. Eşit önemler (varsayılan) sıradan geometrik ortalamayı verir: D = (d₁ × d₂ × … × dₙ)^(1/n). Önem, her bireysel arzu edilirlik fonksiyonunun şeklini (eğriliğini) değiştiren alt/üst **ağırlıklardan** farklıdır.

### Maliyet hedefi

**Maliyet hedefi** paneli, **özgül üretim maliyetini** (**Maliyet Analizindeki** gibi hesaplanan kg ekstrakt başına maliyet) ek bir arzu edilirlik terimi olarak ekler; böylece optimum, verim ve kaliteyi maliyetle dengeler.

1. **Maliyet Analizinde** prosesi ayarlayın ve **Dışa Aktar ▸ Ayarları DoE Arzu Edilirliğe gönder** seçeneğini seçin. Geçerli girdiler (*Hesapla*'nın kullanacağı girdilerin aynısı) buraya gönderilir ve modül açılır; panel bunların kaynağını gösterir.
2. **Her DoE faktörünü** değiştirdiği maliyet girdisiyle **eşleştirin**: basınç, sıcaklık, ekstraksiyon süresi, ana çözücü akışı, yardımcı çözücü akışı, parti değişim süresi veya yükleme (faktör adlarından tahmin edilir). Faktör, Maliyet Analizi girdisiyle aynı birimde olmalıdır. Eşleştirilmeyen girdiler Maliyet Analizindeki değerlerini korur.
3. **Verim yanıtını** seçin (modeli her noktada verimi tahmin eder; Maliyet Analizindeki birimin aynısını kullanın) ya da Maliyet Analizindeki sabit verimi koruyun.
4. Maliyet **en aza indirilir**: **alt sınırda** ve altında tam arzu edilirlik, **üst sınırda** ve üstünde sıfır. Her iki sınır varsayılan olarak tasarım bölgesinin hızlı taramasında bulunan en düşük ve en yüksek maliyettir (**Maliyet aralığını tara** taramayı yineler). **Önemini** herhangi bir yanıt gibi ayarlayın.

Sonuçlarda her çözüm için tahmini özgül maliyet listelenir, genel arzu edilirlik maliyet terimini içerir ve **Çakıştırma / İdeal Bölge** sekmesi özgül maliyetin kontur grafiğini gösterir. Maliyet, Maliyet Analizi denklemlerinin hızlı vektörel bir kopyasıyla yeniden hesaplanır (çalıştırma başında tam hesaplamaya karşı doğrulanır). Hiçbir modelde yer almayan faktörler optimize edilmez ve aralıklarının ortasında sabit tutulur.

### Kategorik faktörler

Analizler **kategorik faktörler** içerdiğinde (ör. yardımcı çözücü türü veya hammadde kökeni), **seviyelerinin her kombinasyonu** ayrı ayrı optimize edilir: her model bu kombinasyonda sabitlenir (kategorik etkiler sayısal terimlere katılır) ve sayısal faktörler her zamanki gibi optimize edilir. Birden fazla yanıtta ortak olan bir faktör hepsinde her zaman aynı seviyeyi alır. **Optimizasyon Sonuçları** sekmesi her seviye kombinasyonunun en iyi çözümünü (genel istenirliğe göre sıralı) listeler ve seviyeleri çözüm tablolarında ek sütunlar olarak gösterir; kategorik faktörler için aralık gerekmez. **Çakıştırma / İdeal Bölge** sekmesinde her kategorik faktörün seviyesini seçin (varsayılan: en iyi çözümün seviyesi); diğer sayısal faktörler bu kombinasyonun optimumunda sabit tutulur.

Kaydedilmiş **karışım** ve **Taguchi** analizleri burada listelenmez: istenirlik optimizasyonu yanıt yüzeyi / faktöriyel analizleri kullanır.

### Kaynaklar

**Cardoso, R.P., et al.** (2023), *Management and Administrative Professional Review* **14** (1), pp. 564-578. [DOI](http://dx.doi.org/10.7769/gesec.v14i1.1536)

**Cojocaru, C., et al.** (2009), *Journal of Hazardous Materials* **167**, pp. 52-63. [DOI](http://dx.doi.org/10.1016/j.jhazmat.2008.12.078)

**Derringer, G., Suich, R.** (1980), *Journal of Quality Technology* **12** (4), pp. 214-219. [DOI](https://doi.org/10.1080/00224065.1980.11980968)
