## Model Doğrulama

İki COSMO-SAC-Phi çözünürlük modelinin **ölçülen scCO2 çözünürlüklerini** ne kadar iyi yeniden ürettiğini ve uygulamada tüm tahmin yöntemleri için kullanılan **%90 aralıklarının** ne kadar geniş olduğunu gösterir.

**Modeller ve doğrulama setleri**

- **openCOSMO-RS-Phi** — paketteki genel doğrulama (`ocrsphi_validation()`). *Buhar basıncı yolu, harici*: parametreleri yalnızca buhar basıncına uydurulan bileşikler; bu nedenle çözünürlük noktaları bağımsız bir testtir (4 parametreli veya Zini modeli). *Ham çözünürlük yolu*: ölçülen çözünürlüğe uydurulan bileşikler — *ayrılmış noktalar* uydurmada kullanılmadı, *eğitim noktaları* kullanıldı (doğruluk iyimser olacaktır).
- **Nokta kategorileri** (openCOSMO-RS-Phi): *Geçerli*, *Yüksek hata* ve *Erime verisi bilinmiyor* (deneysel erime verisi yok — uygulama bu çözünenler için modeli kullanmaz).
- **CSP-2021** — deneysel erime verisi olan CSP bileşikleri için paketteki kaynak verilerdeki (`solubility_source_data()`) tüm saf CO2 katı çözünürlük ölçümleri, `csp_solubility()` ile tahmin edilir. CSP parametreleri buhar basıncına uydurulduğundan bu bağımsız bir testtir.

**Görüntüleme**

- Bileşik sınıfına göre renklendirilmiş (deneysel özellik veritabanından), 1:1 çizgisi ve 10 kat bandı içeren tahmin edilen ve ölçülen log10 mol kesri **parite grafiği**.
- **Bileşik sınıfına göre doğruluk** — nokta ve bileşik sayısı, sapma (ortalama tahmin − ölçüm, log10), RMSE, medyan mutlak hata ve 2 ile 10 kat içindeki noktaların payı.
- Tek tek çözünenleri incelemek için **bileşiğe göre filtreleme**.

**Tüm yöntemlerin tahmin belirsizliği** — Çözünen Karakterizasyonu ve Ko-Çözücü modüllerinde gösterilen %90 aralıklarının dayandığı istatistikler (`pred_uncertainty_table()`): her özellik × yöntem için doğrulama noktası sayısı, sapma, RMSE ve işaretli artıkların (ölçülen − tahmin edilen; sıcaklıklar için mutlak K, Hansen parametreleri için MPa^0.5, basınç, hacim ve entalpiler için %, çözünürlük için log10; bileşik ağırlıklı) %5 / %95 yüzdelik sapmaları. **Çapraz doğrulamalı kapsama**, aralık onlar olmadan yeniden kurulduğunda değeri aralığın içine düşen bileşiklerin payıdır — %90'ın belirgin altındaki değerler aralığın yeni bileşikler için iyimser olduğunu gösterir.

**Sınırlamalar** — bunlar doğrulama bileşikleri üzerindeki ampirik hata aralıklarıdır, garantili tahmin aralıkları değildir: doğrulama setine benzemeyen (uygulanabilirlik alanı dışındaki) bileşiklerin hataları çok daha büyük olabilir ve çözünürlük artıkları yalnızca saf CO2 içindir.

**Dışa aktarma** — CSV (ayarlar, metrikler, filtrelenmiş tüm noktalar) ve parite grafiğini içeren PDF raporu.
