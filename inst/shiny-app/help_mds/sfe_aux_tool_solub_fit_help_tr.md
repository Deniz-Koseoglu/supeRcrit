## Çözünürlük Verisi Uydurma

Kendi scCO2 çözünürlük ölçümlerinize standart **yoğunluğa dayalı çözünürlük korelasyonlarını** uydurun, karşılaştırın, yeni koşullar için tahmin yapın ve bir tahmin motorunu kalibre edin.

**Veri**

- **Yapıştır / Yükle** — *T*, *P* (bar veya Ayarlar'da seçilen basınç birimi), çözünürlük ve isteğe bağlı olarak yardımcı çözücü mol kesri *x*cs (0–1) sütunları. Sekme, noktalı virgül, virgül veya boşlukla ayrılmış olabilir; başlık satırı otomatik algılanır. Sıcaklık birimini (°C veya K; Ayarlar'da seçildiyse °F) ve çözünürlük birimini seçin: **mol kesri**, **g çözünen / kg CO2** veya **g / L** (son ikisi çözünenin molar kütlesini gerektirir ve Span–Wagner CO2 yoğunluğu ile mol kesrine çevrilir).
- **Kaynak Verilerden** — paketle gelen deneysel veritabanından bir bileşik yükleyin (tek kaynak veya tüm kaynaklar). *Solubility Source Data* sekmesindeki **Korelasyonları uydur** düğmesi orada gösterilen bileşik için aynı işi yapar.

**Korelasyonlar** (tümü ln *y* üzerinden uydurulur; *y* = çözünen mol kesri, ρ = g/L cinsinden CO2 yoğunluğu)

- Chrastil (1982), del Valle–Aguilera (1988), Adachi–Lu (1983), Méndez-Santiago–Teja (1999), Bartle ve ark. (1991), Kumar–Johnston (1988).
- Yardımcı çözücü verisinde Méndez-Santiago–Teja modeline *D x*cs terimi eklenir; her noktada *x*cs > 0 ise **Chrastil + yardımcı çözücü** (González ve ark. 2001) kullanılabilir.

**Sonuçlar**

- **Model Sıralaması** — AARD (%), ln *y* için R², AIC ve ΔAIC (düşük AIC = doğruluk ile parametre sayısı arasında daha iyi denge; en iyi model vurgulanır). Notlar, verinin çözemediği terimleri listeler (ör. tek izotermde *A/T*); bunlar sıfıra sabitlenir.
- **Katsayılar** — seçilen model için standart hatalarıyla uyarlanan değerler, denklemi, uydurma aralığı ve kaynakçası.
- **Grafikler** — ölçülen noktalar ve korelasyon izotermleri; tüm modellerin parite grafiği (log–log).
- **Çözünürlük Tahmini** — yeni *T*, *P* (ve *x*cs) için *y* (mol/mol) ve g/kg CO2. Nokta uydurulan *T*, *P*, ρ veya *x*cs aralığının dışındaysa kırmızı etiket uyarır (ekstrapolasyon).

**Tahmin Motorunu Kalibre Et**

CSP, openCOSMO-RS-Phi veya Makarov ML modelini ölçülen satırlarınızdan bir veya birkaçına (yalnızca saf CO2) bağlar. Tek referans sabit logaritmik kaydırma uygular; üç veya daha fazlası ln-doğrusal düzeltme uydurur. Kalibrasyon **öncesi** ve **sonrası** AARD *diğer* satırlarda hesaplanır; böylece referansın yeni koşullardaki tahmini ne kadar iyileştirdiği görülür.

**Dışa aktarma** — CSV (sıralama, tüm katsayılar, uydurulan veri, tahmin, kalibrasyon) ve PDF raporu.
