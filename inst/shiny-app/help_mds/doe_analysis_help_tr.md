## DOE Analizi

Bu modül, deneysel tasarım verilerinden polinom regresyon modelleri oluşturur, sadeleştirir ve analiz eder. Birinci derece (tarama), etkileşim ve ikinci derece (yanıt yüzeyi) modellerini, otomatik veya manuel model sadeleştirme ve kanonik analiz ile destekler.

### İş Akışı

**1. Veri Yükleme:** Kaydedilmiş DOE tasarımından içe aktarma veya kodlanmış faktörler (A, B, C...), kodlanmamış faktörler, yanıt sütunu ve çalışma sırası sütunu içeren CSV dosyası yükleme.

**2. Model Oluşturma:** Seçilen derecede (doğrusal, doğrusal + etkileşimler veya kuadratik) polinom model uydurma.

**3. Model Sadeleştirme:** Anlamsız terimleri adım adım geriye doğru eleme (AIC tabanlı), p-değeri eşiği, her iki yöntem veya tam modeli koruma ile kaldırma.

**4. Model Teşhis:** ANOVA tabloları, R², uyum eksikliği testleri, artık grafikleri.

**5. Optimizasyon:** Durağan noktayı belirlemek ve yüzey şeklini karakterize etmek için kanonik analiz. Yanıtı en aza indiren veya en üst düzeye çıkaran faktör ayarlarını bulmak için sayısal optimizasyon.

### Kareler Toplamı, Box-Cox ve Bloklar

**ANOVA Kareler Toplamı:** Tip I (sıralı, varsayılan) kareler toplamı, tasarım ortogonal değilse terimlerin sırasına bağlıdır. **Tip II**, her terimi onu içermeyen tüm terimlerden sonra test eder (ör. A'yı B ve B²'den sonra, ancak A·B veya A²'den sonra değil), bu nedenle terim sırasına bağlı değildir (Langsrud, 2003). Ortogonal, dengeli tasarımlarda iki tür aynıdır. Katsayı t-testleri ve model budama etkilenmez.

**Box-Cox Dönüşümü:** **Otomatik** seçildiğinde, yanıt dönüşümü (y^λ − 1)/λ'nın (λ = 0 için ln y) üssü λ, başlangıç modeli için profil olabilirliğinin maksimumu ile tahmin edilir (Box & Cox, 1964). λ = 1, %95 güven aralığındaysa yanıt dönüştürülmez; aksi halde aralık içindeki en yakın uygun değer (−1, −0.5, 0, 0.5, 2, …) kullanılır. Seçilen ve optimum λ model özetlerinde gösterilir. Optimum yanıtlar, tahminler ve yanıt yüzeyleri orijinal birimlere geri dönüştürülür; arzu edilirlik modülü geri dönüştürülmüş modeli optimize eder. Yanıt pozitif olmalıdır.

**Blok Sütunu:** ayrı bloklarda yapılan deneyler (günler, hammadde partileri, tasarım genişletmesiyle eklenen deneyler) sistematik olarak farklı olabilir. Blok sütunu (Otomatik = *Block* adlı sütun) sabit etki olarak modele katılır ve model terimleri uydurulmadan önce yanıttan çıkarılır; artık serbestlik dereceleri buna göre azaltılır ve tahminler ortalama bloğa karşılık gelir.

### Kategorik Faktörler

Yardımcı çözücü türü veya hammadde kökeni gibi nitel faktörler **toplamı sıfır (etki) kontrastlarıyla** modellenir: k seviyeli bir faktör k − 1 kontrast sütunu kullanır, her **D[seviye]** katsayısı o seviyenin tüm seviyelerin ortalamasından sapmasıdır ve ilk seviyenin etkisi bunların toplamının eksisidir. Model, bu faktörlerin ana etkilerini ve sayısal (doğrusal) faktörlerle etkileşimlerini içerir, ancak kare terimleri içermez; bir kategorik terimin tüm kontrastları model budamasında birlikte tutulur veya çıkarılır. Seviye sütunu metin içeren faktörler (ör. *Ethanol*, *Water*) **Kategorik Faktörler** alanında otomatik olarak seçilir; sayısal kodlu faktörler de buraya eklenebilir. Model özetleri düzeltilmiş seviye ortalamalarını ve **her seviye için** durağan noktayı listeler; geleneksel optimum tüm seviyeler arasındaki en iyisidir. **Yanıt Yüzeyi** sekmesinde her kategorik faktör için bir seviye seçin. Kategorik faktör içermeyen tasarımlar önceki gibi analiz edilir.

### Karışım Analizi (Scheffé)

*Analiz Modu* alanında **Karışım (Scheffé)** seçin (kaydedilmiş bir karışım tasarımı veya oran sütunlarının toplamı 1 olan veriler yüklendiğinde otomatik olarak seçilir), ardından **bileşen sütunlarını** ve yanıtı seçin. **Scheffé modeli** doğrusal (saf bileşen etkileri), kuadratik (ek olarak sinerji veya antagonizma için ikili karışım terimleri) veya özel kübik (ek olarak üçlü karışım terimleri) olabilir; **Otomatik**, tasarımın tahmin edebildiği tüm modelleri uydurur ve en yüksek **tahmin R²**'sine (PRESS hesaplanamıyorsa düzeltilmiş R²'ye) sahip olanı seçer. Sabit terim yoktur, bu nedenle R² düzeltilmiş toplam kareler toplamından hesaplanır; ANOVA modeli doğrusal, kuadratik ve kübik karışım bileşenlerine ayırır ve karışımlar tekrarlandığında uyum eksikliğini saf hatadan ayırır (Cornell, 2002). Sonuçlar: uyum istatistikleri, katsayılar, ANOVA, **üçgen kontur grafiği** (4 veya daha fazla bileşende çizilecek üç bileşeni seçin ve diğerlerini sabit oranlarda tutun), bileşenleri merkezden birer birer değiştiren ve diğerlerinin göreli oranlarını koruyan **iz (Cox) grafiği** (dik izler = etkili bileşenler) ve bileşen sınırları içinde (varsayılan: denenen aralık) tahmini yanıtı en üst veya en alt düzeye getiren **optimum karışım** ile %95 güven aralığı. Tümü PDF/CSV dışa aktarımına dahildir.

### Taguchi S/N Analizi

*Analiz Modu* alanında **Taguchi S/N** seçin (kaydedilmiş Taguchi dizilerinde otomatik olarak seçilir), faktör sütunlarını ve her **tekrar yanıtı** için bir sütun seçin. Her deneyin sinyal/gürültü oranı **büyük-daha-iyi** (−10 log10 mean(1/y²), ör. verim), **küçük-daha-iyi** (−10 log10 mean(y²), ör. kalıntı çözücü) veya **nominal-en-iyi** (10 log10 ȳ²/s², en az iki tekrar) ölçütüne göre hesaplanır; daha büyük S/N her zaman daha iyidir (Taguchi, 1987; Phadke, 1989). **Yanıt tablosu** her seviyenin ortalama S/N'sini, **deltayı** (seviye ortalamalarının açıklığı) ve her faktörün **sırasını** verir; ana etkiler grafikleri S/N oranlarını ve ortalama yanıtları gösterir. Her faktörün **en iyi seviyesi** ortalama S/N'yi en üst düzeye çıkarır ve bu kombinasyondaki S/N (ve ortalama yanıt) η = η̄ + Σ(η̄en iyi − η̄) toplamsal modeliyle tahmin edilir. S/N ANOVA her faktörün yüzde katkısını verir. Tahmini optimumu bir doğrulama deneyiyle teyit edin.

### Analizleri kaydetme

**Kaydet**, geçerli analizi oturuma (ve isteğe bağlı olarak bir dosyaya) kaydeder: yanıt yüzeyi / faktöriyel, **karışım** ve **Taguchi** sonuçlarının tümü; proje dosyalarında da saklanırlar. İstenirlik modülü yanıt yüzeyi / faktöriyel analizleri kullanır.

### Kaynaklar

**Kiratu, J., Raynie, D.E.** (2015), *LCGC North America* **33** (7), pp. 104-111.

**NIST/SEMATECH** (2013), *Engineering Statistics Handbook*. [Link](https://www.itl.nist.gov/div898/handbook/index.htm)

**Sharif, K.M., et al.** (2014), *Journal of Food Engineering* **124**, pp. 105-116. [DOI](https://doi.org/10.1016/j.jfoodeng.2013.10.003)

**Yolmeh, M., Jafari, S.M.** (2017), *Food and Bioprocess Technology* **10**, pp. 413-433. [DOI](https://www.doi.org/10.1007/s11947-016-1855-2)

**Box, G.E.P., Cox, D.R.** (1964), 'An analysis of transformations', *Journal of the Royal Statistical Society B* **26** (2), pp. 211-252.

**Langsrud, O.** (2003), 'ANOVA for unbalanced data: Use Type II instead of Type III sums of squares', *Statistics and Computing* **13**, pp. 163-167.

**Cornell, J.A.** (2002), *Experiments with Mixtures: Designs, Models, and the Analysis of Mixture Data*, 3rd ed., Wiley, New York.

**Cox, D.R.** (1971), 'A note on polynomial response functions for mixtures', *Biometrika* **58** (1), pp. 155-159.

**Phadke, M.S.** (1989), *Quality Engineering Using Robust Design*, Prentice Hall, Englewood Cliffs.

**Taguchi, G.** (1987), *System of Experimental Design*, UNIPUB/Kraus, New York.
