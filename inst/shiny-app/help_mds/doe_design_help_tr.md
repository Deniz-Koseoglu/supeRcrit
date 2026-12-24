## Deney Tasarımı (DOE) — Tasarım Oluşturma

Bu modül, süreç parametrelerinin sistematik incelenmesi için deneysel tasarımlar oluşturur. Oluşturulan tasarım matrisi, her bir deney için koşulları belirtir; bunlar laboratuvarda uygulanarak DOE Analiz modülünde analiz edilebilir.

### Mevcut Tasarım Türleri

**Box-Behnken Tasarımı (BBD)** — 3–4 faktör için yanıt yüzey tasarımı. Faktör başına üç seviye, köşe noktaları içermez; aşırı faktör kombinasyonlarından kaçınılması gerektiğinde etkilidir.

**Merkezi Bileşik Tasarım (CCD)** — 2–4 faktör için yanıt yüzey tasarımı. Çevrelenmiş (CCC) — yıldız noktaları faktör aralığının ötesine uzanır (±1.414, 5 seviye). Yüz Merkezli (CCF) — yıldız noktaları faktör yüzlerinde yer alır (±1.0, 3 seviye).

**Tam Faktöriyel Tasarım (FFD)** — faktör seviyelerinin tüm olası kombinasyonlarını araştırır. 2 seviyede 2–5 faktör veya 3 seviyede 2–3 faktör. Üç seviyeli tasarımlar varsayılan olarak 3 merkez noktası içerir.

**Kesirli Faktöriyel Tasarım (FrFD)** — ana etkileri tahmin edebilme yeteneğini korurken daha az deney gerektiren tam faktöriyelin alt kümesi. Ayarlanabilir fraksiyonlama ve karıştırma ile 3–5 faktör.

**Taguchi Yöntemi (TM)** — 2–4 seviyede 3–5 faktör ile gürbüz parametre tasarımı için ortogonal diziler. Ortalama yanıtı optimize etmek yerine varyasyonu minimize etmeye odaklanır.

### Merkez Noktaları

Eğriliği (doğrusal olmayan etkileri) tespit etmeye ve saf deneysel hatayı tahmin etmeye yardımcı olmak için herhangi bir tasarıma ek merkez noktaları eklenebilir. Bunlar, tüm faktör aralıklarının orta noktasında gerçekleştirilen deneylerdir.

### Karışım Tasarımları (simpleks)

Bileşen oranlarının toplamı her zaman 1 olan karışımlar içindir (ör. eş-çözücü veya çözücü karışımları). **Simpleks-kafes** {q, m} tasarımları, oranları 1/m'nin katları olan tüm karışımları kullanır (derece 2 kuadratik Scheffé modelini destekler); **simpleks-merkez (centroid)** tasarımları her bileşen alt kümesini eşit oranlarda karıştırır. İsteğe bağlı **eksenel kontrol noktaları** (genel merkez ile her saf bileşenin ortası) ve **genel merkez** modeli sınar. Alt sınırlar **L-sözde bileşenlerle** ele alınır (kodlu sütunlar sözde bileşen oranlarını, kodsuz sütunlar gerçek oranları içerir); simpleksi kesen üst sınırlar **uç köşeler** tasarımına geçirir (McLean & Anderson, 1966). Karışım deneyleri DOE Analizi modülünün **Karışım (Scheffé)** modunda (veya R'da `doe_mixture_fit()`, `doe_mixture_plot()`, `doe_mixture_trace()` ve `doe_mixture_optimum()` ile) Scheffé modelleriyle (sabit terimsiz) analiz edilir.

### D-optimal Tasarımlar

Seçilen modelin (doğrusal, etkileşimli veya kuadratik) en hassas biçimde tahmin edilmesi için aday ızgarasından istenen sayıda deney seçer (en büyük |X'X|, 10 rastgele başlangıçlı değiştirilmiş Fedorov değiş-tokuş algoritması). Gerçek birimlerde bir **doğrusal kısıt** a·X + b·Y ≤ c (veya ≥ c), uygun olmayan veya güvenli olmayan bölgeleri (ör. yüksek basınç/yüksek sıcaklık köşeleri) dışarıda bırakır. En az model parametresi kadar deney gerekir; yaklaşık 5 fazlası önerilir. Tasarımla birlikte D-verimliliği verilir.

### Değiştirilmesi Zor Faktörler

**Deneyleri değiştirilmesi zor faktörlere göre sırala** seçeneği, seçilen faktör(ler)in (ör. ekstraksiyon sıcaklığı) aynı seviyesini paylaşan deneyleri ardışık **ana parsellerde** (whole plot) gruplar; ana parsellerin ve içlerindeki deneylerin sırası rastgeleleştirilir, isteğe bağlı en büyük parsel boyutu faktörün daha sık yeniden ayarlanmasını sağlar. Bu kısıtlı rastgeleleştirme deneyi **bölünmüş parsel (split-plot)** tasarımı yapar: değiştirilmesi zor faktörlerin etkileri daha büyük hataya sahiptir. REML bölünmüş parsel analizi sunulmadığından bu faktörlerin p-değerlerini dikkatle yorumlayın.

### Tasarımı Genişlet

Mevcut veya kayıtlı tasarım üzerinde ardışık deneyler: iki seviyeli (kesirli) faktöriyelin tüm faktörler veya tek faktör üzerinde **katlanması (fold-over)** karışmış ana etkileri veya bir faktörü ve etkileşimlerini ayırır (2^(3-1) tasarımının katlanması tam 2^3'ü verir); **eksenel (yıldız) noktalar** (dönebilir, yüz merkezli veya küresel alfa) ve merkez noktaları iki seviyeli faktöriyeli merkezi kompozit tasarıma dönüştürür; **ek merkez noktaları** saf hata sağlar. Eklenen deneyler, DOE Analizi modülünün sabit etki olarak dikkate aldığı yeni bir **Blok** oluşturur.

### Tasarımı Değerlendir

Deneyler yapılmadan önce **Tasarımı Değerlendir** sekmesi, seçilen model için **varyans şişme faktörlerini** (1 = ortogonal, 10'un üzeri = güçlü çoklu doğrusallık), her deneyin **kaldıracını**, **D-, A- ve G-verimliliklerini**, **koşul sayısını**, **karışmış (tahmin edilemeyen) terimleri** ve ölçeklenmiş tahmin varyansının **Tasarım Uzayı Oranı (FDS)** grafiğini gösterir (daha düz ve daha düşük daha iyidir). Bu sonuçlar PDF ve CSV dışa aktarımlarına eklenir.

### Kategorik Faktörler

**Tam faktöriyel** ve **D-optimal** tasarımlarda bir faktör **Kategorik** olarak işaretlenebilir (ör. yardımcı çözücü türü, hammadde kökeni, ekstraktör) ve sayısal aralık yerine seviye adları virgülle ayrılarak girilir. Tam faktöriyel tasarımlar, tasarım seviyesi sayısı kadar ad gerektirir (2 veya 3); D-optimal tasarımlar iki seviyeli kategorik faktörleri destekler. Kodlu sütun kodlu seviyeleri (−1/+1 veya −1/0/+1), kodsuz sütun ise seviye adlarını içerir. Merkez noktalı iki seviyeli bir tasarımda merkez deneyleri iki seviye arasında bölünür; böylece sayısal faktörlerin merkezi her iki seviyede de tekrarlanır. DOE Analizi modülü metin seviyelerini algılar ve faktörü etki kontrastlarıyla modeller (yardımına bakın).

### Kaynaklar

**NIST/SEMATECH** (2012), *e-Handbook of Statistical Methods*. [DOI](https://doi.org/10.18434/M32189)

**Weese, M.L., Ramsey, P.J., Montgomery, D.C.** (2025), 'Response Surface Methodology: Past, Present, and Future Perspectives', *Applied System Innovation* **8** (4), article 99. [DOI](https://doi.org/10.3390/asi8040099)

**McLean, R.A., Anderson, V.L.** (1966), 'Extreme vertices design of mixture experiments', *Technometrics* **8** (3), pp. 447-454.

**Cornell, J.A.** (2002), *Experiments with Mixtures*, 3rd ed., Wiley, New York.

**Cook, R.D., Nachtsheim, C.J.** (1980), 'A comparison of algorithms for constructing exact D-optimal designs', *Technometrics* **22** (3), pp. 315-324.

**Zahran, A., Anderson-Cook, C.M., Myers, R.H.** (2003), 'Fraction of design space to assess prediction capability of response surface designs', *Journal of Quality Technology* **35** (4), pp. 377-386.

**Jones, B., Nachtsheim, C.J.** (2009), 'Split-plot designs: what, why, and how', *Journal of Quality Technology* **41** (4), pp. 340-361.
