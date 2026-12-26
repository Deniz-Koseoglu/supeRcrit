## Kırılmış ve Sağlam Hücreler (BIC) Kinetik Modeli

BIC modeli (**Sovova, 2005**; **2012**; **2017**), ham madde partikülleri içindeki iki bölgeyi ayırt ederek süperkritik akışkan ekstraksiyonu kinetiğini tanımlar: yüzeyde çözünenin kolay erişilebilir olduğu **kırılmış hücreler** ve çözünenin mikrogözenekli matris boyunca difüze olması gereken **sağlam hücreler**. Model daha önce **Rizza (2014)** ve birçok başka yazar tarafından kullanılmıştır.

### Ekstraksiyon Bölgeleri

Genel Ekstraksiyon Eğrisi (OEC) üç ardışık döneme ayrılır:

**1. Sabit Ekstraksiyon Hızı (CER):** Çözünen, konvektif film difüzyonu ile kırılmış hücrelerden yıkanır. Hız yalnızca çözünürlükle sınırlıdır. Tipik olarak lipofilik bileşenlerin %50–90'ı burada ekstrakte edilir.

**2. Düşen Ekstraksiyon Hızı (FER):** Kırılmış hücrelerden film difüzyonu azalırken sağlam hücrelerden partikül içi difüzyon artar.

**3. Difüzyon Kontrollü (DC):** Hız yalnızca sağlam hücrelerden partikül içi difüzyonla sınırlıdır.

### Model Türleri

**Basitleştirilmiş** (**Sovova, 2005**, Denk. 55–57): eğimi *yₛ* olan düz bir CER doğrusu, ardından *e* = *xᵤ*[1 − *C*₁ exp(−*C*₂*q*)]. Makalede olduğu gibi eğri yalnızca CER sonrasındaki noktalara (*n*'den *m*'ye kadar) uydurulur; *r* ve *kₛaₛ*, *C*₁, *C*₂ ve kesişme noktası *qₘ*'den hesaplanır (Denk. 57). CER sonrasında en az 3 nokta gerekir (*cᵤ* tahmin ediliyorsa 4). Basitleştirilmiş model her zaman önce uydurulduğundan bu koşul tüm model türleri için geçerlidir.

**Tam** (3 bölge: CER + FER + DC): **Sovova (1994)** modelinin, **Sovova (2005)** Denk. 58–59 gösterimiyle yazılmış yaklaşık analitik çözümü. *kf* CER noktalarına uydurulduktan sonra *r* ve *kₛa₀*, CER sonrasındaki noktalara üç dönemli eğrinin tamamıyla uydurulur (her nokta kendisine uyan CER, FER veya DC ifadesiyle); böylece uydurulan, çizilen ve değerlendirilen eğriler aynıdır. Yayımlanmış parametrelerle bu denklemler, **Martinez & Martinez (2008)** çalışmasındaki vetiver kökü Sovova (1994) model eğrilerini yeniden üretir (Tablo 1 ve 3). 2 bölgeli varyant (CER + DC), CER ve DC ifadelerini *qₛ* noktasında birleştirir (Rizza, 2014). Bu, Sovova (2005)'in *n* karıştırıcılı ve A–D ekstraksiyon tipli sayısal "tam modeli" değildir; o model uygulanmamıştır.

**Karakteristik Zamanlar** (**Sovova, 2012**, Denk. 16): *t*′'ye kadar düz bir CER doğrusu, ardından *e*′ = *cᵤ*[1 − (1 − *G*) exp(−(*t* − *t*′)/*tᵢ*)]. CER sonu *G* ve *θf*'ye bağlıdır, *t*′ = *Gcᵤ*/(*yₛ*[1 − exp(−1/*θf*)]*q*′); bu hem uydurmada hem de çizilen eğride kullanılır.

**Model varsayımları.** Tüm BIC model türleri, çözücünün piston akışında aktığını ve çözünenin çözünürlükle sınırlı (serbest) olduğunu varsayar: çözünen–matris etkileşimi (dağılım dengesi) yoktur. Çözünen–matris dağılım katsayısı veya ideal karışmış yatak için **Model Kütüphanesi**'ndeki dağılımlı BIC modellerini (*Dağılımlı BIC, piston akış* ve *Dağılımlı BIC, ideal karışım*) kullanın.

**Optimizasyon birleştirme** (Basitleştirilmiş ve Tam modeller). Her uydurma birkaç robust tahminciyle (MM, tau, CM, mtl) yapılır ve her tahmin sınırlı en küçük kareler ile iyileştirilir. *AARD* en düşük AARD'ye sahip adayı tutar. *Ortalama* yalnızca veriye uyan adayların ortalamasını alır: AARD değeri en düşük AARD'nin iki katını ya da, daha büyükse, en düşük AARD artı 1 yüzde puanını aşmayanlar. Böylece dejenere robust tahminler ortalamaya katılmaz.

### Parametreler

**Uydurulur:** *r* — öğütme verimi (0–1). *kₛaₛ* (Basitleştirilmiş model) — katı faz kütle transfer katsayısı *kₛ* (m/s) ile sağlam ve kırık hücreler arasındaki özgül alan *aₛ*'nin (1/m) çarpımı (s⁻¹). Tam model *kₛa₀* (s⁻¹; tüm partikül yüzeyi *a₀*'a göre katı faz katsayısı, Sovova 1994) ve Basitleştirilmiş modelle karşılaştırma için eşdeğer *kₛaₛ* olan *kₛaₛ,eq* = *kₛa₀*(1 − *r*) değerlerini verir (Sovova, 2005, s. 47). *kf* — akışkan faz film kütle transfer katsayısı (m/s), *kfa₀* — bunun *a₀* ile çarpımı (s⁻¹). *θₑ* — boyutsuz dış kütle transfer parametresi. *qₘ* — CER bitiş noktasında göreceli çözücü (kg/kg). *tᵢ* — FER döneminin karakteristik süresi (dak).

**Kullanıcı belirler:** *cᵤ* — maksimum ekstrakte edilebilir fraksiyon (0–1). Basınç, sıcaklık, malzeme kütlesi, nem, kap boyutları, yoğunluklar ve partikül çapı. *kₛaₛ* başlangıç değerleri s⁻¹ cinsindendir; Tam model için *kₛa₀* = *kₛaₛ*/(1 − *r*) değerine dönüştürülür.

**Otomatik hesaplanır:** yatak gözenekliliği *ε*, özgül yüzey alanı *a₀* (1/m), CO₂/katı oranı *γ* (kg/kg), kuru kütle *N* (g), çözünmeyen kütle *Nₘ* (model çıktısında kg), çözünen/katı oranı *xᵤ* (kg/kg) ve görünür çözünürlük *yₛ* (g/g).

### Çözücü kalma süresi

Model Özeti ayrıca kap boyutlarından, yatak gözenekliliğinden (görünür ve gerçek yoğunluktan) ve uydurmadaki ortalama CO₂ debisinden hesaplanan çözücünün yataktaki kalma süresini gösterir:

$$\tau = \frac{\varepsilon \, V_{bed}}{Q_v}, \qquad V_{bed} = \frac{\pi D^2}{4} L$$

Burada *Q*v, ekstraksiyon koşullarındaki hacimsel çözücü debisidir (CO₂ kütle debisinin CO₂ yoğunluğuna bölümü; yardımcı çözücü kullanılıyorsa onun hacmi eklenir). Değer bilgi amaçlıdır: *τ*'nun deneyler veya ölçekler arasında karşılaştırılması, sabit kalma süresi ölçek büyütme kriterinin uygulanabilir olup olmadığını gösterir (bkz. Ölçek Büyütme).

### Kaynaklar

**Martinez, J., Martinez, J.M.** (2008), 'Fitting the Sovova's supercritical fluid extraction model by means of a global optimization tool', *Computers & Chemical Engineering* **32**, pp. 1735-1745. [DOI](https://doi.org/10.1016/j.compchemeng.2007.08.016)

**Rizza, C.S.** (2014), *Experiments and Modeling of Supercritical CO2 Extraction of Lipids from Microalgae*, MSc thesis, Universita Degli Studi Di Padova, Dipartimento Di Ingegneria Industriale.

**Sovova, H.** (1994), 'Rate of the vegetable oil extraction with supercritical CO2 - I. Modelling of extraction curves', *Chemical Engineering Science* **49** (3), pp. 409-414. [DOI](https://doi.org/10.1016/0009-2509(94)87012-8)

**Sovova, H.** (2005), 'Mathematical model for supercritical fluid extraction of natural products and extraction curve evaluation', *The Journal of Supercritical Fluids* **33** (1), pp. 35-52. [DOI](https://doi.org/10.1016/j.supflu.2004.03.005)

**Sovova, H.** (2012), 'Steps of supercritical fluid extraction of natural products and their characteristic times', *The Journal of Supercritical Fluids* **66**, pp. 73-79. [DOI](https://doi.org/10.1016/j.supflu.2011.11.004)

**Sovova, H.** (2017), 'Broken-and-intact cell model for supercritical fluid extraction: Its origin and limits', *The Journal of Supercritical Fluids* **129**, pp. 3-8. [DOI](https://doi.org/10.1016/j.supflu.2017.02.014)
