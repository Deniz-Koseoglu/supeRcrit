## SWE Sıcaklık Penceresi

Bu modül, ısıya duyarlı bir hedef bileşiğin bozunmasını ve yan ürün (ör. HMF) oluşumunu sınırlar içinde tutarken en yüksek verimi veren alt-kritik su ekstraksiyonu (SWE) sıcaklığını ve süresini bulur. Üç adımda çalışır: (1) birkaç sıcaklıkta ölçülen ekstraksiyon eğrilerini uydurma, (2) hız sabitlerini Arrhenius denklemiyle tanımlama, (3) sıcaklık-süre ızgarasında arama. Ayrıca optimumun veya kaydedilmiş bir sıcaklık profilinin şiddet faktörünü (log *R*₀) ve hedef bileşiğin alt-kritik sudaki çözünürlüğünü sıcaklığın fonksiyonu olarak verir.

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

Bir örnek yüklendiğinde kaynak modelin uydurma seçenekleri de ayarlanır. Duba (2015), yalın iki bölgeli modeli (Denklem 6.2, bozunma terimi yok) tüm koşullar için sabit hızlı bölge kesri F = 0,24 ile uydurmuştur (Denklem 6.5, Tablo 6.2); bu nedenle *duba1* ve *duba2*, *f* = 0,24 ve *k*d = 0 sabit olarak yüklenir; diğer örneklerde *f* ve *k*d uydurulur. Uydurmadan sonra yayımlanmış parametreler karşılaştırma için uydurulanların altında gösterilir. *duba1* için 80 ve 120 °C'deki yayımlanmış setler sayısallaştırılmış eğrileri iyi tanımlamaz (bildirilen %1,2'ye karşı AARD yaklaşık %16 ve %12) ve uydurma yaklaşık olarak bunların *k*₁ değerlerini yer değiştirmiş olarak verir; bu yüzden bu örnek Duba tablosunun bir doğrulaması değildir. *duba2* için uydurulan *k*₂ yakından, *k*₁ ise yaklaşık %20 içinde uyuşur.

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

### Şiddet faktörü

Şiddet faktörü, işlem sıcaklığını ve süresini tek bir sayıda birleştirir (Overend & Chornet 1987):

$$R_0 = \int_0^t \exp\left(\frac{T(t) - T_{ref}}{\omega}\right)dt$$

Burada *t* dk, *T* °C, *T*ref = 100 °C ve ω = 14,75'tir; genellikle log *R*₀ (10 tabanlı) olarak verilir. İzotermal bekletmede *R*₀ = *t*·exp[(*T* − 100)/14,75]; örneğin 160 °C'de 30 dk, log *R*₀ = 3,24 verir. ω, *E*a ≈ *R*·*T*ref²/ω aktivasyon enerjisine (yaklaşık 78 kJ/mol; bu değer söz konusu doğrusallaştırmadan türetilmiştir, kaynaklar yalnızca ω'yı verir ve 14,75'i glikozidik bağ kopmasının tipik aktivasyon enerjisi olarak niteler) karşılık gelir; lignoselüloz hidrolizi üzerinde kalibre edildiğinden diğer tepkimeler için başka bir değer girilebilir. Ekstrakt pH'ı (işlemden sonra oda sıcaklığında ölçülen) girildiğinde **birleşik şiddet** CS = log *R*₀ − pH de raporlanır (Chum ve ark. 1990).

- **Pencere optimumu.** Optimumun log *R*₀ (ve CS) değerleri pencere sonuçlarıyla birlikte gösterilir. *Isıtma ve soğutma rampalarını dahil et* seçildiğinde rampalar bekletmeye eklenir: doğrusal rampalar tam olarak integre edilir; birinci derece gecikme *T* = *T*₂ − (*T*₂ − *T*₁)·e^(−*s*/τ) eğrisini izler ve hedefin 1 °C yakınında sona erer. Her iki rampa biçimi de bir kaynaktan alınmamış modelleme seçimleridir (yayımlanmış profiller genellikle parçalı doğrusal kabul edilir); ölçülmüş bir kayıt en iyi kaydedilmiş profil olarak girilir. **Eşdeğer izotermal süre**, ayar noktasında tek başına aynı *R*₀'ı veren bekletme süresidir.
- **Eş-şiddet çizgileri.** Çalışma penceresi grafiğindeki noktalı camgöbeği çizgiler, log *R*₀'ı eşit olan sıcaklık-süre birleşimlerini birleştirir (etkinleştirildiğinde rampalar dahil): *t* = [10^(log *R*₀) − *R*₀,rampalar]/exp[(*T* − 100)/ω]. Seviyeleri virgülle ayırarak girin veya otomatik seviyeler için alanı boş bırakın.
- **Kaydedilmiş profil.** Bir reaktör kaydını yapıştırın veya yükleyin (ilk sütun zaman, ikinci sütun görüntülenen birimde sıcaklık). *R*₀, noktalar arasında doğrusal sıcaklık değişimi için tam olarak integre edilir; Şiddet sekmesi profili, kümülatif log *R*₀'ı ve en yüksek sıcaklıktaki eşdeğer süreyi gösterir. Kaydedilmiş profil, pencere optimumuna göre önceliklidir.
- **Örnek kayıt.** *Örnek Yükle*, tabloyu Alonso-Riaño ve ark. (2023) laboratuvar ölçekli denemesiyle doldurur (bira posasının alt-kritik su işlemi): 9,04 dk'da 100 → 174 °C, 174 °C'de 45 dk, 61,87 dk'da 174 → 100 °C; Denklem (5) ile verilen sürelerden oluşturulan doğrusal bölümler (Şekil 3 sayısallaştırılmadı). Bu, log *R*₀ = 3,95 verir (*R*₀ = 8912 dk, 174 °C'de 59,0 dk'ya eşdeğer); yalnızca bekletme laboratuvar ölçeği için bildirilen 3,83 değerini verir (pilot ölçekte 171 °C'de 22 dk: 3,43). Makalenin üç aşamalı 7,47 değeri yeniden üretilemez: 177 °C (174 + 3) bile 115,91 dk boyunca yalnızca 4,33 verir. Ekstrakt pH'ı bildirilmediğinden birleşik şiddet gösterilmez; CS yalnızca bir pH girildiğinde görünür.

Şiddet faktörü işlemleri karşılaştırmaya yarar; kinetik bir model değildir. Eşit log *R*₀, yalnızca aktivasyon enerjisi ω ile uyumlu tepkimeler için eşit dönüşüm anlamına gelir.

### Alt-kritik suda çözünürlük

Organik bileşiklerin sudaki çözünürlüğü sıcaklıkla hızla artar. Ortam sıcaklığı *T*₀'daki çözünürlük *x*₀'dan (mol kesri; *T*₀ ve *T* K cinsinden):

- **Miller** ve ark. (1998), az çözünen **kristal katılar** (PAH'lar, karbazol; 298–498 K) — terpenler veya BTEX gibi sıvı çözünenler için değil; bunlarda C = 15, 200 °C'de çözünürlüğü 25–100 kat fazla tahmin eder (aşağıda *Çözünenin hâli*ne bakın):

$$\ln x(T) = \frac{T_0}{T}\ln x_0 + C\left(\frac{T}{T_0}-1\right)^3,\qquad C = 15$$

- **Srinivas** ve ark. (2010), fenolikler (gallik asit, protokateşuik asit, kateşin; 298–416 K):

$$\ln x(T) = \frac{T_0}{T}\ln x_0 + C\left(1-\frac{T_0}{T}\right),\qquad C = 11$$

Denklem biçimleri ve sabitler Yabalak ve ark. (2023) derlemesine göredir. **Doğruluk.** Karásek ve ark. (2006) antrasen verilerine göre C = 15 en fazla 1,7 kat sapar (uydurulan C = 14,4). C = 11, üç bileşik için tek bir sabittir: Srinivas ve ark. (2010) verilerine her bileşik ayrı ayrı uydurulduğunda (kg su başına okunarak, *x*₀ 298,75 K'de sabit) gallik asit C = 11,1 ± 0,3 (C = 11, 1,3 kat içinde), protokateşuik asit 6,5 ± 0,4 (C = 11, 3,1 kata kadar fazla tahmin eder) ve kateşin 12,9 ± 1,1 (C = 11, yaklaşık 2,4 kata kadar düşük tahmin eder) verir; ortak uydurma yaklaşık 10,2 verir. Diğer fenoliklerde yaklaşık 3 kata kadar hata beklenmelidir; ölçülmüş veri varsa C'yi uydurun.

**Çözünenin hâli.** Kübik terim kristal katılara uydurulmuştur; bunların çözünürlüğü kısmen erime (füzyon) katkısı nedeniyle dik biçimde artar. *T*₀'da sıvı olan çözünenlerin (alkilbenzenler, alkanlar, limonen ve *p*-simen gibi terpen hidrokarbonları, karvon, 1,8-sineol, öjenol ...) çözünürlüğü çok daha az artar: C = 15 ile ölçülmüş sıvı çözünürlükleri 100 °C'de yaklaşık 3–5 kat, 150 °C'de 7–9 kat ve 200 °C'de 25–100 kat fazla tahmin edilir (Mathis ve ark. 2004; Miller & Hawthorne 2000a, 2000b) ve minimum su/besleme oranı aynı oranda düşük tahmin edilir. Çözünenin hâli olarak **Sıvı**'yı seçin: bu durumda C = 0 alınır, yani ln *x*(*T*) = (*T*₀/*T*) ln *x*₀ (Yabalak ve ark. 2023'ün Miller ve ark. 1998 için verdiği basit tahmin); bu, aynı verileri yaklaşık 1,2–3,6 kat (tetraetilkalay için 4,9 kat) fazla tahmin eder. Daha iyisi C'yi ölçülmüş noktalara uydurmaktır: Mathis ve ark. alkilbenzenleri C ≈ −4 verir. Sıvı bir çözünen C > 0 ile kullanıldığında bir not gösterilir. Derlemedeki iki başka sınıf denklemi dahil edilmemiştir: Mathis ve ark. sıvı organikler modeli (derlemenin 11. denklemi), basılı hâliyle *T*₀'da *x*₀'ı vermez; Kayan ve ark. organik asit denklemi (12. denklem), basılı hâliyle birlikte verilen benzoik asit verilerini yeniden üretmez; özgün makaleler denetlenemedi.

Sonuçlar mol kesri, kg su başına gram (*w* = 1000·(*M*/*M*w)·*x*/(1 − *x*)) ve g/L (*T* sıcaklığındaki litre su başına; yoğunluk IAPWS-95'ten) olarak verilir. g/L veya mg/L cinsinden ortam çözünürlüğü de aynı şekilde dönüştürülür (molar kütle gerekir); **g/kg su** cinsinden bir değer yoğunluk gerektirmez. Sıcak su için literatürdeki g/L değerleri çoğu zaman *T*'deki çözeltiye değil, ortam sıcaklığındaki su hacmine göredir: Srinivas ve ark. (2010), 142,7 °C'de gallik asit için 2870 g/L'ye kadar bildirir; bu, hiçbir çözeltinin içeremeyeceği kadar fazladır. Kg su başına okunduğunda bu, Yabalak ve ark. (2023) tablosundaki *x* = 0,233 değerini verir; *T*'deki litre su başına okunduğunda yaklaşık %6 daha fazla verir. Bu tür verileri g/kg su olarak girin. Beslemedeki çözünen içeriği (mg/g) girildiğinde **minimum su/besleme oranı** S/F = içerik/çözünürlük (kg besleme başına kg su), çözünenin tamamını doygunlukta çözebilecek en az su miktarıdır: çözünürlükle sınırlı bir ekstraksiyon için alt sınır.

**C'nin uydurulması.** Sıcak suda ölçülen çözünürlükleri (sıcaklık ve ortam değeriyle aynı birimde çözünürlük) girin ve *C'yi uydur* düğmesine basın; ortam çözünürlüğünü de uydurmak için kutuyu işaretleyin. Her iki korelasyon da ln *x*₀ ve *C*'de doğrusal olduğundan uydurma, ln *x* üzerinde doğrusal en küçük kareler regresyonudur. Ortam çözünürlüğü sabit tutulduğunda *T*₀'daki bir nokta C hakkında bilgi taşımaz.

**Örnekler.** *Örnek Yükle*, ortam değerini, korelasyonu, verileri kapsayan bir sıcaklık aralığını ve (krizen dışında) *C'yi uydur* için ölçülmüş noktaları ayarlar; kaynak tablonun altında ve sonuçlarla birlikte gösterilir. Noktalar, makaleler için NIST TRC ThermoML arşivine yüklenmiş kayıtlardan alınmıştır (makalelerin kendi tabloları görülmedi). Bu noktalar, başka kristal aromatikler (Karásek ve ark. 2006, 2009) ve Mathis ve ark. (2004) sıvı alkilbenzenleriyle birlikte pakette *extdata/examples/swe_water_solubility_measured.csv* dosyasında yer alır.

- **Antrasen**: 25 °C'de *x*₀ = 8,1·10⁻⁹ (Miller ve ark. 1998, Yabalak ve ark. 2023'teki gibi) ve 40–210 °C ile 3,9–7,7 MPa'da ölçülmüş 10 mol kesri (Karásek, Planeta & Roth 2006). *C'yi uydur* 14,4 ± 1,0 verir (yayımlanmış değer 15).
- **Gallik asit, protokateşuik asit, (+)-kateşin**: Srinivas ve ark. (2010) çözünürlükleri, 25,6–142,7 °C (*T*₀ = 298,75 K); su başına g/L olarak arşivlenmiştir ve g/kg su olarak yüklenir. *C'yi uydur* 11,1, 6,5 ve 12,9 verir.
- **Krizen**: yalnızca ortam değeri (Miller ve ark. 1998, Yabalak ve ark. 2023 üzerinden). Burada ölçülmüş bir tablo yoktur; derleme yalnızca 298–498 K aralığının uç değerlerini, üst değerin sıcaklığını belirtmeden verir.

**Uygulanabilirlik.** Korelasyonlar saf sudaki nötr çözünenleri tanımlar. İyonlaşabilen asitler ve bazlar (pH'a bağlı), glikozitler ve şekerler dayanaklarının dışındadır; 498 K (Miller), 416 K (Srinivas) veya sıvı çözünenler için 473 K üzerindeki değerler ekstrapolasyondur ve bu durumlar işaretlenir. Sıcaklıkla çözünürlük artar ama bozunma da artar: çözünürlüğü çalışma penceresi ve şiddet faktörüyle birlikte değerlendirin.

### Kaynaklar

Hawthorne, S.B. ve ark. (2002), iki bölgeli desorpsiyon modeli (İki Bölgeli Desorpsiyon yardımına bakın). Uematsu, M., Franck, E.U. (1980), *J. Phys. Chem. Ref. Data* 9, 1291–1306. Bandura, A.V., Lvov, S.N. (2006), *J. Phys. Chem. Ref. Data* 35, 15–30. Hansen, C.M. (2007), *Hansen Solubility Parameters: A User's Handbook*, 2nd ed., CRC Press.

Overend, R.P., Chornet, E. (1987), *Phil. Trans. R. Soc. Lond. A* 321, 523–536. Chum, H.L., Johnson, D.K., Black, S.K., Overend, R.P. (1990), *Appl. Biochem. Biotechnol.* 24–25, 1–14. Pedersen, M., Meyer, A.S. (2010), *New Biotechnol.* 27, 739–750. Ruiz, H.A. ve ark. (2021), *Bioresour. Technol.* 342, 125961. Miller, D.J., Hawthorne, S.B., Gizir, A.M., Clifford, A.A. (1998), *J. Chem. Eng. Data* 43, 1043–1047. Miller, D.J., Hawthorne, S.B. (2000a), *J. Chem. Eng. Data* 45, 78–81. Miller, D.J., Hawthorne, S.B. (2000b), *J. Chem. Eng. Data* 45, 315–318. Mathis, J., Gizir, A.M., Yang, Y. (2004), *J. Chem. Eng. Data* 49, 1269–1272. Karásek, P., Planeta, J., Roth, M. (2006), *J. Chem. Eng. Data* 51, 616–622; (2009), *J. Chem. Eng. Data* 54, 1457–1461. Srinivas, K., King, J.W., Howard, L.R., Monrad, J.K. (2010), *J. Chem. Eng. Data* 55, 3101–3108. Yabalak, E., Akay, S., Kayan, B., Gizir, A.M., Yang, Y. (2023), *Molecules* 28, 1000.

Alonso-Riaño, P., Ramos, C., Trigueros, E., Beltrán, S., Sanz, M.T. (2023), *Ind. Crops Prod.* 191, 115927. Duba, K.S. (2015), *Supercritical Technologies for the Valorization of Wine Industry By-Products*, PhD thesis, University of Trento.
