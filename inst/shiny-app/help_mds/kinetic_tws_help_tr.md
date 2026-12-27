## İki Bölgeli Kinetik Desorpsiyon (TWS) Modeli

TWS modeli, subkritik su ekstraksiyonu (SWE) kinetiğini tanımlamak için yaygın olarak kullanılan ampirik bir iki bölgeli birinci derece desorpsiyon modelidir. İlk olarak topraktan PAH ekstraksiyonu için geliştirilmiş (**Hawthorne et al., 2000**), daha sonra bitki ekstraktları için **Kim and Lim (2020)**, **Abidin et al. (2024)** ve birçok başka yazar tarafından uyarlanmıştır.

### Model Denklemi

*t* zamanında toplanan ekstraktın maksimum miktara oranı olan fraksiyon verimi:

$$e(t) = 1 - F \cdot e^{-k_1 t} - (1 - F) \cdot e^{-k_2 t}$$

Model iki paralel mekanizmayı tanımlar. **Hızlı bölge** *F* fraksiyonunu *k*₁ hız sabitiyle, **yavaş bölge** (1 − *F*) fraksiyonunu *k*₂ hız sabitiyle salar. Tipik olarak *k*₁ ≫ *k*₂.

### Parametreler

**Model tarafından uydurulur:** *k*₁ — hızlı desorpsiyon hız sabiti (dak⁻¹), kolay erişilebilir bileşiklerin hızlı salınımı. *k*₂ — yavaş desorpsiyon hız sabiti (dak⁻¹), matrise bağlı bileşiklerin kademeli salınımı. *F* — kolay desorbe edilen çözünen fraksiyonu (0–1), isteğe bağlı olarak uydurulur veya sabit değer olarak ayarlanır.

**Kullanıcı tarafından belirlenir:** *c*₀ — yanıt birimlerinde maksimum verim. *m*ᵢₙ — yüklenen ham madde kütlesi (g). *P* — ekstraksiyon basıncı (bar). *T* — ekstraksiyon sıcaklığı (°C).

### Optimizasyon Yöntemleri

**Global** (önerilen) — çoklu rastgele başlangıç noktalarıyla geniş kapsamlı arama. **Sağlam** — daha yavaş ama gürültülü veriler ve aykırı değerlerle daha iyi başa çıkar.

### Suyun yataktaki kalma süresi

İsteğe bağlı **yatak hacmi** (mL; tamamen doluysa hücre hacmi) ve **yatak gözenekliliği** (İşlem Parametreleri; boşsa 0,4 kabul edilir), model parametrelerinin altında gösterilen suyun yataktaki kalma süresini verir:

$$\tau = \frac{\varepsilon \, V_{bed} \, \rho_w}{Q}$$

Burada *Q* uydurmadaki ortalama su kütle debisi, *ρ*w ise ekstraksiyon basıncı ve sıcaklığındaki su yoğunluğudur (IAPWS-95; girilmişse Çözücü Yoğunluğu). Yatakta açığa çıkan çözünenler kabı terk etmeden önce yaklaşık *τ* süresince ekstraksiyon sıcaklığında kalır; bu nedenle sürekli akışlı SWE'de *τ*, bozunma yarı ömürlerine kıyasla kısa olmalıdır. Yatak verileri yalnızca bilgi amaçlıdır ve uydurmayı değiştirmez.

### Örnek veri

**Örnek Yükle**, Pinot Nero üzüm kabuklarından 80, 100 ve 120 °C'de elde edilen toplam polifenol eğrilerini yükler (`swex$duba1`; **Duba, 2015**; **Duba et al., 2015**). Denemeler 10 MPa ve 2 mL/dk'da, 2 g kabukla yapılmıştır. Kaynağın diğer parametreleri modülün varsayılan değerleridir: *c*₀ = 77 mg GAE/g (‰ olarak girilir; mg/g'a eşittir), *F* = 0,24 (sabit), *m*ᵢₙ = 2 g ve *T* = 100 °C; Örnek Yükle bunların hepsini ayarlar (*F* sabit) ve sıcaklıkla eşleşen `Yield_100C` sütununu seçer. Örnek yüklendiğinde **Basınç** 100 bar, **Yatak hacmi** 100 mL olarak ayarlanır, çünkü 100 mL'lik ekstraktör tamamen doldurulmuştur (cam boncuklar, ardından numune, ardından yine cam boncuklar). Kaynakta gözeneklilik verilmediğinden yatak gözenekliliği boş bırakılır (0,4 kabul edilir) ve kalma süresi her sıcaklıkta *τ* = 0,4 × 100 mL / 2 mL/dk = 20 dk olur. Debi 25 °C'de ölçüldüyse (Akış Parametreleri altındaki debi ölçüm sıcaklığı), sıcak su genleşir ve 100 °C'de *τ* = 19,2 dk olur. 2 g kabuk kabın ortasında ince bir tabaka oluşturduğundan 20 dk, suyun tüm ısıtılmış kaptaki kalma süresidir, yani bir üst sınırdır: numune tabakasında açığa çıkan çözünenler kabı bunun yaklaşık yarısı kadar sürede terk eder.

### Kaynaklar

**Abidin, Z.Z., Samadi, M., Awang Biak, D.R., Yunus, R.** (2024), 'Mathematical Modelling Of Extraction Of Oil From *Aquilaria Malacenssis* Wood Employing Subcritical Conditions', *Journal of Applied Science and Engineering* **27** (12), pp. 3725-3738. [DOI](https://doi.org/10.6180/jase.202412_27(12).0012)

**Anekpankul, T., Goto, M., Sasaki, M., Pavasant, P., Shotipruk, A.** (2007), 'Extraction of anti-cancer damnacanthal from roots of *Morinda citrifolia* by subcritical water', *Separation and Purification Technology* **55**, pp. 343-349. [DOI](http://dx.doi.org/10.1016/j.seppur.2007.01.004)

**Duba, K.S.** (2015), *Supercritical Technologies for the Valorization of Wine Industry By-Products*, PhD thesis, University of Trento, Trento, Italy (Chapter 6).

**Duba, K.S., Casazza, A.A., Ben Mohamed, H., Perego, P., Fiori, L.** (2015), 'Extraction of polyphenols from grape skins and defatted grape seeds using subcritical water: Experiments and modeling', *Food and Bioproducts Processing* **94**, pp. 29-38. [DOI](https://doi.org/10.1016/j.fbp.2015.01.001)

**Hawthorne, S.B., Grabanski, C.B., Martin, E., Miller, D.J.** (2000), *Journal of Chromatography A* **892**, pp. 421-433. [DOI](https://doi.org/10.1016/S0021-9673(00)00091-1)

**Jamaludin, R., Kim, D.-S., Salleh, L.M., Lim, S.-B.** (2021), *Foods* **10** (10), article 2260. [DOI](https://doi.org/10.3390/foods10102260)

**Kim, D.-S., Lim, S.-B.** (2020), 'Kinetic study of subcritical water extraction of flavonoids from citrus unshiu peel', *Separation and Purification Technology* **250**, article 117259. [DOI](https://doi.org/10.1016/j.seppur.2020.117259)

**Pereira, D.T.V., Tarone, A.G., Cazarin, C.B.B., Barbero, G.F., Martinez, J.** (2019), *Journal of Food Engineering* **240**, pp. 105-113. [DOI](https://doi.org/10.1016/j.jfoodeng.2018.07.019)
