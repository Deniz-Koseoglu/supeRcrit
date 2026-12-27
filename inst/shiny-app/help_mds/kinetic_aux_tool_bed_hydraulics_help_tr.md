## Yatak Hidroliği

Çözücünün öğütülmüş hammaddeden oluşan dolgu yatağından nasıl aktığını kontrol eder: yüzeysel hız, Reynolds sayısı, **çözücü kalma süresi**, **basınç düşüşü** (Ergun denklemi), yatak boyunca çözücü **yoğunluk düşüşü** ve yatağın **kalkıp kalkmadığı** (yukarı akış) ya da **sıkışıp sıkışmadığı** (aşağı akış). Süperkritik CO₂, CO₂ + etanol ve sıvı (subkritik) su için kullanılabilir.

### Girdiler

- **Akışkan**, giriş **basıncı** ve **sıcaklık**: CO₂ yoğunluğu Span-Wagner'den, viskozitesi Fenghour vd. (1998)'den; CO₂ + etanol karışım kurallarıyla; su yoğunluğu IAPWS-95'ten, viskozitesi IAPWS 2008'den (yalnızca sıvı).
- Tek bir yataktan geçen CO₂ (veya su) **kütle debisi**; yardımcı çözücü kullanıldığında etanol buna eklenir.
- **Yatak geometrisi**: iç çap + yatak uzunluğu, yatak hacmi + L/D veya şarj kütlesi + iç çap + yatak yoğunluğu.
- **Yatak gözenekliliği** *ε*b: Ergun denkleminde kullanılan **parçacıklar arası** gözeneklilik. Yatak yoğunluğu ve parçacık yoğunluğundan hesaplanması için boş bırakın.
- **Parçacık yoğunluğu** *ρ*p: **zarf** yoğunluğu (iç gözenekler dahil parçacık hacmi başına kuru parçacık kütlesi). Helyum piknometresiyle ölçülen gerçek yoğunluk değildir.
- **Gerçek yoğunluk** *ρ*s (isteğe bağlı): **gerçek** (iskelet) yoğunluk, örneğin SFE ölçek büyütme çalışmalarında bildirildiği gibi helyum piknometresiyle (Prado vd. 2011, 2012).
- **Parçacık gözenekleri**: *Açık* (varsayılan; öğütülmüş bitki materyali): gözenekler çözücüyle dolar ve kaldırma kuvveti düşülmüş yatak ağırlığı katı yoğunluğundan hesaplanır. *Kapalı*: girilen parçacık yoğunluğu olduğu gibi kullanılır (çözücüyle dolu etkin yoğunluk veya kapalı gözenekler); del Valle et al. (2019) örneği bunu kullanır. Seçim sonuç tablosunda ve dışa aktarımlarda yer alır.
- **Parçacık boyutu** *d*p (hacim eşdeğeri veya elek çapı), **küresellik** *φ* (küreler için 1) ve **akış yönü**. Öğütülmüş bitkisel materyalin küreselliği SFE literatüründe tablolanmamıştır, bu nedenle 1'in altındaki değerler tahmindir; 1 en düşük basınç düşüşünü verir. Sauter (yüzey-hacim) ortalama çapı için *φ* = 1 kullanın, çünkü bu çap parçacık şeklini zaten içerir.

### Yoğunluklar ve gözeneklilikler

Yığın (yatak) yoğunluğu *ρ*b, zarf yoğunluğu *ρ*p ve gerçek yoğunluk *ρ*s; parçacıklar arası gözenekliliği, parçacık gözenekliliğini ve yatak ile parçacıkların toplam gözenekliliğini verir (del Valle vd. 2011, Denk. 17.23–17.24):

$$\varepsilon_b = 1 - \frac{\rho_b}{\rho_p}, \qquad \varepsilon_p = 1 - \frac{\rho_p}{\rho_s}, \qquad \varepsilon = 1 - \frac{\rho_b}{\rho_s}, \qquad \varepsilon_p = \frac{\varepsilon - \varepsilon_b}{1 - \varepsilon_b}$$

SFE makaleleri genellikle gerçek yoğunluğu ve **toplam** gözenekliliği bildirir (Prado vd. 2011, 2012). Ergun denklemi daha küçük olan **parçacıklar arası** gözenekliliğe ihtiyaç duyar (rastgele dizilmiş küreler için yaklaşık 0,36). Yalnızca yatak ve gerçek yoğunluk girilirse onun yerine toplam gözeneklilik kullanılır: bu bir üst sınırdır, bu nedenle basınç düşüşü ve sürükleme / yatak ağırlığı oranı alt sınır, yatak kalkma debisi ise üst sınır olur (bir not bunu belirtir). Gözeneklilik, yatak yoğunluğu ve parçacık yoğunluğunun üçü de girilip birbirini tutmadığında uyarı verilir.

### Denklemler

Toplam çözücü kütle debisi *Q*, girişteki yoğunluk *ρ* ve viskozite *μ*, kesit alanı *A* ve yatak uzunluğu *L* ile:

$$u = \frac{Q}{\rho A}, \qquad \tau = \frac{\varepsilon_h A L \rho}{Q}, \qquad Re = \frac{\rho u d_p}{\mu}, \qquad Re_m = \frac{\rho u \phi d_p}{\mu (1-\varepsilon_b)}$$

Kalma süresi, çözücüyle dolu boşluk oranı *ε*h ile hesaplanır: gerçek yoğunluk girilmişse toplam gözeneklilik (çözücü parçacıkların açık gözeneklerini de doldurur; Prado vd. 2011, 2012'nin tanımı), aksi halde *ε*b.

$$\frac{\Delta P}{L} = 150\,\frac{\mu u (1-\varepsilon_b)^2}{\varepsilon_b^3 (\phi d_p)^2} + 1.75\,\frac{\rho u^2 (1-\varepsilon_b)}{\varepsilon_b^3 \phi d_p} \qquad \text{(Ergun, 1952)}$$

*ΔP* sürtünme kaynaklı basınç düşüşüdür. Hidrostatik basınç *ρgL* sürükleme değildir, ancak yerel basıncı değiştirir; bu nedenle **çıkış basıncı** yukarı akışta (çıkış üstte) *P*giriş − *ΔP* − *ρgL*, aşağı akışta (çıkış altta) *P*giriş − *ΔP* + *ρgL*'dir. Çıkış yoğunluğu ve yoğunluk düşüşü bu çıkış basıncında aynı hal denklemiyle hesaplanır.

Sürtünme gradyanı, yatağın birim hacim başına kaldırma kuvveti düşülmüş ağırlığına *W* eşit olduğunda yatak kalkmanın eşiğindedir (Kunii & Levenspiel, 1991; Lack & Seidlitz, 1993 ıslak çay yatakları için aynı kuralı verir). Bitkisel parçacıkların açık gözenekleri çözücüyle dolar, bu nedenle kaldırma kuvveti yalnızca iskelete etki eder:

$$W = (1-\varepsilon)(\rho_s - \rho)\, g = \rho_b \left(1 - \frac{\rho}{\rho_s}\right) g \qquad \text{(gerçek yoğunluk girilmiş)}$$

Gerçek yoğunluk yoksa *W* = (1 − *ε*b)(*ρ*p − *ρ*) *g* kullanılır. Bu ifade gözeneklerdeki çözücüyü hesaba katmaz, bu nedenle *W* düşük çıkar ve sürükleme / yatak ağırlığı oranı bir üst sınırdır (bir not bunu belirtir). Bu durumda parçacık yoğunluğu çözücü yoğunluğundan yüksek değilse yatak ağırlığı belirlenemez: gerçek yoğunluğu girin.

**Sürükleme / yatak ağırlığı** oranı, sürtünme gradyanının *W*'ye bölümüdür. **Yukarı akışta** oran 1'e ulaştığında yatak kalkar (akışkanlaşır) veya üst frite bastırılır; bunun gerçekleştiği debi tabloda verilir. **Aşağı akışta** sürükleme ağırlığa eklenir: yatağın alt kısmı kaldırma kuvveti düşülmüş ağırlığının (1 + oran) katını taşır. Oran 1'den itibaren verilen sıkışma uyarısı doğrulanmış bir kriter değil, sezgisel bir eşiktir; Lack & Seidlitz (1993), derin ıslak çay yataklarında topaklanma ve sıkışma bildirir ve yatak yüksekliğini 1–2 m ile sınırlar. Yatak, ancak gerçek yoğunluk çözücü yoğunluğundan yüksek değilse tutulmadıkça yüzer.

### Sonuçlar

- **Tablo**: akışkan özellikleri, yatak verileri (girilmişse gerçek yoğunluk ve toplam gözeneklilik ile), hızlar, Reynolds sayıları, kalma süresi, basınç gradyanı ve düşüşü (giriş basıncının yüzdesi ve viskoz payı olarak da), çıkış basıncı ve yoğunluğu (hidrostatik basınç dahil), yoğunluk düşüşü, hidrostatik basınç (*ρgL*), sürükleme / yatak ağırlığı oranı ve yukarı akışta yatak kalkma debisi.
- **Uyarılar**: yatak kalkması veya kalkmaya yakınlık (kalkma gradyanının %80'inden itibaren), sıkışma, giriş basıncının %2'sini aşan basınç düşüşü, %1'i aşan yoğunluk düşüşü, çıkışta suyun ani buharlaşması veya sıvı CO₂'nin kaynaması, 1000'i aşan Ergun Reynolds sayısı, birbiriyle uyuşmayan gözeneklilik ve yoğunluklar. **Notlar** gözeneklilik ve yatak ağırlığının neye göre hesaplandığını açıklar.
- **Grafik**: debiye karşı basınç düşüşü (yaklaşık iki kat çalışma debisine veya 1,25 × kalkma debisine kadar), kalkma sınırı (kesikli çizgi) ve çalışma noktası (turuncu). Tablo ve eğri CSV, grafik PDF olarak dışa aktarılabilir.

### Örnekler

**Örnek Yükle** doğrulanmış varsayılan örneği yükler; yanındaki ok her iki örneği sunar.

- **Prado vd. (2011), karanfil pilot denemesi PS1** (Tablo 1, tüm girdiler yayımlanmış): 5,15 L kapta 670 kg/m³ yatak yoğunluğunda 3,434 kg öğütülmüş karanfil (yatak L/D 5,94), gerçek yoğunluk 1389 kg/m³ (helyum piknometresi), parçacık boyutu 0,884 mm, 15 MPa ve 313 K, 1,45 × 10⁻³ kg/s (5,22 kg/sa) CO₂. **Kontrol:** makale çözücü kalma süresini 24 dk olarak verir; bu araç 23,8 dk verir (toplam gözeneklilik 0,518). Parçacıklar arası gözeneklilik ve akış yönü bildirilmediğinden toplam gözeneklilik kullanılır (basınç düşüşü alt sınırdır) ve aşağı akış varsayılır; her iki durumda da basınç düşüşü ihmal edilebilir düzeydedir ve yatak kalkmaktan çok uzaktır.
- **del Valle vd. (2019), endüstriyel narenciye kabuğu yatağı** (doğrulama değil, tutarlılık kontrolü): 10 MPa ve 50 °C'de 3,6 m yatak, 0,5 mm parçacıklar, gözeneklilik 0,30, yukarı akışta, makalenin akışkanlaşma başlangıcında olduğunu belirttiği yayımlanmış 4,54 kg/(s·m²) CO₂ akısıyla. 1,128 m çap, 1 m² kesite karşılık gelir (alan başına normalizasyon, 16 344 kg/sa); basınç düşüşü, yoğunluk düşüşü ve oran buna bağlı değildir. Parçacık yoğunluğu **makalede verilmemiştir**: 1625 kg/m³, bu akı minimum akışkanlaşma akısı olacak şekilde (oran 1,00) geriye doğru hesaplanmıştır. Yaklaşık 0,31 bar basınç düşüşü yayımlanmış bir değer değil, bu aracın Ergun değeridir. Hidrostatik basınçla birlikte çıkış yoğunluğu girişten yaklaşık %1,4 daha düşüktür.

### Notlar

Basınç düşüşü giriş özellikleriyle hesaplanır; yoğunluk düşüşü büyüdükçe doğruluk azalır. Ergun sabitleri (150 ve 1,75) rijit parçacıklar için belirlenmiştir. Nemli, sıkışabilir veya topaklanan bitkisel materyal yataklarında gradyanlar daha yüksek olabilir: Lack & Seidlitz (1993), endüstriyel ıslak çay yataklarında standart korelasyonlarla hesaplanandan daha yüksek gradyanlar bulmuştur ve küresel olmayan ortamlar için uydurulmuş sabitler geniş bir aralıkta değişir (Olatunde & Fasina, 2019). Bu tür yataklarda basınç düşüşünü düşük çıkabilecek bir tahmin, yatak kalkma debisini ise bir üst sınır olarak değerlendirin: kalkmaya yakınlık eşiğinin altında çalışın veya gradyanı ölçün. Endüstriyel ekstraktörler genellikle üst frit veya sepetle yukarı akışta çalıştırılır (ince parçacıkları akışkanlaştırmak ve sıkışmayı önlemek için; del Valle vd. 2011; Lack & Seidlitz 1993); laboratuvar çalışmalarında aşağı akış biberi daha hızlı ekstrakte etmiştir (Sovová vd. 1995). Düşük basınçta (yaklaşık 9–12 MPa) CO₂ yoğunluğu basınca çok duyarlıdır: del Valle vd. (2019), 10 MPa'da, 0,5 mm parçacıklı ve 0,30 gözenekli 3,6 m'lik narenciye kabuğu yatağının izobarik yatağa göre yaklaşık 1,8 kat daha yavaş ekstrakte edildiğini hesaplamıştır. Sürünme akışında (*Re*m < 1) Carman-Kozeny sabiti 180, Ergun'un 150 sabitinden yaklaşık %20 daha yüksek basınç düşüşü verir. Duvar etkileri, yatak sıkışması, şişme ve kanallanma modellenmez.

### Kaynaklar

**Ergun, S.** (1952), 'Fluid flow through packed columns', *Chemical Engineering Progress* **48** (2), pp. 89-94.

**Kunii, D., Levenspiel, O.** (1991), *Fluidization Engineering*, 2nd ed., Butterworth-Heinemann, chapter 3.

**del Valle, J.M., de la Fuente, J.C., Uquiche, E., Zetzl, C., Brunner, G.** (2011), 'Mass transfer and equilibrium parameters on high-pressure CO₂ extraction of plant essential oils', in Aguilera, J.M. et al. (eds.), *Food Engineering Interfaces*, Springer, New York, pp. 393-470 (Eqs. 17.23-17.24, pp. 434-436; upflow in industry, p. 427). [DOI](https://doi.org/10.1007/978-1-4419-7475-4_17)

**Prado, J.M., Prado, G.H.C., Meireles, M.A.A.** (2011), 'Scale-up study of supercritical fluid extraction process for clove and sugarcane residue', *The Journal of Supercritical Fluids* **56** (3), pp. 231-237 (Table 1, p. 233). [DOI](https://doi.org/10.1016/j.supflu.2010.10.036)

**Prado, J.M., Dalmolin, I., Carareto, N.D.D., Basso, R.C., Meirelles, A.J.A., Oliveira, J.V., Batista, E.A.C., Meireles, M.A.A.** (2012), 'Supercritical fluid extraction of grape seed: Process scale-up, extract chemical composition and economic evaluation', *Journal of Food Engineering* **109** (2), pp. 249-257. [DOI](https://doi.org/10.1016/j.jfoodeng.2011.10.007)

**Lack, E., Seidlitz, H.** (1993), 'Commercial scale decaffeination of coffee and tea using supercritical CO₂', in King, M.B., Bott, T.R. (eds.), *Extraction of Natural Products Using Near-Critical Solvents*, Blackie Academic & Professional, Glasgow, pp. 101-139 (pp. 121, 132-134).

**Olatunde, G., Fasina, O.** (2019), 'Modified Ergun equation for airflow through packed bed of loblolly pine grinds', *KONA Powder and Particle Journal* **36**, pp. 232-240. [DOI](https://doi.org/10.14356/kona.2019003)

**Sovová, H., Jež, J., Bártlová, M., Šťastová, J.** (1995), 'Supercritical carbon dioxide extraction of black pepper', *The Journal of Supercritical Fluids* **8** (4), pp. 295-301. [DOI](https://doi.org/10.1016/0896-8446(95)90004-7)

**del Valle, J.M., Calderón, D., Núñez, G.A.** (2019), 'Pressure drop may negatively impact supercritical CO₂ extraction of citrus peel essential oils in an industrial-size extraction vessel', *The Journal of Supercritical Fluids* **144**, pp. 108-121. [DOI](https://doi.org/10.1016/j.supflu.2018.09.005)

**Huber, M.L. et al.** (2009), 'New international formulation for the viscosity of H₂O', *Journal of Physical and Chemical Reference Data* **38**, pp. 101-125. [DOI](https://doi.org/10.1063/1.3088050)
