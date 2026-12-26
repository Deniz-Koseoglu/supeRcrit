## SFE Ölçek Büyütme

Bu araç, laboratuvar ölçeğindeki bir süperkritik CO₂ ekstraksiyonunu (kap geometrisi, yük, parçacık boyutu, CO₂ debisi, süre ve isteğe bağlı olarak ölçülen ekstraksiyon eğrisi) bir veya daha fazla endüstriyel ekstraktöre aktarır. Üç klasik ölçek büyütme kriteri için gereken CO₂ debisini, yüzeysel hızı, kalma süresini, çözücü/besleme oranını (S/F), beklenen ekstraksiyon süresini, geometrik ve hidrodinamik değişimleri ve pompa yeterliliğini raporlar.

### Ölçek büyütme büyüklükleri

*M* yük (kg), *Q* CO₂ kütle debisi (kg/sa), *A* kap kesit alanı, *L* yatak uzunluğu, *ε* yatak gözenekliliği ve *ρ* ekstraksiyon koşullarındaki çözücü yoğunluğu olmak üzere:

$$S/F = \frac{Q\,t}{M}, \qquad u = \frac{Q}{\rho A}, \qquad \tau = \frac{\varepsilon A L \rho}{Q}, \qquad Re = \frac{\rho u d_p}{\mu}$$

Kalma süresindeki *ε*, çözücüyle dolu boşluk oranıdır: gerçek yoğunluk girilmişse **toplam gözeneklilik** 1 − *ρ*b/*ρ*s (yatak artı açık parçacık gözenekleri; Prado vd. 2011, 2012'nin tanımı), aksi halde yatak gözenekliliği.

### Kriterler

- **Sabit S/F** — $Q_{ind} = (S/F)_{lab}\,M_{ind}/t_{ind}$ (hedef süre verilmedikçe endüstriyel süre laboratuvar süresine eşittir). Çözünürlük veya dış kütle transferi kontrollü yataklar için Prado ve ark. (2012) ve del Valle (2015) tarafından doğrulanmıştır: S/F'ye karşı çizildiğinde laboratuvar ve endüstriyel eğriler çakışır.
- **Sabit kalma süresi** — $Q_{ind} = Q_{lab}\,(\varepsilon V_b)_{ind}/(\varepsilon V_b)_{lab}$, yani birim yatak hacmi başına sabit kütle debisi (yatak yoğunluğu ölçekler arasında değiştiğinde de Melo ve ark., 2014 tarafından önerilir).
- **Sabit yüzeysel hız** — $Q_{ind} = Q_{lab}\,A_{ind}/A_{lab}$. Dış kütle transfer katsayısını korur ancak ekstraksiyon süresini yatak uzunluğuyla orantılı olarak uzatır.

Üç kriterin tümü özet tablosunda yan yana gösterilir; seçilen kriter vurgulanır ve göstergeleri, uyarıları ve ölçeklenmiş eğriyi belirler.

### Girdiler

- **Laboratuvar deneyi:** iç çap ile kap hacmi veya yüksekliği, yüklenen kütle, yatak yoğunluğu (boş = tamamen dolu kap), parçacık boyutu, CO₂ debisi, ekstraksiyon süresi, basınç, sıcaklık ve etanol yardımcı çözücü (% a/a). Yatak için **parçacıklar arası** gözenekliliği (Ergun denkleminde kullanılır) veya **parçacık (zarf) yoğunluğunu** (iç gözenekler dahil parçacık hacmi başına kuru parçacık kütlesi; gözeneklilik bu durumda 1 − yatak yoğunluğu / parçacık yoğunluğudur) ve isteğe bağlı olarak SFE ölçek büyütme çalışmalarında bildirildiği gibi helyum piknometresiyle ölçülen **gerçek yoğunluğu** girin. Gerçek yoğunluğu parçacık yoğunluğu alanına girmeyin: onunla 1 − yatak yoğunluğu / yoğunluk, yatak ve parçacıkların **toplam** gözenekliliğini verir (del Valle vd. 2011); bu değer parçacıklar arası gözeneklilikten büyüktür ve çok düşük bir Ergun basınç düşüşü verir. Yalnızca gerçek yoğunluk girilirse toplam gözeneklilik kalma süresi için ve üst sınır olarak Ergun denkleminde kullanılır (basınç düşüşü bu durumda alt sınırdır). Hiçbiri verilmezse 0,4 varsayılır; bu değer mutlak kalma süresini ve güçlü biçimde basınç ve yoğunluk düşüşünü belirler, bunlar da yalnızca gösterge niteliğindedir (yatak kalkma kontrolü yapılmaz).
- **Laboratuvar eğrisi (isteğe bağlı):** **yüklenen hammaddenin %'si** olarak kümülatif verim ile süre (dk). Tabloya yapıştırın, bir CSV/Excel dosyası yükleyin veya İki Bölgeli ya da Kırık ve Sağlam Hücreler modülünden en son gönderilen eğriyi alın (isteğe bağlı olarak yüklenen kütle, debi, basınç ve sıcaklığı da aktarın).
- **Endüstriyel ekstraktör:** hacim (+ isteğe bağlı H/D; aksi halde laboratuvar H/D'si korunur) veya çap ve yükseklik, paralel kap sayısı, kap başına yük ve yatak yoğunluğu (isteğe bağlı), maksimum pompa kapasitesi (tüm kaplar için toplam) ve S/F kriteri için hedef süre.
- **Kütle transferi:** temsili bir çözünenin formülü (Wilke-Chang ile difüzyon katsayısı) veya ölçülmüş bir D12, Sherwood korelasyonu ve isteğe bağlı olarak doğal konveksiyonlu (karma) korelasyon için çözünürlük.

### Çıktılar

- **Özet:** göstergeler, tüm kriterlerin tablosu ve uyarılar (H/D değişimi, hız değişimi, parçacık boyutu, pompa kapasitesi).
- **Ölçeklenmiş eğri:** laboratuvar eğrisi ve iki sınırda endüstriyel eğri — *S/F kontrollü* (aynı S/F'de aynı verim) ve *difüzyon kontrollü* (aynı sürede aynı verim) — ile pompa yetersizse maksimum pompa debisindeki eğri. **Maliyet Analizine Gönder** endüstriyel eğriyi (tesis debisi ve yükünde) Maliyet Analizi modülüne aktarır.
- **Akışkan ve kütle transferi:** çözücü yoğunluğu ve viskozitesi, D12 ve laboratuvar ile tesis için her korelasyonun *k*f, *Re*, *Sc*, *Sh* değerleri.

### Yatak hidroliği

Özetin her satırı için bir kaptaki dolgu yatağı hidrolik olarak da kontrol edilir (**Yatak hidroliği** bölümündeki girdiler: parçacık küreselliği *φ* ve akış yönü). Giriş özellikleriyle Ergun (1952) denklemi, yatak uzunluğu boyunca basınç gradyanını ve basınç düşüşünü verir:

$$\frac{\Delta P}{L} = 150\,\frac{\mu u (1-\varepsilon)^2}{\varepsilon^3 (\phi d_p)^2} + 1.75\,\frac{\rho u^2 (1-\varepsilon)}{\varepsilon^3 \phi d_p}$$

Burada *ε* parçacıklar arası gözenekliliktir. Tabloya basınç düşüşü, basınç gradyanı, yatak boyunca çözücü yoğunluk düşüşü ve sürtünme gradyanının yatağın kaldırma kuvveti düşülmüş ağırlığına *W* oranı eklenir. Yoğunluk düşüşü, hidrostatik basıncı *ρgL* içeren çıkış basıncında hesaplanır: yukarı akışta üstteki çıkışta daha düşük, aşağı akışta alttaki çıkışta daha yüksek (basınç düşüşünün kendisi yalnızca sürtünmeyi içerir). Gerçek yoğunluk girilmişse açık parçacık gözenekleri çözücüyle doludur ve $W = \rho_b(1-\rho/\rho_s)\,g$; aksi halde parçacık (zarf) yoğunluğu veya onun yatak yoğunluğu / (1 − *ε*) tahmini ile $W = (1-\varepsilon)(\rho_p-\rho)\,g$ kullanılır; bu, gözeneklerdeki çözücüyü ihmal eder (*W* için alt sınır). Varsayılan 0,4 gözeneklilikle oran hesaplanmaz. **Yukarı akışta** oran 1'e ulaştığında yatak kalkar (akışkanlaşır) ve kap başına yatak kalkma debisi gösterilir; **aşağı akışta** sürükleme yatak ağırlığına eklenir (oran 1'den itibaren verilen sıkışma uyarısı sezgisel bir eşiktir). Endüstriyel ekstraktörler genellikle üst frit veya sepetle yukarı akışta çalıştırılır (del Valle vd. 2011; Lack & Seidlitz 1993). Ergun sabitleri rijit parçacıklar için belirlenmiştir: nemli, sıkışabilir veya topaklanan bitkisel yataklarda gradyanlar daha yüksek olabilir (Lack & Seidlitz 1993), bu nedenle basınç düşüşünü düşük çıkabilecek bir tahmin, yatak kalkma debisini ise üst sınır olarak değerlendirin. Yatak kalkması, sıkışma, basıncın %2'sini aşan basınç düşüşü veya %1'i aşan yoğunluk düşüşü için uyarı verilir: düşük basınçta yüksek endüstriyel yataklar, izobarik laboratuvar yatağından belirgin şekilde daha yavaş ekstrakte edilir (del Valle vd. 2019: 10 MPa'da 3,6 m'lik narenciye kabuğu yatağı için yaklaşık 1,8 kat daha uzun). Her satırın **çözücü kalma süresi** özet tablosundadır. Debiye karşı basınç düşüşü eğrisini veren bağımsız hesaplayıcı **Kinetik Modelleme → Yardımcı Araçlar → Yatak Hidroliği** altındadır.

### Örnekler

**Örnek Yükle**, Dimic vd. (2021) kiraz çekirdeği denemesini yükler; yanındaki ok her iki örneği sunar.

- **Dimic vd. (2021)**: 0,129 L kapta (iç çap 37 mm) 130 g kiraz çekirdeği, 0,4 kg/sa CO₂, 350 bar / 70 °C, ölçülmüş ekstraksiyon eğrisiyle, 2 × 100 L'ye ölçeklendirilir. Yatak gözenekliliği 0,5 veri setindeki değerdir; parçacık veya gerçek yoğunluk mevcut değildir, bu nedenle parçacık yoğunluğu yalnızca tahmin edilir (yatak yoğunluğu / (1 − *ε*)). Bu ölçekte hidrolik herhangi bir uyarı vermez.
- **Prado vd. (2012), üzüm çekirdeği** (Tablo 1, doğrulama): 290 mL laboratuvar kabı (966 kg/m³ yatak yoğunluğunda 280 g, H/D 2,31, 300 dk boyunca 0,128 × 10⁻³ kg/s = 0,4608 kg/sa CO₂), 35 MPa ve 313 K'de 5,15 L pilot kaba (908 kg/m³'te 4,677 kg, H/D 5,94) ölçeklendirilir; parçacık boyutu 0,779 mm, gerçek yoğunluk 1408 kg/m³ (helyum piknometresi). 0,0543 m laboratuvar çapı hacim ve H/D'den türetilmiştir. **Kontrol:** sabit S/F kriteriyle pilot CO₂ debisi yayımlandığı gibi 7,70 kg/sa'dir (2,14 × 10⁻³ kg/s) ve laboratuvar kalma süresi makaledeki gibi 11 dk'dır. H/D ve hız uyarıları makalenin kendi geometri değişikliğini yansıtır. Makaledeki ekstraksiyon eğrileri yalnızca şekil olarak verildiğinden eğri yüklenmez.

### Varsayımlar

Her iki ölçekte de aynı parçacık boyutu, ön işlem, nem, sıcaklık, basınç ve akış yönü. Gerçek endüstriyel eğri genellikle S/F kontrollü ve difüzyon kontrollü sınırlar arasında yer alır. *k*f korelasyonları bir mertebe farklılık gösterebilir: mutlak değerler yerine oranlarını karşılaştırın.

### Kaynaklar

Prado, J.M., Dalmolin, I., Carareto, N.D.D., Basso, R.C., Meirelles, A.J.A., Oliveira, J.V., Batista, E.A.C., Meireles, M.A.A. (2012), *J. Food Eng.* **109**, 249-257.
Prado, J.M., Prado, G.H.C., Meireles, M.A.A. (2011), *J. Supercrit. Fluids* **56**, 231-237.
del Valle, J.M. (2015), *J. Supercrit. Fluids* **96**, 180-199.
del Valle, J.M., de la Fuente, J.C., Uquiche, E., Zetzl, C., Brunner, G. (2011), in Aguilera, J.M. et al. (eds.), *Food Engineering Interfaces*, Springer, New York, pp. 393-470.
Lack, E., Seidlitz, H. (1993), in King, M.B., Bott, T.R. (eds.), *Extraction of Natural Products Using Near-Critical Solvents*, Blackie, Glasgow, pp. 101-139.
Dimić, I., Pezo, L., Rakić, D., Teslić, N., Zeković, Z., Pavlić, B. (2021), *Foods* **10** (7), 1513, DOI 10.3390/foods10071513.
de Melo, M.M.R., Silvestre, A.J.D., Silva, C.M. (2014), *J. Supercrit. Fluids* **92**, 115-176.
Wakao, N., Kaguei, S. (1982), *Heat and Mass Transfer in Packed Beds*, Gordon and Breach.
Ergun, S. (1952), *Chem. Eng. Prog.* **48**, 89-94.
del Valle, J.M., Calderón, D., Núñez, G.A. (2019), *J. Supercrit. Fluids* **144**, 108-121.
