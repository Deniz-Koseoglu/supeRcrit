## Üretim Maliyeti (COM) Analizi

Bu modül, süperkritik akışkan ekstraksiyonu (SFE), karşı akımlı süperkritik ekstraksiyon (CC-SFE) veya subkritik su ekstraksiyonu (SWE) süreçleri için **Üretim Maliyetini (COM)** **Turton et al. (1998)** metodolojisine göre hesaplar.

### Proses Türleri

**SFE** — Katı ham maddeden kesikli süperkritik CO₂ ekstraksiyonu. Materyal bir kaba yüklenir, CO₂ sabit yataktan geçer ve ayrık ekstraksiyon döngüleri sayılır.

**CC-SFE** — Sıvı beslemeden karşı akımlı süperkritik CO₂ ekstraksiyonu. Besleme ve CO₂ zıt yönlerde sürekli akar. Ayrık döngü yoktur; aylık üretim sürekli çalışma saatlerinden hesaplanır.

**SWE** — Katı ham maddeden subkritik su ekstraksiyonu. SFE'ye benzer ancak ana çözücü olarak basınçlı su kullanır.

### COM Formülü

Turton et al. katsayıları etkinleştirildiğinde:

$$COM = 0.304 \times FCI + 2.73 \times COL + 1.23 \times (CRM + CUT)$$

Bu, FCI'nin sabit sermaye yatırımı (CAPEX) olduğu yıllık bir formüldür. 0,304 katsayısı amortismanı, bakımı ve sermayeyle ilgili diğer giderleri zaten içerir; bu nedenle aylık hesapta 0,304 × CAPEX / 12 kullanılır ve ayrıca girilen amortisman, bakım ve diğer sabit gider değerleri eklenmez.

Aksi takdirde COM, kullanıcı tanımlı katsayılarla tüm maliyet bileşenlerinin ağırlıklı toplamıdır.

### Hammadde Maliyeti (CRM)

Kesikli modlarda aylık ekstraksiyon döngü sayısı:

$$N_{ex} = \frac{W_{sh} \times W_{hr}}{(T_{ex} + T_{aux})/60} \times W_{days}$$

CC-SFE için aylık besleme hacmi: *M*<sub>feed</sub> = *F*<sub>feed</sub> × *T*<sub>monthly</sub> / 1000 (kg)

### Enerji Maliyeti (CUT)

Ana güç artı kurutma, öğütme ve buharlaştırma için yardımcı güç.

### İşçilik Maliyeti (COL)

$$COL = W_{sh} \times W_{pers} \times W_{pay}$$

### Ekonomik Göstergeler

$$SC = COM / Y_{month} \qquad GPr = (Y_{month} \times SP_{kg}) - COM$$

$$NPr = GPr \times (1 - taxrate) \qquad PBK = CAPEX / ((NPr + DEP) \times 12)$$

Burada *DEP*, COM içindeki aylık amortismandır; geri ödemenin nakit kâra göre hesaplanması için geri eklenir.

### Para birimi

**Para birimi** seçici (Hesaplama Modu) yalnızca girdi, tablo, grafik ve dışa aktarım etiketlerini değiştirir (USD, EUR, TRY, RUB, GBP, CNY veya herhangi bir 3 harfli kod). Tüm tutarlar bu para biriminde kabul edilir; dönüştürme yapılmaz.

Basınç ve sıcaklıklar, girdilerde, tablolarda ve dışa aktarımlarda **Ayarlar**'da seçilen birimlerle (bar, MPa, psi veya atm; °C, K veya °F) girilir ve gösterilir. Hesaplamalar her zaman bar ve °C ile yapılır; bu nedenle sonuçlar seçilen birimlere bağlı değildir.

### Yatırım

**Yatırım** sekmesi son hesaplamadan yıllık vergi sonrası nakit akışı oluşturur (*com_cashflow*): 0. yıl = −CAPEX − işletme sermayesi; ardından ciro − nakit maliyetler (amortisman hariç) − kurumlar vergisi; kapasiteye ulaşma, fiyat/maliyet artışı, işletme sermayesi ve hurda değeri dahil. **NBD**, **İVO**, basit ve **indirgenmiş geri ödeme** ile **kârlılık endeksi**, kümülatif indirgenmiş nakit akışı ve ekstraksiyon eğrisi için her ekstraksiyon süresindeki NBD gösterilir (varsayılan olarak en yüksek NBD'li süre seçilir).

$$NBD = \sum_{t=0}^{N} \frac{CF_t}{(1+r)^t}$$

**Kalıntı üzerinde ikinci aşama** paneli iki aşamalı biyorafineri hesaplar (*biorefinery_com*): 2. aşama (ör. subkritik su) 1. aşama kalıntısını ücretsiz olarak, kendi sermayesi, işçiliği ve yardımcı hizmetleri olan ayrı bir hat olarak işler.

### Duyarlılık ve Risk

**Tornado** (*com_sensitivity*): seçilen her girdi tek tek ±% değiştirilir; çubuklar NBD, özgül maliyet veya aylık kârdaki değişimi gösterir. **Monte Carlo** (*com_montecarlo*): en fazla 6 girdi düzgün, üçgen veya normal dağılımlardan çekilir (temel değerin ±%'si veya mutlak sınırlar); histogram, kümülatif dağılım, P(NBD > 0) ve yüzdelikler gösterilir. Fiyat, verim, ücret, CAPEX ve ana güç girdileri hızlı vektörel yolu kullanır (1000 çekiliş yaklaşık bir saniyede).

**Global duyarlılık** (*com_gsa*): seçilen tüm girdiler aynı anda değişir (temel değerlerinin ±%'si kadar düzgün olarak veya Monte Carlo dağılımlarıyla), böylece etkileşimler de hesaba katılır. **Morris taraması** *p* düzeyli bir ızgarada *r* rastgele tek-seferde-bir-girdi yörüngesi çalıştırır (*k* girdi için *r* × (*k* + 1) model değerlendirmesi) ve μ* (girdi aralığı üzerinde ortalama mutlak temel etki: genel etki), μ (yön) ve σ (doğrusal olmayan etkiler veya etkileşimler) verir. **Sobol indeksleri** (Saltelli 2010 birinci derece ve Jansen 1999 toplam etki tahmin edicileri, *N* × (*k* + 2) değerlendirme) çıktı varyansının her girdinin tek başına (S1) ve tüm etkileşimleriyle birlikte (ST) açıkladığı payı, %95 bootstrap aralıklarıyla verir:

$$S_i = \frac{V[E(Y|X_i)]}{V(Y)} \qquad S_{Ti} = \frac{E[V(Y|X_{\sim i})]}{V(Y)}$$

ST − S1 etkileşimleri ölçer; toplamsal bir modelde S1'lerin toplamı 1'dir. NBD, özgül maliyet ve aylık kâr aynı çalıştırmalardan elde edilir; gösterge seçicisi grafiği ve tabloyu değiştirir.

Morris ızgarasının düzey sayısı *p* çift olmalıdır (tipik olarak 4–8): adım Δ = *p*/[2(*p* − 1)] ancak o zaman ızgara noktalarına denk gelir ve her düzey eşit sıklıkta örneklenir (Morris 1991; Campolongo et al. 2007); tek bir değer yukarı yuvarlanır. Yörüngeler rastgele çekilir (Campolongo et al. 2007'nin optimize yörünge seçimi kullanılmaz), bu nedenle daha fazla yörünge daha iyi kapsama sağlar. Sobol örnekleri sözde rastgeledir (bootstrap aralıklarının gerektirdiği gibi bağımsız satırlar); yarı rastgele Sobol' dizileri daha hızlı yakınsar (Puy et al. 2022), bu nedenle dar aralıklar için daha büyük bir *N* kullanın. Birinci derece tahmin edici f(B)'yi örnek ortalamasına göre merkezler: böylece indeksler çıktının düzeyine (ör. özgül maliyet) bağlı olmaz; bunun bedeli indeks biriminde en fazla 1/(2*N*) kadar bir yanlılıktır. Küçük bir *N* ile S1'lerin toplamı 1'i aşabilir veya S1, örnekleme gürültüsü içinde ST'yi aşabilir.

### CAPEX tahmini ve tesis çizelgesi

**CAPEX tahmin et** (*capex_estimate*), referans bir endüstriyel SFE tesisini (2 × 400 L, 300 bar, 2006'da 1,65 milyon US$) altıda-onu kuralı, basınç faktörü, CEPCI endeksi ve Lang faktörü ile ölçekler — ABD doları cinsinden büyüklük mertebesi tahmini (−%30 / +%50). **Tesis çizelgesi** (*vessel_schedule*) birden çok ekstraktör için aylık parti sayısını ve yıllık kapasiteyi verir; kademeli tesiste etkin döngü hazırlık süresi τ − t (τ = max(t, (t + değişim)/N)) maliyet modelinin aynı parti sayısını saymasını sağlar.

### Enerji ve CO₂

**Enerji ve CO₂** sekmesi (*sfe_energy*), Span–Wagner özelliklerinden CO₂ geri dönüşümlü bir partinin enerji dengesini hesaplar (pompa veya kompresör, ısıtıcılar, ayırıcılar, kondenser, isteğe bağlı kurutma ve yardımcı çözücü buharlaştırma) ve seçilebilir şebeke emisyon faktörleri ve yakıtlarla kg ekstrakt başına kWh ve kg CO₂e verir. **Yardımcı hizmet güç girdisi olarak kullan** (*sfe_energy_to_cut*) sonucu ana güç, kurutma ve buharlaştırma güç girdilerine yazar.

**SWE** proseslerinde sekme subkritik su modelini (*swe_energy*) gösterir: yüksek basınç pompası, besleme–çıkış ısı geri kazanımlı su ısıtıcısı ve ekstrakt soğutucusu (IAPWS-95 su entalpileri), ardından sulu ekstraktın suyunun isteğe bağlı ters ozmoz, tek etkili, çok etkili (isteğe bağlı olarak termal buhar yeniden sıkıştırmalı, TVR) veya MVR buharlaştırma ve püskürtmeli ya da dondurarak kurutma ile uzaklaştırılması. Özgül enerjiler literatüre dayalı, düzenlenebilir varsayılanlardır (ters ozmoz 4–8 kWh/m³ permeat; etki başına buhar ekonomisi 0,75–0,95 kg/kg, yani üç etkili için 2,4–2,8 kg/kg ve TVR'li üç etkili için 4–8 kg/kg (Hackett 2018); MVR 10–15 kWh/t; püskürtmeli kurutma endüstriyel kurutucularda yaklaşık 4,9 MJ/kg su ve pilot kurutucularda yaklaşık 4–11 MJ/kg (Bordón et al. 2021); dondurarak kurutma 2,5–6 kWh/kg su, bir patentten alınmış büyüklük mertebesi).

$$Q_{heat} = m\,[h(T_{ex},P) - h_{in}]\,(1-\varepsilon_{HX}) \qquad m_{steam} = \frac{m_{evaporated}}{g_{TVR} \times e \times N_{effects}}$$

**Yardımcı hizmet güç girdisi olarak kullan** (*swe_energy_to_cut*) ana gücü (çalışma saati başına ısıtma devresi) ve buharlaşma gücünü (kullanılan kg su başına tüm su uzaklaştırma, 1 kg/sa kapasiteyle) ayarlar. Her iki panel de çözücü kalış süresini gösterir: τ = ε·V·ρ/Q (yatak gözenekliliği ε, ekstraktör hacmi V, ekstraksiyon koşullarında çözücü yoğunluğu ρ, kütlesel debi Q).

**Isı geri kazanımı.** Varsayılan %70 eşanjör etkinliği bir tasarım seçeneğidir (süt rejeneratörleri %90–95'e ulaşır). Yayımlanmış SWE tekno-ekonomik çalışması (Todd & Baroutian 2017) ve pilot SWE tesislerinde ısı geri kazanımı yoktur: bunlarla karşılaştırmak için 0 girin. Kabın ve yatağın ısıtılması, tükenmiş yatakta kalan sıcak su ve ısı kayıpları ihmal edilir; ısı geri kazanımı olmadan bunlar ısıtıcı yükünün birkaç yüzdesidir, ancak yüksek etkinlikte kalan küçük yükün büyük bir payını oluşturur (aşağıdaki örnekte yalnızca yatağın duyulur ısısı %70'te bunun yaklaşık %6'sı, %95'te %34'üdür); bu nedenle yüksek geri kazanımlı sonuçlar iyimserdir.

**Evaporatör buharı.** Isıtma buharı sıcaklığı (50–250 °C; vakum evaporatörleri 100 °C'nin altında çalışır) gizli ısıyı belirler; bu, kg buhar başına kazan ısısı olarak alınır (kondensat kazana döner; 20 °C'deki taze besleme suyuyla kazan ısısı 120 °C'de yaklaşık %19 daha yüksek olurdu). TVR ile tahrik buharı sıcaklığını girin; TVR kazancı *g*<sub>TVR</sub> (TVR olmadan 1; varsayılan 2, aralık 1–4) buhar ekonomisini çarpar: Hackett'e (2018) göre 2, TVR bir ek etkiye eşdeğerse (*N* + 1)/*N*, süt düşen film evaporatörleri için yaklaşık 3 (Tetra Pak, Tablo 7.6.2).

**Isı pompası.** Her ısıtma yükünün COP'si, Carnot COP'si *T*<sub>sink</sub>/(*T*<sub>sink</sub> − *T*<sub>source</sub>) değerinin bir payıdır (varsayılan %50); ısı alıcı ekstraksiyon, ısıtma buharı veya püskürtmeli kurutucu hava sıcaklığında, kaynak ise 20 °C'dedir (değiştirilebilir, ör. bir atık ısı akımı): 120 °C'de 1,97 ve 150 °C'de 1,63. Endüstriyel yüksek sıcaklık ısı pompaları Carnot'nun %40–60'ına ulaşır ve en fazla yaklaşık 160 °C'de ısı verir (Arpagaus et al. 2018); daha sıcak yükler elektrikle ısıtılır. Girilirse sabit bir COP tüm yüklerde kullanılır ve Carnot sınırına ulaştığında uyarı verilir (20 °C kaynakla COP 3, yaklaşık 167 °C üzerinde bu sınıra ulaşır).

### SWE örneği (Todd & Baroutian 2017)

**SWE Örneği Yükle** (Giriş Verileri), **Todd & Baroutian (2017)** kritik altı su ekstraksiyonu tesisini yükler: 125 °C ve 100 bar'da üzüm posası, 30 dk dönüş süresiyle 505,05 kg kuru posalık 30 dakikalık partiler (yılda 7920 döngü), kg besleme başına 20 kg su (20.202 kg/sa, geri dönüşümsüz), %2,5 verim ve yılda 100 t ekstrakt. Hammadde, su ve elektrik fiyatları, işçilik (12 operatör ve yönetim) ve sabit sermaye (5,389 milyon NZ$), 2016 Yeni Zelanda doları cinsinden makalenin Tablo 4 ve 6'sından alınmıştır; Turton katsayıları kullanılır (makalenin Denk. 3'ü). 1240,3 kW ana güç ölçülmüş bir değer değil, makalenin yardımcı hizmet maliyetinin (tesisin tüm yardımcı hizmetleri için yılda 2,947 milyon NZ$) elektrik eşdeğeridir; ekstraktör hacmi (1500 L), yatak boyutları ve giriş suyu sıcaklığı (20 °C) varsayımdır.

*Hesapla* (tek değer, SWE), makaledeki gibi kg ekstrakt başına 89,60 NZ$ üretim maliyeti verir (89,6 NZ$/kg: özet, Tablo 6 ve 7; Bölüm 3.2.2'de verilen 75,40 NZ$/kg makalenin kendi tablolarıyla çelişir). Yalnızca birim maliyet makaleninkiyle aynıdır: **Yatırım** sekmesinde makalenin 20 yıllık ömrü, %25 iskonto oranı ve %28 vergisiyle (amortisman 20 yılda) NBD yaklaşık −1,6 milyon NZ$ olur, makalenin 6,8 milyon NZ$'ı (Bölüm 4) değil; çünkü buradaki nakit maliyet Turton'unkidir (0,204 FCI + 2,73 COL + 1,23 (CRM + CUT), yani işçilik ve sermaye genel giderleri dahil; yılda yaklaşık 8,4 milyon NZ$), makalenin nakit akışı ise kendi işletme maliyetini (yılda yaklaşık 5,5 milyon NZ$, Bölüm 3.2.1) kullanır. SWE enerji paneli aynı tesisle doldurulur (ısı geri kazanımı yok; makale ürünü dekantasyonla ayırdığı için buharlaştırma ve kurutma yok; %80 kazan verimli doğal gaz; %80 verimli pompalar) ve hemen hesaplanır: su ısıtıcısı kg ekstrakt başına yaklaşık 348 MJ gerektirir; makalenin Tablo 5'indeki ısıtma/soğutma enerjisi 355,0 MJ/kg'dır (−%2). Yalnızca ısı yükü karşılaştırılabilir: makalenin ekstraksiyon elektriği (152,6 kW) belirtilen basınç, debi ve verimden yeniden üretilemez (burada pompa yaklaşık 76 kW gerektirir) ve makalede modellenmeyen, kg ekstrakt başına 800 kg suyun uzaklaştırılması gerçek bir tesisin enerjisine hâkim olurdu.

### Ayarları DoE Arzu Edilirliğe gönderme

**Dışa Aktar ▸ Ayarları DoE Arzu Edilirliğe gönder**, geçerli maliyet girdilerini (*Hesapla*'nın kullanacağı girdilerin aynısı, ekstraksiyon süresi ve verim dahil) **DoE Arzu Edilirlik** modülüne aktarır ve modülü açar. Orada **Maliyet hedefi** paneli DoE faktörlerini (basınç, sıcaklık, ekstraksiyon süresi, akışlar) bu girdilerle eşleştirir ve her aday noktada tahmini verimle yeniden hesaplanan kg ekstrakt başına özgül maliyeti genel arzu edilirliğe ekler.

### Kaynaklar

**Turton, R., Bailie, R.C., Whiting, W.B., Shaeiwitz, J.A.** (1998), *Analysis, Synthesis and Design of Chemical Process, PTR*, Prentice Hall, Upper Saddle River, NJ, USA.

**Saltelli, A. et al.** (2010), Variance based sensitivity analysis of model output, *Comput. Phys. Commun.* 181, 259–270. **Jansen, M.J.W.** (1999), *Comput. Phys. Commun.* 117, 35–43. **Morris, M.D.** (1991), *Technometrics* 33, 161–174. **Campolongo, F., Cariboni, J., Saltelli, A.** (2007), *Environ. Model. Softw.* 22, 1509–1518. **Puy, A., Lo Piano, S., Saltelli, A., Levin, S.A.** (2022), sensobol: an R package to compute variance-based sensitivity indices, *J. Stat. Softw.* 102(5), 1–37.

**Wagner, W., Pruß, A.** (2002), IAPWS-95, *J. Phys. Chem. Ref. Data* 31, 387–535. **Baker, C.G.J., McKenzie, K.A.** (2005), Energy consumption of industrial spray dryers, *Drying Technol.* 23, 365–386. **Hackett, B.W.** (2018), The essentials of continuous evaporation, *Chem. Eng. Prog.* 114(5). **Jiao, B., Cassano, A., Drioli, E.** (2004), *J. Food Eng.* 63, 303–324. Tetra Pak, *Dairy Processing Handbook*, ch. 7.1 and 7.6. Alfa Laval, *Membrane RO/NF system* (leaflet). **Delaveau, J.** (2020), US Patent 10,627,162 B2. **Todd, R., Baroutian, S.** (2017), A techno-economic comparison of subcritical water, supercritical CO₂ and organic solvent extraction of bioactives from grape marc, *J. Clean. Prod.* 158, 349–358. **Arpagaus, C., Bless, F., Uhlmann, M., Schiffmann, J., Bertsch, S.S.** (2018), High temperature heat pumps: market overview, state of the art, research status, refrigerants, and application potentials, *Energy* 152, 985–1010. **Bordón, M.G. et al.** (2021), Scale-up and optimization of the spray drying conditions for the development of functional microparticles based on chia oil, *Food Bioprod. Process.* 130, 48–67.
