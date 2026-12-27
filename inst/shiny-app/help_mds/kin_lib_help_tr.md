## Ekstraksiyon Kinetiği Model Kütüphanesi

Bu modül aynı veriye birkaç toplam ekstraksiyon eğrisi (OEC) modeli uydurur, modelleri sıralar, parametrelerin belirsizliğini hesaplar, birden çok eğriyi ortak parametrelerle birlikte uydurur eğriyi yeni bir basınç ve sıcaklıkta tahmin eder ve farklı akış hızlarındaki deneylerin dağılım/çözünürlük (S/F'ye göre ölçek büyütme) mi yoksa kinetik (zamana göre ölçek büyütme) kontrollü mü olduğunu test eder.

### Veriler

Eğriyi tabloya yapıştırın veya yazın, bir CSV/Excel dosyası yükleyin ya da pakete dahil bir örneği (`sfex`) yükleyin. **Apsis** sütununu (dk cinsinden süre veya kg/kg cinsinden özgül çözücü miktarı *q*) ve **verim** sütununu (tutarlı herhangi bir birim) seçin. Her satır yalnızca bir aralığın verimini içeriyorsa *Kümülatif Veri* kutusunu kaldırın. **kim120** örneği, K_D modelini yayımlanmış değeriyle doğrulayan bir subkritik su eğrisidir (hesperidin, 120 °C; bkz. *Dağılım modelleri*).

### Modeller

| Model | Denklem |
|---|---|
| Lojistik (Martinez et al., 2003) | *e* = *m*₀ (1 − e^(−*bx*)) / (1 + e^(*b*(*t*ₘ − *x*))) |
| Hiperbolik (Esquivel et al., 1999) | *e* = *e*_lim *x* / (*b* + *x*) |
| Tek üstel (Zekovic et al., 2003) | *e* = *e*_lim (1 − e^(−*kx*)) |
| Paralel kinetik model (Patricelli et al., 1979) | *e* = *e*_w (1 − e^(−*k*_w *x*)) + *e*_d (1 − e^(−*k*_d *x*)) |
| Üç doğrulu spline (Rodrigues et al., 2002) | Kırılma noktaları *x*₁, *x*₂ olan CER, FER ve difüzyon kontrollü doğrular |
| Sıcak küre difüzyonu (Bartle et al., 1990) | Etkin difüzivite *D*ₑ (m²/s) ile Crank küre çözümü; partikül çapı gerekir |
| Küçülen çekirdek (Roy, Goto & Hirose, 1996) | Kabuk difüzyonu *D*ₑ ve film katsayısı *k*_f ile yatak modeli; yatak geometrisi, akış, çözünürlük, *x*₀ ve gözeneklilik gerekir. Yavaş: uydurma başına 20–50 s |
| Dağılımlı BIC, piston akış (Sovová, 2005'e göre) | Kırık hücreler (*x*_u'nun *G* kesri) çözücüyle yerel dengededir, *y* = min(*y*_s, *K x*_b) (Sovová izoterminin sürekli limiti), ve *q* = 1/*K* + *γ* noktasında keskin bir cephe ile süpürülür; sağlam hücreler çözüneni baştan itibaren birinci dereceden (*k*_i) bırakır. Parametreler *x*_u, *G*, *K* (kg besleme/kg çözücü), *k*_i |
| Dağılımlı BIC, ideal karışım (Sovová, 2005'e göre) | Aynı model, ideal karıştırmalı ekstraktörde; sağlam hücre ve çözünürlük sınırı olmadan *e* = *x*_u (1 − e^(−*Kq*/(1 + *γK*))) (Sovová et al., 2016) |
| Dağılım katsayısı K_D (Kubátová et al., 2002) | Termodinamik elüsyon, yayımlanmış kademeli biçim (varsayılan): toplanan her fraksiyon için *S*_b/*S*₀ = *S*_a/*S*₀ + (1 − *S*_a/*S*₀) / (1 + *K*_D/(*q*_b − *q*_a)); sürekli limit *e* = *S*₀ (1 − e^(−*q*/*K*_D)) |

Uydurma çok başlangıçlı en küçük kareler yöntemiyle yapılır (tohumlu rastgele başlangıçlar, sınırlı yerel aramalar, Levenberg–Marquardt iyileştirmesi), bu nedenle sonuçlar tekrarlanabilir. *Asimptotik verimi sabitle*, *m*₀, *e*_lim, *y*_inf, *x*_u veya *S*₀ değerini bilinen ekstrakte edilebilir içerikte tutar.

**Dağılım modelleri.** Her iki apsisi de kabul eder. Zaman apsisinde çözücü akışı ve yüklenen kütle gerekir (Model Sabitleri → Dağılım modelleri): *q* = akış × süre / kütle. *γ*, besleme kütlesi başına yatakta tutulan çözücü kütlesidir (0 ihmal eder; uydurulan *K* bu durumda görünür *K*/(1 + *γK*) değeridir).

- *Sovová tipi modeller.* Sovová (2005, Denk. 6) ve Sovová et al. (2016, Denk. 4) süreksiz denge izoterminin *x*_t = *y*_s/*K* sürekli limitini kullanır; bu nedenle yalnızca A (çözünürlükle sınırlı başlangıç) ve D (saf dağılım) ekstraksiyon eğrisi tipleri temsil edilir, B ve C tipleri (çözünmüş maddenin yıkanması) temsil edilmez. Sağlam hücreler çözüneni baştan itibaren birinci dereceden bırakır; bu, Sovová'nın *k*_s*a*_s*ρ*_s(*x*₂ − *x*₁) akısının bir basitleştirmesidir: *G*, *k*_i (ve çözünürlükle sınırlı veriler için *K*) etkin parametrelerdir, Sovová'nın öğütme verimi *r* ve *k*_s*a*_s değildir. *K*, kg besleme başına kırık hücre çözünenine göredir; Sovová'nın (2005) çözünmez katı bazında yaklaşık *GK*'dir (türetilmiş `K_2005`).
- *Tohum yağları ve uçucu yağlar.* Tohum yağları çözünürlükle sınırlıdır (Tip A): çözünürlük sınırı *y*_s'yi (*q* birimi başına verim birimi) örneğin başlangıç eğiminden verin; dimic örneği bunu kg/kg başına yaklaşık %1,12 olarak ayarlar. *y*_s olmadan model saf dağılımdır (Tip D, örn. uçucu yağlar); bir tohum yağına uydurulduğunda *K* yalnızca görünürdür. Piston akışta doymuş başlangıçla *G* ve *K* yalnızca birlikte belirlenebilir.
- *Akışkan film direnci* ihmal edilir (Θ_e = 0). Bu, piston akışta serbest çözünen için Θ_e = ε/(*k*_f *a*₀ *t*_r) < 0,2 iken geçerlidir, dağılım kontrollü çözünen için ise yalnızca 0,02'nin altında (Sovová, 2005); aksi halde *K* ve *y*_s görünür, akışa bağlı değerlerdir (ideal karışımda *K*/(1 + Θ_e)) ve başka bir yüzeysel hızda ölçek büyütmek için kullanılmamalıdır.
- *K_D modeli (Kubátová et al., 2002).* Varsayılan **kademeli** biçim yayımlanmış biçimdir: toplanan her fraksiyon numuneyle dengeye gelir ve fraksiyon sınırları veri noktalarıdır (veya *Fraksiyon sınırları*); son sınırın ötesinde toplama, sonuncusuyla aynı büyüklükte fraksiyonlarla sürer. Sürekli biçim yaklaşık yarım fraksiyon (Δ*q*/2) daha büyük bir *K*_D verir. Yayımlanmış *K*_D değerleri *S*₀ ölçülen içeriğe sabitlenerek uydurulmuştur: **Bilinen S0** değerini girin; *S*₀ serbestken yavaş ekstrakte edilen kısmı soğurur ve *K*_D karşılaştırılamaz (bir not gösterilir). Mesajlar bu alanlardan alınan *S*₀ değerini ve fraksiyon sınırlarını belirtir; bir veri dosyası yüklemek, *Temizle* veya bir Rejim Testi örneği her ikisini de boşaltır (bazı örnekler bunları doldurur). *K*_D kütle bazındadır: subkritik su için **kütle** akışını girin, mL/dk × *T* ve *P*'deki su yoğunluğu (subkritik su örnekleri bunu yapar); hacimsel akış *K*_D'yi mL/g cinsinden %4–11 daha yüksek verir. Doğrulama: **kim120** örneği (hesperidin, 120 °C, 1,5 mL/dk, 1,0 g, *S*₀ = 50 027 µg/g) *K*_D ≈ 62,6 verir; yayımlanan değer 62,2 ± 2,6'dır (Kim & Lim, 2020, Tablo 1).
- *G* = 1 ve *γ* = 0 iken *K*_D (matris/akışkan) 1/*K* (akışkan/matris) değerine eşittir (sürekli biçim).

### Sıralama

*n* nokta, *K* = *k* + 1 parametre ve *SSE* ile: AIC = *n* ln(*SSE*/*n*) + 2*K*; AICc = AIC + 2*K*(*K*+1)/(*n*−*K*−1); BIC = *n* ln(*SSE*/*n*) + *K* ln *n*. Tipik kısa eğriler için **AICc** önerilir. Akaike ağırlıkları *w*ᵢ = exp(−Δᵢ/2) / Σ exp(−Δⱼ/2) her modelin göreli desteğini verir.

### Belirsizlik

**Hessian**: en küçük kareler Jacobian'ından asimptotik standart hatalar, geri dönüştürülmüş (log ölçekli parametreler için asimetrik aralıklar). **Bootstrap**: artıkların yeniden örneklenmesi ve yeniden uydurma, yüzdelik aralıklarla (ilerleme çubuğuyla parçalar halinde çalışır). İki parametre arasında |*r*| > 0,95 olduğunda, bir aralık 10 kat veya daha geniş olduğunda ya da bir tahmin arama sınırında kaldığında tanımlanabilirlik uyarıları gösterilir: bir parametreyi (ör. asimptotik verimi) sabitleyin veya daha fazla veri toplayın.

### Global uydurma

İki veya daha fazla eğri ekleyin (ör. farklı P, T veya partikül boyutları), modeli ve **ortak** parametreleri (ör. *D*ₑ veya *k*) seçin; diğerleri her eğri için ayrı uydurulur. Ek kareler toplamı **F-testi** ortak modeli ayrı uydurmalarla karşılaştırır: *p* > 0,05 ortak parametrelerin desteklendiği anlamına gelir. *Bilinen S0* ile K_D modelinde *S*₀ her eğri için sabitlenir; bu durumda ortak *K*_D, tüm akışlarda tek bir *K*_D olması şeklindeki literatür ölçütünü test eder. Subkritik su örnekleri ayrıca her eğrinin kütle akışını ve yüklenen kütlesini (Rejim Testi tablosu), kim ve jamaludin2 için de bilinen *S*₀'ı doldurur; jamaludin1/2 2,5 dakikalık fraksiyon sınırlarını ayarlar. abidin örneği, akışlı dağılım modellerinin uygulanamadığı kesikli (statik) bir reaktörden gelir.

### Rejim testi (iki akış hızı)

Aynı malzemeyi iki veya daha fazla çözücü akış hızında (tercihen en az 2 kat farklı) ekstrakte edin, eğrileri Global Uydurma sekmesinde saklayın (veya bir örnek yükleyin) ve her deneyin akış hızını ve yüklenen kütlesini girin. Örnekler: **vasquez** (ölçülmüş; antrakinonlar, 1 g, 3/5/7 mL/dk, Barrera Vázquez et al., 2015: karma rejim) ve **jamaludin2021** (skopoletin, 2 g, 140 °C, 1/2/3 mL/dk; Jamaludin et al., 2021'in *yayımlanmış uydurma parametrelerinden yeniden üretilmiş*, ölçülmüş noktalar değil: dağılım); akışlar kütle akışı olarak girilmiştir. Eğriler çözücü-besleme oranına *S/F* = akış × süre / kütle ve zamana karşı çizilir; her apsiste tek bir ortak eğri (tüm parametreler ortak) uydurulur ve her deneyin ayrı uydurmalarıyla ek kareler toplamı **F-testi** ile karşılaştırılır.

- **Dağılım / çözünürlük kontrollü**: eğriler yalnızca *S/F*'ye karşı çakışır, yani verim çözücü miktarını izler (termodinamik elüsyon; Kubátová et al., 2002). **Sabit S/F** ile ölçek büyütün (Ölçek Büyütme modülü).
- **Kinetik kontrollü**: eğriler yalnızca zamana karşı çakışır (iç difüzyon veya desorpsiyon). Aynı parçacık boyutuyla **sabit kalma (ekstraksiyon) süresinde** ölçek büyütün; daha yüksek akış çoğunlukla çözücüyü boşa harcar.
- **Karma rejim**: hiçbir apsiste çakışma yoktur (ör. çözünürlükle sınırlı bir ilk dönemi yavaş difüzyon izler); deneylere bir Sovová dağılım modeli uydurun.
- **Sonuçsuz**: eğriler her iki apsiste de eşit derecede iyi çakışır veya akışlar birbirine çok yakındır.

Orijindeki noktalar F-testlerinden çıkarılır. F-testleri ve oran eşikleri bu modülün kabulleridir ve kümülatif verimlerin hataları otokorelasyonludur (p-değerleri anti-konservatiftir); literatür ölçütü, her akışta aynı kalan bir *K*_D'dir (Global Uydurma, K_D modeli, ortak *K*_D, *Bilinen S0*). Bazı yazarlar *S/F* çakışmasını dağılıma değil dış kütle transferine bağlar (Jamaludin et al., 2021). **Ölü hacim**: hücre ile toplama kabı arasındaki boşluk hacmi her eğriyi zamanda ölü hacim / akış kadar, *S/F*'de ise sabit bir miktar geciktirir ve kararı dağılım yönünde saptırır; eğrileri kaydırmak için girin (Kubátová et al., 2002). Rejim testi örnekleri *Bilinen S0* alanını yayımlanmış içerikle doldurur (24 mg/g, Barrera Vázquez et al., 2015; 533,4 µg/g, Jamaludin et al., 2021). *Fraksiyon sınırları* alanında boşluk, noktalı virgül veya ", " ayırıcıdır; ondalık virgül kabul edilir ("2,5 5 7,5").

İki ortak uydurmanın SSE(zaman)/SSE(*S/F*) oranı, çakışma her iki apsiste de veya hiçbirinde kabul edilmediğinde karar verir (*Tercih oranı*, *Belirleyici oran*); çakışma RMS'i modelden bağımsız bir kontroldür. Başlangıç eğimleri *de*/*d*(*S/F*), Sovová'nın iki kalma süresi kontrolünü izler: eşit eğimler (*de*/*dq* ∝ *q*′^(−*n*) ifadesinde *n* ≈ 0) ilk ekstraktın yataktan doymuş çıktığını ve eğimin görünür çözünürlük olduğunu gösterir; *n* ≈ 1 zaman kontrollü bir ilk dönemi gösterir. Eğimler akışla azaldığında, 1/eğim'in *q*′'ye karşı kesişimi sıfır akışa ekstrapole edilmiş çözünürlüğü verir (ideal karışım, akıştan bağımsız kütle transferi süresi; Sovová et al., 2016). *q*′ akış değiştirilerek elde edildiyse, akışla artan film katsayısı bu değeri düşük, piston akış ise yüksek (2 kata kadar) saptırır; akış yerine yükü değiştirin (Sovová, 2005). Akış değiştirilerek elde edilen eşit eğimler de doygunluğu kanıtlamaz. Bu sekmedeki akışlar ve kütleler, dağılım modelleri için Global Uydurma ve P/T sekmelerinde de kullanılır.

### Yeni P/T'de tahmin

Deney tablosu her deneyin P ve T değerleriyle uydurulmuş parametrelerini içerir (*Her Eğriyi Uydur* ile doldurun veya değerleri yapıştırın). Her parametre P ve T'de bir yanıt yüzeyiyle tanımlanır (kuadratik, etkileşimli veya doğrusal; isteğe bağlı olarak log ölçeğinde) ve eğri yeni koşullarda tahmin edilir (Mouahid et al., 2024). R², düzeltilmiş R² ve birini-dışarıda-bırak Q² her yüzeyi değerlendirir; deneylerin aralığı veya dışbükey zarfı dışındaki tahminler ekstrapolasyon olarak işaretlenir. K_D modelinde tahmin edilen kademeli eğri, saklanan eğrilerin fraksiyon sınırlarını (örnekleme noktalarını) kullanır ve bunların ötesinde son fraksiyon büyüklüğüyle sürdürür; akış ve kütle Model Sabitleri'ndeki değerlerdir. Saklanan eğri ve *Fraksiyon sınırları* yoksa (ör. literatürden yapıştırılmış bir deney tablosu) sürekli biçim kullanılır ve bir not bunu belirtir: yayımlanmış (kademeli) *K*_D değerleri bu durumda gereğinden hızlı bir ekstraksiyon öngörür; fraksiyon sınırlarını girin.

### Kaynaklar

- Barrera Vázquez, M.F. et al. (2015), *J. Supercrit. Fluids* 101, 170–175.
- Bartle, K.D. et al. (1990), *J. Supercrit. Fluids* 3, 143–149.
- Coelho, J.P. et al. (2012), *Molecules* 17, 10550–10573.
- Dimić et al. (2021), *Foods* 10, 1513.
- Esquivel, M.M., Bernardo-Gil, M.G., King, M.B. (1999), *J. Supercrit. Fluids* 16, 43–58.
- Haghighi Asl, A., Khajenoori, M. (2013), Subcritical water extraction, in *Mass Transfer – Advances in Sustainable Energy and Environment Oriented Numerical Modeling*, InTech, doi:10.5772/54993.
- Jamaludin, R., Kim, D.-S., Salleh, L.M., Lim, S.-B. (2021), *Foods* 10, 2260.
- Kim, D.-S. (2020), PhD thesis, Jeju National University.
- Kim, D.-S., Lim, S.-B. (2020), *Sep. Purif. Technol.* 250, 117259.
- Kubátová, A., Jansen, B., Vaudoisot, J.-F., Hawthorne, S.B. (2002), *J. Chromatogr. A* 975, 175–188.
- Martinez, J. et al. (2003), *Ind. Eng. Chem. Res.* 42, 1057–1063.
- Mouahid, A. et al. (2024), *Processes* 12, 1865.
- Rizza (2014), MSc thesis, Università degli Studi di Padova.
- Rodrigues, V.M. et al. (2002), *J. Supercrit. Fluids* 22, 21–36.
- Roy, B.C., Goto, M., Hirose, T. (1996), *Ind. Eng. Chem. Res.* 35, 607–612.
- Sovová, H. (2005), *J. Supercrit. Fluids* 33, 35–52.
- Sovová, H. (2012), *J. Supercrit. Fluids* 66, 73–79.
- Sovová, H. (2012), *Am. J. Anal. Chem.* 3, 958–965.
- Sovová, H., Nobre, B.P., Palavra, A. (2016), *Materials* 9, 423.
- Zekovic, Z. et al. (2003), *Sep. Sci. Technol.* 38, 541–552.
