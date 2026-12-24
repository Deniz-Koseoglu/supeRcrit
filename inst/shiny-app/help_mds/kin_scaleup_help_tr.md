## SFE Ölçek Büyütme

Bu araç, laboratuvar ölçeğindeki bir süperkritik CO₂ ekstraksiyonunu (kap geometrisi, yük, parçacık boyutu, CO₂ debisi, süre ve isteğe bağlı olarak ölçülen ekstraksiyon eğrisi) bir veya daha fazla endüstriyel ekstraktöre aktarır. Üç klasik ölçek büyütme kriteri için gereken CO₂ debisini, yüzeysel hızı, kalma süresini, çözücü/besleme oranını (S/F), beklenen ekstraksiyon süresini, geometrik ve hidrodinamik değişimleri ve pompa yeterliliğini raporlar.

### Ölçek büyütme büyüklükleri

*M* yük (kg), *Q* CO₂ kütle debisi (kg/sa), *A* kap kesit alanı, *L* yatak uzunluğu, *ε* yatak gözenekliliği ve *ρ* ekstraksiyon koşullarındaki çözücü yoğunluğu olmak üzere:

$$S/F = \frac{Q\,t}{M}, \qquad u = \frac{Q}{\rho A}, \qquad \tau = \frac{\varepsilon A L \rho}{Q}, \qquad Re = \frac{\rho u d_p}{\mu}$$

### Kriterler

- **Sabit S/F** — $Q_{ind} = (S/F)_{lab}\,M_{ind}/t_{ind}$ (hedef süre verilmedikçe endüstriyel süre laboratuvar süresine eşittir). Çözünürlük veya dış kütle transferi kontrollü yataklar için Prado ve ark. (2012) ve del Valle (2015) tarafından doğrulanmıştır: S/F'ye karşı çizildiğinde laboratuvar ve endüstriyel eğriler çakışır.
- **Sabit kalma süresi** — $Q_{ind} = Q_{lab}\,(\varepsilon V_b)_{ind}/(\varepsilon V_b)_{lab}$, yani birim yatak hacmi başına sabit kütle debisi (yatak yoğunluğu ölçekler arasında değiştiğinde de Melo ve ark., 2014 tarafından önerilir).
- **Sabit yüzeysel hız** — $Q_{ind} = Q_{lab}\,A_{ind}/A_{lab}$. Dış kütle transfer katsayısını korur ancak ekstraksiyon süresini yatak uzunluğuyla orantılı olarak uzatır.

Üç kriterin tümü özet tablosunda yan yana gösterilir; seçilen kriter vurgulanır ve göstergeleri, uyarıları ve ölçeklenmiş eğriyi belirler.

### Girdiler

- **Laboratuvar deneyi:** iç çap ile kap hacmi veya yüksekliği, yüklenen kütle, yatak yoğunluğu (boş = tamamen dolu kap), parçacık boyutu, yatak gözenekliliği veya parçacık yoğunluğu (aksi halde 0,4 varsayılır), CO₂ debisi, ekstraksiyon süresi, basınç, sıcaklık ve etanol yardımcı çözücü (% a/a).
- **Laboratuvar eğrisi (isteğe bağlı):** **yüklenen hammaddenin %'si** olarak kümülatif verim ile süre (dk). Tabloya yapıştırın, bir CSV/Excel dosyası yükleyin veya İki Bölgeli ya da Kırık ve Sağlam Hücreler modülünden en son gönderilen eğriyi alın (isteğe bağlı olarak yüklenen kütle, debi, basınç ve sıcaklığı da aktarın).
- **Endüstriyel ekstraktör:** hacim (+ isteğe bağlı H/D; aksi halde laboratuvar H/D'si korunur) veya çap ve yükseklik, paralel kap sayısı, kap başına yük ve yatak yoğunluğu (isteğe bağlı), maksimum pompa kapasitesi (tüm kaplar için toplam) ve S/F kriteri için hedef süre.
- **Kütle transferi:** temsili bir çözünenin formülü (Wilke-Chang ile difüzyon katsayısı) veya ölçülmüş bir D12, Sherwood korelasyonu ve isteğe bağlı olarak doğal konveksiyonlu (karma) korelasyon için çözünürlük.

### Çıktılar

- **Özet:** göstergeler, tüm kriterlerin tablosu ve uyarılar (H/D değişimi, hız değişimi, parçacık boyutu, pompa kapasitesi).
- **Ölçeklenmiş eğri:** laboratuvar eğrisi ve iki sınırda endüstriyel eğri — *S/F kontrollü* (aynı S/F'de aynı verim) ve *difüzyon kontrollü* (aynı sürede aynı verim) — ile pompa yetersizse maksimum pompa debisindeki eğri. **Maliyet Analizine Gönder** endüstriyel eğriyi (tesis debisi ve yükünde) Maliyet Analizi modülüne aktarır.
- **Akışkan ve kütle transferi:** çözücü yoğunluğu ve viskozitesi, D12 ve laboratuvar ile tesis için her korelasyonun *k*f, *Re*, *Sc*, *Sh* değerleri.

### Varsayımlar

Her iki ölçekte de aynı parçacık boyutu, ön işlem, nem, sıcaklık, basınç ve akış yönü. Gerçek endüstriyel eğri genellikle S/F kontrollü ve difüzyon kontrollü sınırlar arasında yer alır. *k*f korelasyonları bir mertebe farklılık gösterebilir: mutlak değerler yerine oranlarını karşılaştırın.

### Kaynaklar

Prado, J.M., Dalmolin, I., Carareto, N.D.D., Basso, R.C., Meirelles, A.J.A., Oliveira, J.V., Batista, E.A.C., Meireles, M.A.A. (2012), *J. Food Eng.* **109**, 249-257.
del Valle, J.M. (2015), *J. Supercrit. Fluids* **96**, 180-199.
de Melo, M.M.R., Silvestre, A.J.D., Silva, C.M. (2014), *J. Supercrit. Fluids* **92**, 115-176.
Wakao, N., Kaguei, S. (1982), *Heat and Mass Transfer in Packed Beds*, Gordon and Breach.
