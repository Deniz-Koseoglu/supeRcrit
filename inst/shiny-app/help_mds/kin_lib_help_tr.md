## Ekstraksiyon Kinetiği Model Kütüphanesi

Bu modül aynı veriye birkaç toplam ekstraksiyon eğrisi (OEC) modeli uydurur, modelleri sıralar, parametrelerin belirsizliğini hesaplar, birden çok eğriyi ortak parametrelerle birlikte uydurur ve eğriyi yeni bir basınç ve sıcaklıkta tahmin eder.

### Veriler

Eğriyi tabloya yapıştırın veya yazın, bir CSV/Excel dosyası yükleyin ya da pakete dahil bir örneği (`sfex`) yükleyin. **Apsis** sütununu (dk cinsinden süre veya kg/kg cinsinden özgül çözücü miktarı *q*) ve **verim** sütununu (tutarlı herhangi bir birim) seçin. Her satır yalnızca bir aralığın verimini içeriyorsa *Kümülatif Veri* kutusunu kaldırın.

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

Uydurma çok başlangıçlı en küçük kareler yöntemiyle yapılır (tohumlu rastgele başlangıçlar, sınırlı yerel aramalar, Levenberg–Marquardt iyileştirmesi), bu nedenle sonuçlar tekrarlanabilir. *Asimptotik verimi sabitle*, *m*₀, *e*_lim veya *y*_inf değerini bilinen ekstrakte edilebilir içerikte tutar.

### Sıralama

*n* nokta, *K* = *k* + 1 parametre ve *SSE* ile: AIC = *n* ln(*SSE*/*n*) + 2*K*; AICc = AIC + 2*K*(*K*+1)/(*n*−*K*−1); BIC = *n* ln(*SSE*/*n*) + *K* ln *n*. Tipik kısa eğriler için **AICc** önerilir. Akaike ağırlıkları *w*ᵢ = exp(−Δᵢ/2) / Σ exp(−Δⱼ/2) her modelin göreli desteğini verir.

### Belirsizlik

**Hessian**: en küçük kareler Jacobian'ından asimptotik standart hatalar, geri dönüştürülmüş (log ölçekli parametreler için asimetrik aralıklar). **Bootstrap**: artıkların yeniden örneklenmesi ve yeniden uydurma, yüzdelik aralıklarla (ilerleme çubuğuyla parçalar halinde çalışır). İki parametre arasında |*r*| > 0,95 olduğunda, bir aralık 10 kat veya daha geniş olduğunda ya da bir tahmin arama sınırında kaldığında tanımlanabilirlik uyarıları gösterilir: bir parametreyi (ör. asimptotik verimi) sabitleyin veya daha fazla veri toplayın.

### Global uydurma

İki veya daha fazla eğri ekleyin (ör. farklı P, T veya partikül boyutları), modeli ve **ortak** parametreleri (ör. *D*ₑ veya *k*) seçin; diğerleri her eğri için ayrı uydurulur. Ek kareler toplamı **F-testi** ortak modeli ayrı uydurmalarla karşılaştırır: *p* > 0,05 ortak parametrelerin desteklendiği anlamına gelir.

### Yeni P/T'de tahmin

Deney tablosu her deneyin P ve T değerleriyle uydurulmuş parametrelerini içerir (*Her Eğriyi Uydur* ile doldurun veya değerleri yapıştırın). Her parametre P ve T'de bir yanıt yüzeyiyle tanımlanır (kuadratik, etkileşimli veya doğrusal; isteğe bağlı olarak log ölçeğinde) ve eğri yeni koşullarda tahmin edilir (Mouahid et al., 2024). R², düzeltilmiş R² ve birini-dışarıda-bırak Q² her yüzeyi değerlendirir; deneylerin aralığı veya dışbükey zarfı dışındaki tahminler ekstrapolasyon olarak işaretlenir.

### Kaynaklar

- Bartle, K.D. et al. (1990), *J. Supercrit. Fluids* 3, 143–149.
- Esquivel, M.M., Bernardo-Gil, M.G., King, M.B. (1999), *J. Supercrit. Fluids* 16, 43–58.
- Martinez, J. et al. (2003), *Ind. Eng. Chem. Res.* 42, 1057–1063.
- Mouahid, A. et al. (2024), *Processes* 12, 1865.
- Rodrigues, V.M. et al. (2002), *J. Supercrit. Fluids* 22, 21–36.
- Roy, B.C., Goto, M., Hirose, T. (1996), *Ind. Eng. Chem. Res.* 35, 607–612.
- Sovová, H. (2005), *J. Supercrit. Fluids* 33, 35–52.
- Zekovic, Z. et al. (2003), *Sep. Sci. Technol.* 38, 541–552.
