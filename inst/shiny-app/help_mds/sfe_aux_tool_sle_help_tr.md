## Katının Çözücülerdeki Çözünürlüğü

Bir **katı çözünenin sıvı organik çözücülerde** (ve suda) ne kadar çözündüğünü COSMO-SAC-Phi (CSP) hal denklemiyle tahmin eder; **kristalizasyon / yeniden kristalizasyon çözücüsü**, **anti-çözücü** veya sıvı ekstraksiyon çözücüsü seçimi için kullanılır.

**Model**

- Katı-sıvı dengesi: *x*2·γ2 = exp[(ΔHerime/R)(1/Te − 1/T) − ısı kapasitesi terimi]; γ2, CSP hal denkleminden yoğun sıvı kökünde öz-tutarlı olarak hesaplanır (`csp_sle_solvent()`, Paiva vd. 2026).
- **İdeal x2**, γ2 = 1 alınarak aynı denklemdir; **doygunlukta aktivite katsayısı** = ideal x2 / x2 (1'den büyük = çözücü çözüneni idealden daha kötü çözer).
- **γ∞**, sonsuz seyreltme aktivite katsayısıdır (`csp_gamma()`); iki γ∞ değerinin oranı bu iki çözücü arasındaki sıvı-sıvı dağılım katsayısıdır.

**Girdiler**

- **Çözünen** — CSP parametreleri olan CSP veritabanındaki herhangi bir bileşik. Deneysel erime noktası ve ΔHerime otomatik doldurulur; geçersiz kılmak için düzenleyin. Veritabanında erime verisi yoksa **Eksik erime verisini yapıdan tahmin et** seçeneğini işaretleyin (ML erime noktası + Chickos–Acree ΔHerime) — sonuç yalnızca kaba bir yol göstericidir.
- **Çözücüler** — CSP veritabanından çoklu seçim (varsayılan: yaygın kristalizasyon / ekstraksiyon çözücüleri).
- **Sıcaklıklar** — °C (veya Ayarlar'da seçilen sıcaklık birimi) cinsinden, virgülle ayrılmış bir veya daha fazla değer. Erime noktasında veya üzerinde çözünen erimiş haldedir (*x*2 = 1; işaretlenir).

**Sonuçlar**

- Rozetler: en yüksek çözünürlük (çözme çözücüsü), en düşük çözünürlük (anti-çözücü adayı) ve ≥ 2 sıcaklıkta, çözünürlüğü en düşük ve en yüksek sıcaklık arasında en çok artan çözücü (soğutmalı kristalizasyon).
- Çubuk grafik (tek sıcaklık) veya çözünürlük–sıcaklık çizgileri (birden çok sıcaklık), logaritmik ölçek.
- *x*2, log10 *x*2, g çözünen / 100 g çözücü (her iki yapı biliniyorsa), ideal *x*2, aktivite katsayısı ve γ∞ tabloları.

**Sınırlamalar** — CSP'nin sıvı faz aktivite katsayısı tahminleri, birleşmeyen sistemlerde genellikle 2–3 kat içinde doğrudur; güçlü hidrojen bağı yapan veya iyonlaşabilen çözünenlerde (ör. suda) daha az güvenilirdir. Polimorfizm ve solvat oluşumu modellenmez. Mutlak değerler yerine sıralamayı kullanın.

**Dışa aktarma** — CSV (ayarlar, çözünürlük tablosu, γ∞ tablosu) ve PDF raporu.
