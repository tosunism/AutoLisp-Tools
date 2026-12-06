;;; UstBlok.lsp
;;; Komut: USTBLOK
;;; Tiklanan nesnenin ait oldugu blogun bir ust blogunun adini yazdirir.
;;; Ornek hiyerarsi: A > B > C > (cizgi)
;;;   Cizgiye tiklanirsa -> Nesnenin blogu: C , Ust blok: B
;;; Komut: UBLAYER  - USTBLOK gibi, ek olarak nesnenin ve bloklarin katmanlari
;;; Komut: UXLAYER  - UXREF gibi, ek olarak nesnenin ve xref/bloklarin katmanlari

(vl-load-com)

;; INSERT'in blok adini dondurur (dinamik bloklarda *U### yerine gercek ad)
(defun _UB:BlokAdi (ins / obj)
  (setq obj (vlax-ename->vla-object ins))
  (if (vlax-property-available-p obj 'EffectiveName)
    (vla-get-EffectiveName obj)
    (cdr (assoc 2 (entget ins)))
  )
)

;; nentsel sonucundan icten disa INSERT listesini dondurur
(defun _UB:Refs (sel / ent refs own)
  (setq ent  (car sel)
        refs (if (= 4 (length sel)) (cadddr sel))
  )
  ;; Attribute secildiyse sahibi olan INSERT'i listeye ekle
  (if (= "ATTRIB" (cdr (assoc 0 (entget ent))))
    (progn
      (setq own (cdr (assoc 330 (entget ent))))
      (if (not (member own refs)) (setq refs (cons own refs)))
    )
  )
  refs
)

;; --- katman yardimcilari ---
(defun _UB:Katman (e) (cdr (assoc 8 (entget e))))

;; "0" katmanindaki nesne, icinde oldugu INSERT'in katmaninda gorunur.
;; "0" olmayan ilk katmana kadar disa dogru cikar.
(defun _UB:EtkinKatman (ent refs / lay)
  (setq lay (_UB:Katman ent))
  (while (and (= lay "0") refs)
    (setq lay  (_UB:Katman (car refs))
          refs (cdr refs))
  )
  lay
)

;; katmanli ise INSERT'in katmanini ek metin olarak dondurur
(defun _UB:KatmanEki (ins katmanli)
  (if katmanli (strcat "  {katman: " (_UB:Katman ins) "}") "")
)

;; Secilen nesnenin kendi katmani ve (farkliysa) gorundugu katman
(defun _UB:NesneKatmaniYaz (ent refs / lay etkin)
  (setq lay   (_UB:Katman ent)
        etkin (_UB:EtkinKatman ent refs))
  (princ (strcat "\nNesne katmani  : " lay))
  (if (/= lay etkin)
    (princ (strcat "\nEtkin katman   : " etkin "  (\"0\" katmani ustten miras)"))
  )
)

;; USTBLOK ve UBLAYER ortak govdesi
(defun _UB:UstBlok (katmanli / sel refs zincir yaz)
  (if (setq sel (nentsel "\nNesne secin: "))
    (progn
      (setq refs (_UB:Refs sel))
      (defun yaz (r) (strcat (_UB:BlokAdi r) (_UB:KatmanEki r katmanli)))
      (if katmanli (_UB:NesneKatmaniYaz (car sel) refs))
      (cond
        ((null refs)
         (princ "\nSecilen nesne bir blok icinde degil.")
        )
        ((= 1 (length refs))
         (princ (strcat "\nNesnenin blogu : " (yaz (car refs))
                        "\nUst blok yok (blok dogrudan cizimde)."))
        )
        (t
         (princ (strcat "\nNesnenin blogu : " (yaz (car refs))
                        "\nUst blok       : " (yaz (cadr refs))))
        )
      )
      ;; Tum hiyerarsiyi disten ice dogru goster
      (if refs
        (progn
          (setq zincir (mapcar 'yaz (reverse refs)))
          (princ "\nHiyerarsi      : ")
          (princ (car zincir))
          (foreach n (cdr zincir) (princ (strcat " > " n)))
        )
      )
    )
    (princ "\nNesne secilmedi.")
  )
  (princ)
)

;; Komut: USTBLOK
(defun c:USTBLOK () (_UB:UstBlok nil))

;; Komut: UBLAYER - USTBLOK + katman bilgisi
(defun c:UBLAYER () (_UB:UstBlok t))

;;; ------------------------------------------------------------------
;;; Komut: USTREFEDIT
;;; Tiklanan nesnenin blogunun bir ust blogunu REFEDIT ile acar.
;;;
;;; -REFEDIT tiklanan noktada hep en icteki bloga iniyor, Next ile seviye
;;; secimi calismiyor. Bu yuzden hedef blok ADIYLA calisiyoruz:
;;;   1. Hedef (ust) blogun adi ve cizimdeki gercek konumu bulunur.
;;;   2. O bloktan, tam ayni konuma gecici bir INSERT eklenir (en ust seviyede).
;;;   3. Gecici INSERT on-secim (pickfirst) ile -REFEDIT'e verilir; tiklama
;;;      noktasi olmadigi icin nesting derinligi yoktur, blogun kendisi acilir.
;;;   4. REFCLOSE bitince (Save veya Discard) gecici INSERT otomatik silinir.
;;; Blok tanimi degistigi icin degisiklikler asil ic ice bloga da yansir.

;; --- 4x4 matris yardimcilari ---
(defun _UB:Trp (m) (apply 'mapcar (cons 'list m)))
(defun _UB:MxM (a b / bt)
  (setq bt (_UB:Trp b))
  (mapcar '(lambda (r) (mapcar '(lambda (c) (apply '+ (mapcar '* r c))) bt)) a)
)
(defun _UB:MxV (m v) (mapcar '(lambda (r) (apply '+ (mapcar '* r v))) m))

;; INSERT'in blok koordinatlarindan (sahip oldugu uzaya) 4x4 donusum matrisi
(defun _UB:InsMat (ins / e nrm ang sx sy sz ip bp ox oy oz O RS A tr)
  (setq e   (entget ins)
        nrm (cdr (assoc 210 e))
        ang (cdr (assoc 50 e))
        sx  (cdr (assoc 41 e))
        sy  (cdr (assoc 42 e))
        sz  (cdr (assoc 43 e))
        ip  (cdr (assoc 10 e))                              ; OCS
        bp  (cdr (assoc 10 (tblsearch "BLOCK" (cdr (assoc 2 e)))))
        ;; OCS eksenlerinin WCS karsiliklari
        ox  (trans '(1. 0. 0.) nrm 0 t)
        oy  (trans '(0. 1. 0.) nrm 0 t)
        oz  (trans '(0. 0. 1.) nrm 0 t)
        O   (_UB:Trp (list ox oy oz))
        RS  (list (list (* sx (cos ang)) (* sy (- (sin ang))) 0.)
                  (list (* sx (sin ang)) (* sy (cos ang))     0.)
                  (list 0.               0.                   sz))
        A   (_UB:MxM O RS)
        tr  (mapcar '- (trans ip nrm 0) (_UB:MxV A bp))
  )
  (append (mapcar '(lambda (r d) (append r (list d))) A tr)
          '((0. 0. 0. 1.)))
)

(defun _UB:Identity ()
  '((1. 0. 0. 0.) (0. 1. 0. 0.) (0. 0. 1. 0.) (0. 0. 0. 1.)))

;; REFCLOSE bitince gecici INSERT'i sil
(defun _UB:CmdEnd (rea args)
  (if (and *UB:TmpIns*
           (wcmatch (strcase (car args)) "REFCLOSE")
           (= "" (getvar "REFEDITNAME")))
    (_UB:TmpSil)
  )
)
(defun _UB:TmpSil ()
  (if (and *UB:TmpIns* (entget *UB:TmpIns*))
    (vl-catch-all-apply 'vla-delete (list (vlax-ename->vla-object *UB:TmpIns*)))
  )
  (setq *UB:TmpIns* nil)
)
(if (not *UB:Reactor*)
  (setq *UB:Reactor*
         (vlr-command-reactor nil '((:vlr-commandEnded . _UB:CmdEnd))))
)

(defun c:EDITNESTEDBLOCK (/ sel refs hedef ad bp M tmp res pf)
  (cond
    ((/= "" (getvar "REFEDITNAME"))
     (princ "\nZaten acik bir REFEDIT oturumu var. Once REFCLOSE ile kapatin.")
    )
    ((not (setq sel (nentsel "\nNesne secin: ")))
     (princ "\nNesne secilmedi.")
    )
    ((< (length (setq refs (_UB:Refs sel))) 2)
     (princ (if refs
              (strcat "\n" (_UB:BlokAdi (car refs)) " blogunun ust blogu yok.")
              "\nSecilen nesne bir blok icinde degil."))
    )
    (t
     (setq hedef (cadr refs)                         ; ust blogun INSERT'i
           ad    (cdr (assoc 2 (entget hedef)))      ; gercek tanim adi
           bp    (cdr (assoc 10 (tblsearch "BLOCK" ad)))
           M     (_UB:Identity)
     )
     ;; Hedef blogun cizimdeki konumu: distan hedefe kadar donusumlerin carpimi
     (foreach r (reverse (cdr refs))
       (setq M (_UB:MxM M (_UB:InsMat r)))
     )
     (princ (strcat "\nAciliyor: " (_UB:BlokAdi hedef)))
     ;; Gecici INSERT: taban noktasinda, olcek 1, aci 0 -> blok koordinati = WCS
     (entmake (list '(0 . "INSERT") (cons 2 ad) (cons 10 bp)
                    '(41 . 1.) '(42 . 1.) '(43 . 1.) '(50 . 0.)
                    '(210 0. 0. 1.)))
     (setq tmp (entlast)
           *UB:TmpIns* tmp
           res (vl-catch-all-apply 'vla-TransformBy
                 (list (vlax-ename->vla-object tmp) (vlax-tmatrix M))))
     (if (vl-catch-all-error-p res)
       (progn
         (_UB:TmpSil)
         (princ (strcat "\nBlok konumlandirilamadi (esit olmayan olcek olabilir): "
                        (vl-catch-all-error-message res)))
       )
       (progn
         ;; Gecici INSERT'i on-secim olarak ver, -REFEDIT tiklama noktasi istemesin
         (setq pf (getvar "PICKFIRST"))
         (setvar "PICKFIRST" 1)
         (sssetfirst nil (ssadd tmp))
         (command "_.-REFEDIT")
         ;; On-secim kullanilmadiysa referansi entity adiyla ver
         (if (wcmatch (strcase (getvar "LASTPROMPT")) "*REFERENCE*")
           (command tmp)
         )
         (if (> (getvar "CMDACTIVE") 0) (command "_Ok"))
         ;; Kalan sorular varsayilanla (nesne secimi: All, attribute: No)
         (while (> (getvar "CMDACTIVE") 0) (command ""))
         (setvar "PICKFIRST" pf)
         (if (= "" (getvar "REFEDITNAME"))
           (progn (_UB:TmpSil) (princ "\nREFEDIT acilamadi."))
           (princ (strcat "\nREFEDIT acik: " (getvar "REFEDITNAME")
                          "  (REFCLOSE ile kapatinca gecici blok silinir)"))
         )
       )
     )
    )
  )
  (princ)
)

;;; ------------------------------------------------------------------
;;; Komut: USTXREF
;;; Tiklanan nesnenin ait oldugu xref'in adini yazdirir.
;;; Ic ice xref'te ust xref'i, ana (en distaki) xref'i ve zinciri de verir.
;;; Ornek: ANA.dwg > KAT.dwg > (blok) > (cizgi)
;;;   Cizgiye tiklanirsa -> Xref: KAT , Ust xref: ANA , Zincir: ANA > KAT

;; INSERT bir xref'e mi ait? (BLOCK tablo kaydinda 70 kodu bit 4)
(defun _UB:XrefMi (ins / bl)
  (and (setq bl (tblsearch "BLOCK" (cdr (assoc 2 (entget ins)))))
       (= 4 (logand 4 (cdr (assoc 70 bl)))))
)

;; Ic ice xref adlari "ANA|KAT" seklindedir; son parcayi dondurur
(defun _UB:KisaAd (ad / p)
  (if (setq p (vl-string-position 124 ad nil t))
    (substr ad (+ p 2))
    ad
  )
)

;; Xref adi + (overlay) + dosya yolu
(defun _UB:XrefBilgi (ins / ad bl yol)
  (setq ad  (cdr (assoc 2 (entget ins)))
        bl  (tblsearch "BLOCK" ad)
        yol (cdr (assoc 1 bl)))
  (strcat (_UB:KisaAd ad)
          (if (= 8 (logand 8 (cdr (assoc 70 bl)))) " [overlay]" "")
          (if (and yol (/= yol "")) (strcat "  (" yol ")") ""))
)

;; UXREF ve UXLAYER ortak govdesi
(defun _UB:Xref (katmanli / sel refs xrefs zincir bilgi)
  (if (setq sel (nentsel "\nXref icindeki nesneyi secin: "))
    (progn
      (setq refs  (_UB:Refs sel)                               ; icten disa
            xrefs (vl-remove-if-not '_UB:XrefMi refs))          ; sadece xref'ler
      (defun bilgi (r) (strcat (_UB:XrefBilgi r) (_UB:KatmanEki r katmanli)))
      (if katmanli (_UB:NesneKatmaniYaz (car sel) refs))
      (cond
        ((null xrefs)
         (princ "\nSecilen nesne bir xref icinde degil.")
        )
        (t
         (princ (strcat "\nNesnenin xref'i : " (bilgi (car xrefs))))
         (if (cdr xrefs)
           (princ (strcat "\nUst xref        : " (bilgi (cadr xrefs))
                          "\nAna xref        : " (bilgi (last xrefs))))
           (princ "\nUst xref yok (xref dogrudan cizime eklenmis).")
         )
         ;; Xref zinciri (disten ice)
         (setq zincir (mapcar '(lambda (r)
                                 (strcat (_UB:KisaAd (cdr (assoc 2 (entget r))))
                                         (_UB:KatmanEki r katmanli)))
                              (reverse xrefs)))
         (princ "\nXref zinciri    : ")
         (princ (car zincir))
         (foreach n (cdr zincir) (princ (strcat " > " n)))
         ;; Bloklar dahil tam hiyerarsi, xref'ler isaretli
         (princ "\nHiyerarsi       : ")
         (setq zincir
                (mapcar '(lambda (r)
                           (strcat
                             (if (_UB:XrefMi r)
                               (strcat (_UB:KisaAd (cdr (assoc 2 (entget r)))) " [xref]")
                               (_UB:KisaAd (_UB:BlokAdi r)))
                             (_UB:KatmanEki r katmanli)))
                        (reverse refs)))
         (princ (car zincir))
         (foreach n (cdr zincir) (princ (strcat " > " n)))
        )
      )
    )
    (princ "\nNesne secilmedi.")
  )
  (princ)
)

;; Komut: UXREF
(defun c:UXREF () (_UB:Xref nil))

;; Komut: UXLAYER - UXREF + katman bilgisi
(defun c:UXLAYER () (_UB:Xref t))

(princ "\nUstBlok yuklendi. Komutlar: USTBLOK, UBLAYER, EDITNESTEDBLOCK, UXREF, UXLAYER")
(princ)
