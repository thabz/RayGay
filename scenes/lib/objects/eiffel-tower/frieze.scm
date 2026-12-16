;; SETE, Une Tour pleine d'inventions, sheet 9. Unaccented capitals.
(define et-names
  '(("SEGUIN" "LALANDE" "TRESCA" "PONCELET" "BRESSE" "LAGRANGE"
     "BELANGER" "CUVIER" "LAPLACE" "DULONG" "CHARLES" "LAVOISIER"
     "AMPERE" "CHEVREUL" "FLACHAT" "NAVIER" "LEGENDRE" "CHAPTAL")
    ("JAMIN" "GAY-LUSSAC" "FIZEAU" "SCHNEIDER" "LE CHATELIER" "BERTHIER"
     "BARRAL" "DE DION" "GOUIN" "JOUSSELIN" "BROCA" "BECQUEREL"
     "CORIOLIS" "CAIL" "TRIGER" "GIFFARD" "PERRIER" "STURM")
    ("CAUCHY" "BELGRAND" "REGNAULT" "FRESNEL" "DE PRONY" "VICAT"
     "EBELMEN" "COULOMB" "POINSOT" "FOUCAULT" "DELAUNAY" "MORIN"
     "HAUY" "COMBES" "THENARD" "ARAGO" "POISSON" "MONGE")
    ("PETIET" "DAGUERRE" "WURTZ" "LE VERRIER" "PERDONNET" "DELAMBRE"
     "MALUS" "BREGUET" "POLONCEAU" "DUMAS" "CLAPEYRON" "BORDA"
     "FOURIER" "BICHAT" "SAUVAGE" "PELOUZE" "CARNOT" "LAME")))
(define (et-inscriptions)
  (et-repeat 4 (lambda (face)
    (et-repeat 18 (lambda (i)
      (let* ((name (list-ref (list-ref et-names face) i))
             (obj (make-text name "HelveticaBold.ttf" .49 .043 et-gold))
             (bounds (bounding-box obj))
             (cx (* .5 (+ (.x (car bounds)) (.x (cadr bounds)))))
             (scale-x (min 1 (/ 1.52 cx))))
        (et-put (rotate (translate (scale obj (vector scale-x 1 1))
          (vector (- (* 3.8 (- i 8.5)) (* scale-x cx)) 54.78 34.695))
          y-axis (* -90 face)))))))))
