;; A collector is local to one kd-tree. Only rotate/translate instances,
;; since a Bound's index is in the coordinates it was built in.
(define et-parts '())
(define et-head-count 0)
(define et-fine #f)
(define et-ultra #f)
(define (et-put obj) (set! et-parts (cons obj et-parts)))
(define (et-pack build)
  (let ((saved et-parts) (heads et-head-count))
    (set! et-head-count 0)
    (set! et-parts '())
    (build)
    (let ((group (cons (make-bound et-parts) et-head-count)))
      (set! et-head-count heads)
      (set! et-parts saved)
      group)))
;; Count physical head placements including all repeated instances.
(define (et-copy group)
  (set! et-head-count (+ et-head-count (cdr group)))
  (make-instance (car group) et-iron))
(define (et-repeat n f)
  (do ((i 0 (+ i 1))) ((>= i n)) (f i)))
(define (et-signs f) (f -1) (f 1))
(define (et-four build)
  (let ((group (et-pack build)))
    (et-repeat 4 (lambda (i) (et-put (rotate (et-copy group) y-axis (* 90 i)))))))
(define (et-up p h) (v+ p (vector 0 h 0)))
(define (et-block p w h d mat)
  (let ((r (vector (* .5 w) (* .5 h) (* .5 d))))
    (et-put (make-solid-box (v- p r) (v+ p r) mat))))
(define (et-rod a b r mat) (et-put (make-cylinder a b r mat)))
(define (et-ball p r mat) (et-put (make-sphere p r mat)))

;; Local X follows the member. Project the requested face normal onto
;; its cross-section. This also handles the compound rake at the feet.
(define (et-frame a b normal f)
  (let* ((x (vnormalize (v- b a)))
         (ref (if (> (abs (vdot x normal)) .999)
                  (if (< (abs (.x x)) .9) x-axis y-axis) normal))
         (y (vnormalize (vcrossproduct ref x)))
         (z (vcrossproduct x y)))
    (f (lambda (p) (v+ a (v+ (vscale x (.x p))
                              (v+ (vscale y (.y p)) (vscale z (.z p))))))
       (lambda (obj) (translate (orient obj x y z) a))
       (vdist a b))))
(define (et-head-object p r mat)
  (set! et-head-count (+ et-head-count 1))
  (make-sphere p r mat))
(define et-strip #f)
(define (et-head-strip)
  (et-pack (lambda ()
    (et-repeat 10 (lambda (i) (et-put (et-head-object (vector (* i et-pitch) 0 0) et-head et-edge)))))))
(define (et-rivets frame len y z)
  (let* ((n (inexact->exact (floor (/ len et-pitch))))
         (start (* .5 (- len (* (- n 1) et-pitch)))))
    (do ((i 0 (+ i 10))) ((>= i n))
      (let ((x (+ start (* et-pitch i))))
        (if (<= (+ i 10) n)
            (et-put (frame (translate (et-copy et-strip) (vector x y z))))
            (et-repeat (- n i) (lambda (j)
              (et-put (frame (et-head-object (vector (+ x (* et-pitch j)) y z)
                                          et-head et-edge))))))))))

;; Built-up sections. h across the face, d through it. The heavy chord
;; is a hollow box with four longitudinal cover angles, not a solid bar.
(define (et-member a b normal h d kind mat)
  (et-frame a b normal
    (lambda (point frame len)
      (define (plate y z dy dz metal)
        (et-put (frame (make-solid-box
          (vector -.006 (- y (* .5 dy)) (- z (* .5 dz)))
          (vector (+ len .006) (+ y (* .5 dy)) (+ z (* .5 dz))) metal))))
      (let* ((t (if (eq? kind 'box) (if (> h .6) .017 .012)
                    (min .018 (* .12 h) (* .15 d))))
             (u (* .5 (- h t))) (v (* .5 (- d t))))
        (cond
          ((or (not et-fine) (eq? kind 'flat)) (plate 0 0 h d mat))
          ((eq? kind 'box)
           (et-signs (lambda (s)
             (plate (* s u) 0 t d mat)
             (plate 0 (* s v) h t mat)
             ;; XXXI, XXVII-XXVIII. Projecting 200 x 12 centre fins
             ;; and the two legs of each 100 x 100 x 12 inner angle.
             (if (and (> h .6) et-ultra)
               (begin
                 ;; Leave room for the end gussets.
                 (if (> len 3)
                   (et-put (frame (make-solid-box
                     (vector 1.36 -.006 (* s v))
                     (vector (- len 1.36) .006 (* s (+ v .20))) mat))))
                 (plate (* s (+ u .10)) 0 .20 .012 mat)))
             (et-signs (lambda (k)
               (let ((y (* s (- u .055))) (z (* k (+ v t))))
                 (plate y z .12 t et-edge)
                 (plate (* s (- u .015)) (* k (- v .058)) .012 .1 mat)
                 (plate (* s (- u .058)) (* k (- v .015)) .1 .012 mat)
                 (plate (* s (+ u t)) (* k (- v .055)) t .12 et-edge)
                 (if et-ultra
                   (begin (et-rivets frame len y (* k (+ v (* 1.45 t))))
                          (et-rivets frame len (* s (+ u (* 1.45 t))) (* k (- v .055)))))))))))
          (else
            (plate 0 (if (or (eq? kind 'U) (eq? kind 'L)) (- v) 0) h t mat)
            (plate u 0 t d et-edge)
            (if (or (eq? kind 'I) (eq? kind 'U)) (plate (- u) 0 t d et-edge))
            ;; Angle cleats carry flange shear into the web. Rivet
            ;; the flange legs separately from the transverse web row.
            (if (and (> h .19) (>= d .15) (eq? kind 'I))
              (et-signs (lambda (s)
                (et-signs (lambda (k)
                  (plate (* s (- u (* .5 t) .004)) (* k .037) .008 .070 mat)
                  (plate (* s (- u .038)) (* k (+ (* .5 t) .004)) .064 .008 mat)
                  (if et-ultra
                    (begin
                      (et-rivets frame len (* s (- u .045)) (* k (+ (* .5 t) .008)))
                      (et-rivets frame len (* s (+ u (* .5 t))) (* k .046))))))))
              (if (and et-ultra (> h .19))
                (et-signs (lambda (s)
                  (et-rivets frame len (* s (- u .042))
                    (if (or (eq? kind 'U) (eq? kind 'L))
                        (- v (* .46 t)) (* .46 t)))))))))))))
(define (et-beam a b n h d) (et-member a b n h d 'I et-iron))
(define (et-flat a b n h d) (et-member a b n h d 'flat et-iron))

(define (et-gusset p n width)
  (et-frame (v- p (vscale (if (> (abs (.x n)) .9) z-axis x-axis) (* .5 width)))
            (v+ p (vscale (if (> (abs (.x n)) .9) z-axis x-axis) (* .5 width))) n
    (lambda (point frame len)
      (let ((h (* .40 width)))
        (et-put (frame (make-solid-box (vector 0 (- h) -.016)
                                       (vector len h .016) et-iron)))
        (if et-ultra
          (et-signs (lambda (s)
            (et-signs (lambda (k)
              (et-rivets frame len (* s (- h .06)) (* k .014)))))))))))

;; Plate IX figs. 10-17. Side gusset, with scallops between the three
;; tongues and a pair of angle cleats tying the outer sheet to the web.
;; X is along the transom, Y up the raked face, Z outwards.
(define (et-splice p q slope)
  (let* ((towards (if (< (.x p) (.x q)) 1 -1))
         (axis (vnormalize (vector (- slope) 1 (- slope))))
         (normal (vnormalize (v- z-axis (vscale axis (.z axis)))))
         (across (vnormalize (vcrossproduct y-axis normal)))
         (vertical (vcrossproduct normal across)))
    (define (place obj)
      (translate (orient obj across vertical normal) p))
    (define (punch y)
      (make-cylinder (vector (* towards .915) y .33)
                     (vector (* towards .915) y .60) .245))
    (et-put (place
      (make-difference
        (make-solid-box (vector (* towards -.29) -1.02 .417)
                        (vector (* towards 1.06) 1.02 .445))
        (make-union (punch .565) (punch -.565)) et-iron)))
    (et-signs (lambda (k)
      (let ((y (* k .303)))
        (et-put (place (make-solid-box (vector (* towards .48) y -.08)
                                       (vector (* towards 1.35) (+ y .021) .454) et-edge)))
        (et-put (place (make-solid-box (vector (* towards .07) (- y .052) .445)
                                       (vector (* towards 1.35) (+ y .068) .467) et-edge)))
        (if et-ultra
          (begin
            (et-repeat 11 (lambda (j)
              (et-put (place (et-head-object (vector (* towards (+ .10 (* j .116))) y .466)
                                          et-head et-edge)))))
            (et-repeat 17 (lambda (j)
              (et-put (place (et-head-object (vector (* k .21) (- (* j .119) .952) .444)
                                          et-head et-edge)))))
            (et-repeat 6 (lambda (j)
              (let ((x (* towards (+ .35 (* .121 j)))))
                (et-put (place (et-head-object (vector x (* k .952) .444) et-head et-edge)))
                (et-put (place (et-head-object (vector x (* k (+ .49 (* j .073))) .444)
                                            et-head et-edge)))))))))))))

;; Plate XXXI sections I-X. Corner c has two laminated 500 mm legs.
;; Central b/d has an 8 mm web, a 10 mm table and returned edges.
(define (et-upper-chord a b i corner)
  (if (not et-fine) (et-flat a b z-axis .36 .36)
    (et-frame a b z-axis
      (lambda (p frame len)
        (define (sheet y z h d)
          (et-put (frame (make-solid-box
            (vector -.005 (- y (* .5 h)) (- z (* .5 d)))
            (vector (+ len .005) (+ y (* .5 h)) (+ z (* .5 d))) et-iron))))
        (if corner
          (let ((layers (cond ((= i 28) '(.013 .012))
                              ((>= i 22) '(.013 .012 .007))
                              ((>= i 20) '(.013 .012 .012 .011))
                              (else '(.013 .013 .013 .012))))
                (edge -.25))
            (for-each (lambda (t)
              (sheet (+ edge (* .5 t)) 0 t .5)
              (sheet 0 (- (+ edge (* .5 t))) .5 t)
              (set! edge (+ edge t))) layers)
            (sheet (+ edge .006) -.20 .012 .10)
            (sheet (+ edge .05) -.244 .1 .012)
            (sheet .20 (- (- edge) .006) .1 .012)
            (sheet .244 (- (- edge) .05) .012 .1)
            (if et-ultra (et-signs (lambda (s)
              (et-rivets frame len (* s .18) .248)
              (et-rivets frame len -.248 (* s .18))))))
          (begin
            (sheet 0 0 .008 .5)
            (sheet 0 .245 .50 .010)
            (sheet 0 -.245 .20 .010)
            (et-signs (lambda (s)
              (sheet (* s .245) .195 .010 .1)
              (sheet (* s .009) -.20 .01 .10)
              (if et-ultra (et-rivets frame len (* s .19) .249))))))))))
