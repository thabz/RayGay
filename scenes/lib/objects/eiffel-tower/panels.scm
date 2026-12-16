;; VII, IX, XII and XXXI. Laced webs between two angle chords.
(define (et-lattice a b n h bays)
  (if (not et-fine) (et-flat a b n (* h .68) .16)
    (et-frame a b n
      (lambda (p frame len)
        (let* ((gap (* .42 h)) (step (/ len bays))
               (angle (min .10 (* h .2)))
               ;; Straps sit against the backs of the channels.
               (cell (et-pack (lambda ()
                 (et-signs (lambda (s)
                   (let ((y (* s gap)) (z (- -.11 (* s .01))))
                     (et-flat (vector 0 y z) (vector step (- y) z) z-axis
                              (* angle .65) .020)
                     (if et-ultra
                       (begin
                         (et-put (et-head-object (vector 0 y -.132) et-head et-edge))
                         (et-put (et-head-object (vector 0 y -.078) et-head et-edge)))))))
                 (if et-ultra
                   (et-put (et-head-object (vector (* .5 step) 0 -.13) .018 et-edge)))))))
          (et-signs (lambda (s)
            (let ((y (* s gap)))
              (et-member (p (vector 0 y 0)) (p (vector len y 0))
                         (vnormalize (v- (p z-axis) a)) angle .18 'U et-iron))))
          (et-repeat bays (lambda (i)
            (et-put (frame (translate (et-copy cell) (vector (* i step) 0 0)))))))))))

;; Four corners in perimeter order: bottom left/right, top right/left.
(define (et-panel a b c d style bays h i)
  (let* ((n (vnormalize (vcrossproduct (v- b a) (v- d a))))
         (shift (lambda (p k) (v+ p (vscale n k))))
         (mid (lambda (p q) (vlerp p q .5)))
         (lower (vdist a b))
         (centre (vlerp a c (/ lower (+ lower (vdist d c)))))
         (size (vector-ref et-angles i)))
    ;; Stop the full-depth angles at the chord. The thinner splice
    ;; overlaps the remaining length between the diagonal and its seat.
    (define (seat p q)
      (let* ((d (vdist p q))
             (length (* h (if (eq? style 'star) 1.08 .78)))
             (tip (vlerp p q (/ length d))))
        ;; The terminal web extends into the first lacing bay.
        (et-member p (vlerp p q (/ (+ length .26) d)) n
                   (* h .68) (* h .54) 'I et-shadow)
        tip))
    (define (brace p q s)
      (cond
        ((or (not et-fine) (not size))
         (et-lattice (shift p (* s .093)) (shift q (* s .093)) n h bays))
        ((> s 0) (et-trellis (seat p q) (seat q p) n h bays size))
        (else
          ;; Break the crossing strut at the through member.
          (let ((trim (* .54 h)) (count (quotient bays 2)))
            (et-trellis (seat p q) (vlerp centre p (/ trim (vdist centre p))) n h count size)
            (et-trellis (vlerp centre q (/ trim (vdist centre q))) (seat q p) n h
                        (- bays count) size)))))
    (define (pair p q r s) (brace p r 1) (brace q s -1))
    (et-lattice d c n (* h 1.15) bays)
    (cond
      ((or (eq? style 'belt) (eq? style 'lantern))
       (let ((count (if (eq? style 'belt) 4 3)))
         (et-repeat count (lambda (i)
           (let* ((u (/ i count)) (v (/ (+ 1 i) count))
                  (p (vlerp a b u)) (q (vlerp a b v))
                  (r (vlerp d c v)) (s (vlerp d c u)))
             (et-beam p s n .24 .22)
             (et-member p r n .135 .12 'T et-iron)
             (et-member q s n .135 .12 'T et-iron))))))
      ((eq? style 'split)
       (pair a (mid a b) (mid d c) d)
       (pair (mid a b) b c (mid d c)))
      (else (pair a b c d)))
    (if (or (eq? style 'star) (eq? style 'fork) (eq? style 'split))
      (et-lattice (mid a b) (mid d c) n (* .86 h) 12))
    (if (eq? style 'star)
      (et-lattice (mid a d) (mid b c) n (* .8 h) 17))
    (if et-fine
      (et-signs (lambda (k)
        (if (not (or (eq? style 'belt) (eq? style 'lantern) (eq? style 'split)))
            (et-gusset (shift centre (* k (if size (+ (* .5 h) .046) .195))) n (* 1.65 h)))
        (if (not (eq? style 'star)) (et-gusset (shift d (* k .24)) n (* 1.9 h))))))))

(define (et-corner i u v)
  (vector (if u (et-out i) (et-in i)) (et-y i) (if v (et-out i) (et-in i))))
(define (et-band i)
  (let* ((j (- i 1)) (row (et-row i)) (style (vector-ref row 3))
         (bays (vector-ref row 4)) (leg (<= i 17))
         (width (if (<= i 11) .80 .50))
         (h (cond ((<= i 9) .8) ((<= i 11) .62) (else .5)))
         (a (et-corner j #f #t)) (b (et-corner j #t #t))
         (c (et-corner i #t #t)) (d (et-corner i #f #t))
         (e (et-corner j #t #f)) (f (et-corner i #t #f))
         (g (et-corner j #f #f)) (k (et-corner i #f #f)))
    (define (chord p q)
      (et-member p q z-axis width width
        'box et-iron))
    (if (and et-fine (<= i 4))
      (let ((slope (/ (- (.z b) (.z c)) (- (.y c) (.y b)))))
        (et-splice c d slope)
        (et-splice d c slope)))
    (if (> i 18)
      (begin
        (et-upper-chord b c i #t)
        (et-upper-chord a d i #f))
      (begin (chord b c) (chord a d)))
    (if (<= i 18) (chord e f))
    (et-panel a b c d style bays h i)
    (et-panel b e f c style bays h i)
    (if leg
      (begin
        (if (<= i 11) (chord g k))
        (if (<= i 11)
          (begin (et-panel e g k f style bays h i)
                 (et-panel g a d k style bays h i))
          (et-panel e a d f style bays h i))
        (if et-fine
          (begin
            ;; Corner ties leave a clear diagonal lift way, VIII fig. 1.
            (if (<= i 11)
              (for-each (lambda (p)
                (et-beam (vlerp p c .29) (vlerp p k .29) y-axis .28 .23))
                (list d f))
              (et-beam d f y-axis .28 .23))))))
    ;; Crosses in the narrowing interval between adjacent legs.
    (if (and (>= i 10) (<= i 16))
      (let ((l (vector (- (.x a)) (.y a) (.z a)))
            (r (vector (- (.x d)) (.y d) (.z d))))
        (et-beam l d z-axis .18 .14)
        (et-beam a r z-axis .18 .14)
        (et-beam r d z-axis .23 .21)))
    (if (and (> i 17) et-fine)
      (et-member d f y-axis .18 .16 'U et-shadow))))
(define (et-frame-tower)
  (do ((i 1 (+ i 1))) ((> i 29))
    (et-four (lambda () (et-band i)))))
