;; One face of a square trellis in member coordinates. X runs along
;; the bar. Each strap sits on the outside of an angle, with a second
;; ply over the crossing. Fasteners at both ends straddle the splice.
(define (et-lace-cell step gap half)
  (et-signs (lambda (k)
    (let* ((y (* k gap)) (z (+ half (if (> k 0) .006 .018)))
           (a (vector 0 y z)) (b (vector step (- y) z)))
      (et-flat a b z-axis .059 .012)
      (if et-ultra
        (begin
          (et-put (et-head-object (vlerp a b .028) .019 et-edge))
          (et-put (et-head-object (vlerp a b .972) .019 et-edge)))))))
  (if et-ultra
    (et-put (et-head-object (vector (* step .5) 0 (+ half .024)) .017 et-edge))))

(define (et-trellis-face len half leg t bays)
  (let* ((step (/ len bays)) (gap (- half (* .5 leg)))
         (cell (et-pack (lambda () (et-lace-cell step gap half)))))
    ;; The return of each L is supplied by its neighbour at 90 degrees.
    (et-signs (lambda (k)
      (et-block (vector (* .5 len) (* k gap) (- half (* .5 t))) len leg t et-iron)))
    (et-repeat bays (lambda (i)
      (et-put (translate (et-copy cell) (vector (* step i) 0 0)))))
    (for-each (lambda (x)
      (et-block (vector x 0 (+ half .032)) .34 (* 2 half) .016 et-shadow)
      (if et-ultra
        (et-signs (lambda (s)
          (et-signs (lambda (k)
            (et-put (et-head-object (vector (+ x (* s .108)) (* k gap) (+ half .04))
                                    et-head et-edge))))))))
      (list .17 (- len .17)))))
(define (et-trellis a b normal h bays size)
  (et-frame a b normal (lambda (p frame len)
    (let ((face (et-pack (lambda ()
        (et-trellis-face len (* h .5) (* .001 (vector-ref size 0))
                         (* .001 (vector-ref size 1)) bays)))))
      (et-repeat 4 (lambda (i)
        (et-put (frame (rotate (et-copy face) x-axis (* 90 i))))))))))
