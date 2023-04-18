;motor should be able to spin to run identificaion: use sensorless mode
; ///////////////////////////////////////////////////////////////////////////////////
;                            STEP 1: identify offsets
; ///////////////////////////////////////////////////////////////////////////////////

;Identification duty: the motor should speed properly during the identification
(def test-duty 0.1);

;Iinitial SinCos parameters
(def s-amp 1.0)
(def c-amp 1.0)

(def s-ofs 0.0)
(def c-ofs 0.0)

;Init variables
(def raw-sin (get-adc 0))
(def raw-cos (get-adc 1))


;Declare filters
(define filtersincos-const 0.00001);0.000001
(define filtercos (lambda (val sample)
    (- val (* filtersincos-const (- val sample)))
))
(define filtersin (lambda (val sample)
    (- val (* filtersincos-const (- val sample)))
))

;Rough identification of offsets and amplitude: get max and min on a few sin/cos cycles
(def max-cos raw-cos)
(def max-sin raw-sin)
(def min-cos raw-cos)
(def min-sin raw-sin)
(looprange i 0 3000
    (progn
        (set-duty test-duty)
        (def raw-sin (get-adc 0))
        (def raw-cos (get-adc 1))
        (if (> raw-cos max-cos) (define max-cos raw-cos))
        (if (> raw-sin max-sin) (define max-sin raw-sin))
        (if (< raw-cos min-cos) (define min-cos raw-cos))
        (if (< raw-sin min-sin) (define min-sin raw-sin))
    )
)
(set-duty 0)
; Rough identified offsets and amplitude 
(define calc-s-ofs (/ (+ max-sin min-sin) 2))
(define calc-c-ofs (/ (+ max-cos min-cos) 2))
(define calc-s-amp (/ (- max-sin min-sin) 2))
(define calc-c-amp (/ (- max-cos min-cos) 2))
;Init plots
(plot-init "time" "V")
(plot-add-graph "calc-s-ofs")
(plot-add-graph "calc-c-ofs")
;(plot-add-graph "out-sin")
;(plot-add-graph "out-cos")
;compute fine offsets by time filtering signals
(define timezero (systime))
(define time (/(- (systime) timezero) 10000.0))
(looprange i 0 2000
    (progn
        (set-duty test-duty)
        (def raw-sin (get-adc 0))
        (def raw-cos (get-adc 1))                                            
        (define calc-c-ofs (filtercos calc-c-ofs raw-cos));time filtering the sin/cos value gives a mean value taken as offset
        (define calc-s-ofs (filtersin calc-s-ofs raw-sin))
        (def out-sin (/ (- raw-sin s-ofs) s-amp))
        (def out-cos (/ (- raw-cos c-ofs) c-amp))
        (plot-set-graph 0)
        (plot-send-points (/(- (systime) timezero) 10000.0) calc-s-ofs)
        (plot-set-graph 1)
        (plot-send-points (/(- (systime) timezero) 10000.0) calc-c-ofs)
        ;(plot-set-graph 2)
        ;(plot-send-points (/(- (systime) timezero) 10000.0) out-sin)
        ;(plot-set-graph 3)
        ;(plot-send-points (/(- (systime) timezero) 10000.0) out-cos)

    )
)
(set-duty 0)
(sleep 1)
; Offsets identified and amplitude roughly identified
; ///////////////////////////////////////////////////////////////////////////////////
;                              STEP 2 : identify phase 
; ///////////////////////////////////////////////////////////////////////////////////

;Init plots
(plot-init "time" "deg")
(plot-add-graph "tmp-phase")
(plot-add-graph "phase")

; get previously computed values
(def s-ofs calc-s-ofs)
(def c-ofs calc-c-ofs)
(def s-amp calc-s-amp)
(def c-amp calc-c-amp)

(def temp-sc-phase 0)
(def sc-phase 0)
(def triggerzone 0.05)

;setup filter
(define filterphase-const 0.01)
(define filterphase (lambda (val sample)
    (- val (* filterphase-const (- val sample)))
))

(define timezero (systime))
(define time (/(- (systime) timezero) 10000.0))
(looprange i 0 5000
    (progn
        (set-duty test-duty);
        (def raw-sin (get-adc 0))
        (def raw-cos (get-adc 1))
        (def out-sin (/ (- raw-sin s-ofs) s-amp))
        (def out-cos (/ (- raw-cos c-ofs) c-amp))
        ;identify phase by waiting for sin = 1, deducing phase from cos = -sin(phase)
        (if (and (< (- 1 triggerzone) out-sin) (> (+ 1 triggerzone) out-sin)) 
            (progn
                (define temp-sc-phase (* -57.295779513 (asin out-cos)))
                (define sc-phase (filterphase sc-phase temp-sc-phase))
            )
        )
        ;identify phase by waiting for sin = -1 deducing phase from cos = sin(phase)
        (if (and (< (- -1 triggerzone) out-sin) (> (+ -1 triggerzone) out-sin)) 
            (progn
                (define temp-sc-phase (* 57.295779513 (asin out-cos)))
                (define sc-phase (filterphase sc-phase temp-sc-phase))
            )
        )
        (plot-set-graph 0)
        (plot-send-points (/(- (systime) timezero) 10000.0) temp-sc-phase)
        (plot-set-graph 1)
        (plot-send-points (/(- (systime) timezero) 10000.0) sc-phase)
    )
)
(set-duty 0)

;Calc phase compensation parameters
(def theta (* sc-phase 0.01745329251))
(def sintheta (sin theta))
(def costheta (cos theta))
(sleep 1)
; ///////////////////////////////////////////////////////////////////////////////////
;                     STEP 3: fine amplitude identification
; ///////////////////////////////////////////////////////////////////////////////////

(def zerozone 0.075)
(define maxcos (get-adc 0)) ;TODO remove
(define mincos (get-adc 1)) ;TODO remove

;initialize filtered value based on rough identification
(define maxsinfilt s-amp)
(define minsinfilt (* s-amp -1))
(define maxcosfilt c-amp)
(define mincosfilt (* c-amp -1))

;reset aplitudes to 1
(def s-amp 1.0)
(def c-amp 1.0)


; Setup filters
(define filtermaxmincossin-const 0.05)
(define filtermaxcos (lambda (val sample)
    (- val (* filtermaxmincossin-const (- val sample)))
))
(define filtermincos (lambda (val sample)
    (- val (* filtermaxmincossin-const (- val sample)))
))
(define filtermaxsin (lambda (val sample)
    (- val (* filtermaxmincossin-const (- val sample)))
))
(define filterminsin (lambda (val sample)
    (- val (* filtermaxmincossin-const (- val sample)))
))


;Init plots
(plot-init "time" "V")
(plot-add-graph "calc-s-amp")
(plot-add-graph "calc-c-amp")

(define timezero (systime))
(define time (/(- (systime) timezero) 10000.0))
(looprange i 0 4000
    (progn
        (set-duty test-duty)
        (def raw-sin (get-adc 0))
        (def raw-cos (get-adc 1))
        (def out-sin (/ (- raw-sin s-ofs) s-amp))
        (def out-cos (/ (- raw-cos c-ofs) c-amp))
        (def out-cos (/ (+ out-cos (* out-sin sintheta)) costheta))

        (if (and (> zerozone (abs out-sin)) (> out-cos 0)) (define maxcos out-cos))
        (if (and (> zerozone (abs out-sin)) (< out-cos 0)) (define mincos out-cos))
        
        (if (and (> zerozone (abs out-sin)) (> out-cos 0)) (define maxcosfilt (filtermaxcos maxcosfilt out-cos)))
        (if (and (> zerozone (abs out-sin)) (< out-cos 0)) (define mincosfilt (filtermincos mincosfilt out-cos)))
        (define calc-c-amp (/ (- maxcosfilt mincosfilt) 2))
        

        (if (and (> zerozone (abs out-cos)) (> out-sin 0)) (define maxsin out-sin))
        (if (and (> zerozone (abs out-cos)) (< out-sin 0)) (define minsin out-sin))
        
        (if (and (> zerozone (abs out-cos)) (> out-sin 0)) (define maxsinfilt (filtermaxsin maxsinfilt out-sin)))
        (if (and (> zerozone (abs out-cos)) (< out-sin 0)) (define minsinfilt (filterminsin minsinfilt out-sin)))
        (define calc-s-amp (/ (- maxsinfilt minsinfilt) 2))

        (plot-set-graph 0)
        (plot-send-points (/(- (systime) timezero) 10000.0) calc-s-amp)
        (plot-set-graph 1)
        (plot-send-points (/(- (systime) timezero) 10000.0) calc-c-amp)
    )
)
(set-duty 0)
(sleep 1)
; ///////////////////////////////////////////////////////////////////////////////////
;                         STEP 4: Check calibration
; ///////////////////////////////////////////////////////////////////////////////////
(plot-init "sin" "cos")
(plot-add-graph "sincos")
(plot-add-graph "sincos module")

;Module mean and 
(def modvar 0)
(def modmean 0)

; get previously computed values
(def s-ofs calc-s-ofs)
(def c-ofs calc-c-ofs)
(def s-amp calc-s-amp)
(def c-amp calc-c-amp)

(define timezero (systime))
(define time (/(- (systime) timezero) 10000.0))

(define timezero (systime))
(define time (/(- (systime) timezero) 10000.0))
(looprange i 0 2000
    (progn
        (set-duty test-duty)
        (def raw-sin (get-adc 0))
        (def raw-cos (get-adc 1))
        (def out-sin (/ (- raw-sin s-ofs) s-amp))
        (def out-cos (/ (- raw-cos c-ofs) c-amp))
        (def out-cos (/ (+ out-cos (* out-sin sintheta)) costheta))
        (def out-mod (sqrt (+ (* out-sin out-sin) (* out-cos out-cos))))
        (def modmean (+ modmean out-mod))
        (def modvar (+ modvar (* (- out-mod 1) (- out-mod 1))))
        (plot-set-graph 0)
        (plot-send-points out-sin out-cos)
        (plot-set-graph 1)
        (plot-send-points (/(- (systime) timezero) 10000.0) out-mod)
    )
)
(def modmean (/ modmean 2001))
(def modvar (/ modvar 2001))
(set-duty 0)

(print "FINAL IDENTFIED PARAMETERS: Please check result in Realtime Data plot")
(print "s-amp:")
(print s-amp)
(print "c-amp:")
(print c-amp)
(print "s-ofs:")
(print s-ofs)
(print "c-ofs:")
(print c-ofs)
(print "phase:")
(print sc-phase)
(print "module mean:")
(print modmean)
(print "module variance:")
(print modvar)
(if (< (abs (- modmean 1)) 0.01)
    (progn
        (foc-beep 440 0.2 3)
        (foc-beep 600 0.25 3)
        (print "Module mean check ok, setting values.")
        (conf-set 'sin-amp s-amp)
        (conf-set 'cos-amp c-amp)
        (conf-set 'sin-offset s-ofs)
        (conf-set 'cos-offset c-ofs)
        (conf-set 'sincos-phase-correction sc-phase)
        (conf-store)
    )
)

(if (> (abs (- modmean 1)) 0.01)
    (progn
        (foc-beep 500 0.2 3)
        (sleep 0.5)
        (foc-beep 500 0.25 3)
        (print "Module mean check failed")
    )
)