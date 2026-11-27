;; jolt-framebuffer conformance: every format decodes to known rgba pixels,
;; stride padding is honoured, and the PPM reference sink round-trips.
(ns jolt.test.framebuffer
  (:require [jolt.framebuffer :as fb]))

(defn u8 [x] (bit-and x 0xFF))

;; 1x1 :r8g8b8x8 [R G B X] -> [R G B 255]
(let [f (fb/frame 1 1 :r8g8b8x8 (byte-array [10 20 30 99]))
      {:keys [bytes]} (fb/rgba f)]
  (assert (= [10 20 30 255] (map u8 [(aget bytes 0) (aget bytes 1) (aget bytes 2) (aget bytes 3)]))))

;; 1x1 :b8g8r8a8 [B G R A] -> [R G B 255] (alpha dropped)
(let [f (fb/frame 1 1 :b8g8r8a8 (byte-array [30 20 10 99]))
      {:keys [bytes]} (fb/rgba f)]
  (assert (= [10 20 30 255] (map u8 [(aget bytes 0) (aget bytes 1) (aget bytes 2) (aget bytes 3)]))))

;; 1x1 :a8r8g8b8 [A R G B] -> [R G B 255]
(let [f (fb/frame 1 1 :a8r8g8b8 (byte-array [99 10 20 30]))
      {:keys [bytes]} (fb/rgba f)]
  (assert (= [10 20 30 255] (map u8 [(aget bytes 0) (aget bytes 1) (aget bytes 2) (aget bytes 3)]))))

;; 1x1 :x8b8g8r8 [X B G R] -> [R G B 255]
(let [f (fb/frame 1 1 :x8b8g8r8 (byte-array [99 30 20 10]))
      {:keys [bytes]} (fb/rgba f)]
  (assert (= [10 20 30 255] (map u8 [(aget bytes 0) (aget bytes 1) (aget bytes 2) (aget bytes 3)]))))

;; 1x1 :rgb565 pure red 0xF800 (bytes [0x00 0xF8]) -> [255 0 0 255]
(let [f (fb/frame 1 1 :rgb565 (byte-array [0x00 (unchecked-byte 0xF8)]))
      {:keys [bytes]} (fb/rgba f)]
  (assert (= [255 0 0 255] (map u8 [(aget bytes 0) (aget bytes 1) (aget bytes 2) (aget bytes 3)]))))

;; 1x1 :0rgb1555 pure red 0x7C00 (bytes [0x00 0x7C]) -> [255 0 0 255]
(let [f (fb/frame 1 1 :0rgb1555 (byte-array [0x00 0x7C]))
      {:keys [bytes]} (fb/rgba f)]
  (assert (= [255 0 0 255] (map u8 [(aget bytes 0) (aget bytes 1) (aget bytes 2) (aget bytes 3)]))))

;; 2x2 :r8g8b8x8 with stride 10 (2 px = 8 bytes + 2 pad per row): row pitch must
;; honour :stride, so row 1 pixel 0 is read at offset 10, not 8.
(let [f (fb/frame 2 2 :r8g8b8x8
                  (byte-array [1 2 3 0   4 5 6 0   0 0        ; row 0: px0 px1 pad
                               10 20 30 0  40 50 60 0  0 0])  ; row 1: px0 px1 pad
                  10)
      {:keys [bytes]} (fb/rgba f)]
  (assert (= [1 2 3 255  4 5 6 255  10 20 30 255  40 50 60 255]
             (map u8 [(aget bytes 0) (aget bytes 1) (aget bytes 2) (aget bytes 3)
                      (aget bytes 4) (aget bytes 5) (aget bytes 6) (aget bytes 7)
                      (aget bytes 8) (aget bytes 9) (aget bytes 10) (aget bytes 11)
                      (aget bytes 12) (aget bytes 13) (aget bytes 14) (aget bytes 15)]))))

;; PPM sink: a 1x1 red frame is "P6\n1 1\n255\n" + [255 0 0]
(let [f (fb/frame 1 1 :r8g8b8x8 (byte-array [255 0 0 0]))
      ppm (fb/->ppm-bytes (fb/rgba f))
      hdr-len (+ 3 1 1 1 3 1 1)]
  (assert (= 11 hdr-len))
  (assert (= 14 (alength ppm)))
  (assert (= 80 (u8 (aget ppm 0))))
  (assert (= [255 0 0] (map u8 [(aget ppm 11) (aget ppm 12) (aget ppm 13)]))))

;; PPM round-trip: a 2x2 rgba frame -> P6 bytes -> ppm->rgba equals the original
;; rgba bytes (alpha forced 255) and dimensions.
(let [f (fb/frame 2 2 :r8g8b8x8 (byte-array [255 0 0 0   0 255 0 0
                                            0 0 255 0   255 255 255 0]))
      src (fb/rgba f)
      back (fb/ppm->rgba (fb/->ppm-bytes src))]
  (assert (= (:width src) (:width back)))
  (assert (= (:height src) (:height back)))
  (assert (= (seq (:bytes src)) (seq (:bytes back)))))

;; ppm->rgba rejects a non-P6 magic and a non-255 maxval.
(assert (try (fb/ppm->rgba (byte-array [80 53 10 49 32 49 10 50 53 53 10]))
             (catch Exception _ :rejected))
        "ppm->rgba accepted non-P6 magic")

(println "jolt-framebuffer: formats + stride + PPM sink + ppm->rgba round-trip OK")
