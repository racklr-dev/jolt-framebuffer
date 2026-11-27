;; jolt.framebuffer — guest framebuffers as data: one canonical frame value,
;; decoded to flat RGBA, handed to a display-agnostic sink.
;;
;; Extracted and generalised from jolt-libretro/src/libretro/run.clj (whose
;; decode-pixel covered libretro's 0RGB1555/XRGB8888/RGB565). The virtio-gpu
;; scanout formats are libkrun's krun_display_* pixel formats (libkrun_display.h),
;; which are the same UNORM values as virtio_gpu_format_*.
;;
;; A frame is:
;;   {:width  w  :height h  :format :b8g8r8a8  :stride rowbytes  :bytes byte-array}
;; :bytes holds the packed pixels; :stride is bytes per row and may exceed
;; width*bpp (row padding). A frame is pure data — it carries no device, socket
;; or thread. Sources produce frames; sinks consume the rgba output.
;;
;; Alpha is forced to 255 in rgba: these are guest *scanout* formats, and the
;; alpha channel is meaningless for a scanout (libkrun's own GTK example maps
;; every *A* format onto its *X* twin for exactly this reason — treating alpha
;; as opaque avoids white-on-white blending).
;;
;; Byte-signedness: jolt aset into a byte-array stores the low 8 bits, and aget
;; returns a signed byte (-128..127). Read a pixel back with (bit-and x 255) to
;; recover the unsigned 0..255 value.
(ns jolt.framebuffer
  (:require [clojure.string :as str]))

(defn scale5 [v] (bit-or (bit-shift-left v 3) (bit-shift-right v 2)))
(defn scale6 [v] (bit-or (bit-shift-left v 2) (bit-shift-right v 4)))

(def formats
  "Pixel format table: keyword -> {:bpp N :r ro :g go :b bo} for 32-bit packed
  byte orders, or {:bpp 2 :packed :rgb565|:0rgb1555} for the 16-bit formats.
  :r/:g/:b are byte offsets of each channel within a pixel."
  {:b8g8r8a8   {:bpp 4 :r 2 :g 1 :b 0}
   :b8g8r8x8   {:bpp 4 :r 2 :g 1 :b 0}
   :xrgb8888   {:bpp 4 :r 2 :g 1 :b 0}   ; libretro XRGB8888 = bytes B G R X
   :a8r8g8b8   {:bpp 4 :r 1 :g 2 :b 3}
   :x8r8g8b8   {:bpp 4 :r 1 :g 2 :b 3}
   :r8g8b8a8   {:bpp 4 :r 0 :g 1 :b 2}
   :r8g8b8x8   {:bpp 4 :r 0 :g 1 :b 2}
   :x8b8g8r8   {:bpp 4 :r 3 :g 2 :b 1}
   :a8b8g8r8   {:bpp 4 :r 3 :g 2 :b 1}
   :rgb565     {:bpp 2 :packed :rgb565}
   :0rgb1555   {:bpp 2 :packed :0rgb1555}})

(defn frame
  "Build a frame. :stride defaults to width*bpp; pass it only when rows are
  padded. Validates the format and that :bytes is long enough."
  [width height format bytes & [stride]]
  (let [{:keys [bpp] :as fmt} (get formats format)]
    (when-not fmt
      (throw (ex-info "unknown pixel format" {:format format :known (keys formats)})))
    (let [s (or stride (* width bpp))]
      (when (< (alength bytes) (* s height))
        (throw (ex-info "frame bytes shorter than stride*height"
                        {:width width :height height :stride s
                         :bytes (alength bytes)})))
      {:width width :height height :format format :stride s :bytes bytes})))

(defn- packed-rgb [packed bytes o]
  (let [lo (bit-and (aget bytes o) 0xFF)
        hi (bit-and (aget bytes (inc o)) 0xFF)
        p (bit-or lo (bit-shift-left hi 8))]
    (case packed
      :rgb565   [(scale5 (bit-and (bit-shift-right p 11) 31))
                 (scale6 (bit-and (bit-shift-right p 5) 63))
                 (scale5 (bit-and p 31))]
      :0rgb1555 [(scale5 (bit-and (bit-shift-right p 10) 31))
                 (scale5 (bit-and (bit-shift-right p 5) 31))
                 (scale5 (bit-and p 31))])))

(defn rgba
  "Decode frame's packed pixels into a flat RGBA byte-array (4*w*h), alpha
  forced to 255. Returns {:width :height :bytes}. Row pitch honours :stride."
  [{:keys [width height format stride bytes]}]
  (let [{:keys [bpp r g b packed]} (get formats format)
        out (byte-array (* 4 width height))]
    (dotimes [row height]
      (let [rowstart (* row stride)]
        (dotimes [col width]
          (let [o (+ rowstart (* col bpp))
                i (* 4 (+ (* row width) col))
                [rr gg bb]
                (if packed
                  (packed-rgb packed bytes o)
                  [(aget bytes (+ o r)) (aget bytes (+ o g)) (aget bytes (+ o b))])]
            (aset out i rr)
            (aset out (+ i 1) gg)
            (aset out (+ i 2) bb)
            (aset out (+ i 3) 255)))))
    {:width width :height height :bytes out}))

(defn ->ppm-bytes
  "The reference sink: a P6 binary PPM (one pixel = 3 bytes, maxval 255) of the
  frame's rgb channels. Good for headless smoke tests and eyeballing a frame."
  [rgba-frame]
  (let [{:keys [width height bytes]} rgba-frame
        hdr (str "P6\n" width " " height "\n255\n")
        hb (.getBytes hdr "US-ASCII")
        out (byte-array (+ (alength hb) (* 3 width height)))]
    (System/arraycopy hb 0 out 0 (alength hb))
    (dotimes [i (* width height)]
      (let [j (* 4 i)
            k (+ (alength hb) (* 3 i))]
        (aset out k (aget bytes j))
        (aset out (+ k 1) (aget bytes (+ j 1)))
        (aset out (+ k 2) (aget bytes (+ j 2)))))
    out))

(defn- ws-byte?
  "A PPM header whitespace octet (space, tab, CR or LF)."
  [b]
  (or (= b 9) (= b 10) (= b 13) (= b 32)))

(defn ppm->rgba
  "Decode the P6 binary PPM `->ppm-bytes` writes back into an rgba frame
  {:width :height :bytes}. Parses the \"P6\nW H\n255\n\" header, then copies the
  packed RGB triples into RGBA with alpha forced to 255. Throws on a wrong magic
  or maxval — only what the reference sink produces is accepted."
  [ppm-bytes]
  (let [n (alength ppm-bytes)]
    (when (or (< n 9)
              (not= (bit-and (aget ppm-bytes 0) 0xFF) 80)   ; 'P'
              (not= (bit-and (aget ppm-bytes 1) 0xFF) 54))  ; '6'
      (throw (ex-info "ppm->rgba: not a P6 PPM" {:bytes n})))
    (letfn [(skip-ws [i]
              (loop [j i]
                (if (and (< j n) (ws-byte? (aget ppm-bytes j)))
                  (recur (inc j))
                  j)))
            (read-int [i]
              (loop [j i acc 0]
                (let [b (bit-and (aget ppm-bytes j) 0xFF)]
                  (if (and (< j n) (<= 48 b) (<= b 57))
                    (recur (inc j) (+ (* acc 10) (- b 48)))
                    [j acc]))))]
      (let [[i1 w] (read-int (skip-ws 2))
            [i2 h] (read-int (skip-ws i1))
            [i3 maxval] (read-int (skip-ws i2))
            px (skip-ws i3)]
        (when-not (= maxval 255)
          (throw (ex-info "ppm->rgba: unsupported maxval" {:maxval maxval})))
        (when (< (- n px) (* 3 w h))
          (throw (ex-info "ppm->rgba: pixel data shorter than width*height*3"
                          {:width w :height h :bytes (- n px)})))
        (let [out (byte-array (* 4 w h))]
          (dotimes [p (* w h)]
            (let [src (+ px (* 3 p))
                  dst (* 4 p)]
              (aset out dst (aget ppm-bytes src))
              (aset out (inc dst) (aget ppm-bytes (inc src)))
              (aset out (+ dst 2) (aget ppm-bytes (+ src 2)))
              (aset out (+ dst 3) 255)))
          {:width w :height h :bytes out})))))
