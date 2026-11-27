# jolt-framebuffer — guest framebuffers as data

One canonical `frame` value, decoded to flat RGBA, handed to a display-agnostic
sink. Extracted and generalised from `jolt-libretro`'s pixel decoder.

```clojure
(require '[jolt.framebuffer :as fb])

(def f (fb/frame 1280 720 :b8g8r8a8 bytes))
(def rgba (fb/rgba f))        ; => {:width 1280 :height 720 :bytes <RGBA byte-array>}
```

## Frame

```clojure
{:width 1280 :height 720 :format :b8g8r8a8 :stride 5120 :bytes <byte-array>}
```

`:bytes` holds packed pixels; `:stride` is bytes per row and may exceed
`width*bpp` (row padding).

## Formats

virtio-gpu scanout formats (libkrun's `KRUN_DISPLAY_FORMAT_*`) and libretro's
pixel formats, all little-endian packed byte orders:

| keyword | bytes per pixel |
|---|---|
| `:b8g8r8a8`, `:b8g8r8x8`, `:xrgb8888` | 4 |
| `:a8r8g8b8`, `:x8r8g8b8` | 4 |
| `:r8g8b8a8`, `:r8g8b8x8` | 4 |
| `:x8b8g8r8`, `:a8b8g8r8` | 4 |
| `:rgb565`, `:0rgb1555` | 2 |

Alpha is forced to 255 in `rgba` — these are guest scanout formats and the
alpha channel is meaningless (libkrun's own GTK example maps every `*A*` format
onto its `*X*` twin for the same reason).

## Sink

A sink is any `(fn [rgba-frame])`. `->ppm-bytes` is the reference sink (P6
binary PPM) for headless smoke tests.

## Run the tests

```sh
jolt run test/jolt/framebuffer_test.clj
```

No FFI, no VM, no external libraries — pure byte work.
