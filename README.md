# canvas-backend-html

A [`canvas-protocol`](https://github.com/egao1980/canvas-protocol) renderer and text measurer
for the HTML canvas of a browser. Lisp builds a draw list; this backend sends it to JavaScript
in **one call** through [`js-bridge-protocol`](https://github.com/egao1980/js-bridge-protocol),
and `js/html-canvas.js` draws it on a 2D context: an `OffscreenCanvas` in a web worker, or a
canvas of the page.

The system depends on protocols only. Which bridge carries the calls is the application's
choice (in a browser: `js-bridge-backend-miser` through `cl-stack-web-worker`; in tests: the
loopback bridge of `js-bridge-protocol`).

```lisp
(asdf:load-system "canvas-backend-html")

(let ((renderer (canvas-backend-html:make-html-renderer)))
  (canvas-protocol:render-draw-list
   renderer
   (canvas-protocol:chart-draw-list chart :measurer (canvas-protocol:renderer-measurer renderer))
   "main"          ; the name JavaScript attached the canvas under
   :scale 2))      ; pixels a unit: the device pixel ratio
```

```js
// in the worker, after js-bridge.js and html-canvas.js
htmlCanvas.attach('main', offscreenCanvas, { pixelRatio: 2 });
```

## Renderer

| | |
|---|---|
| `make-html-renderer &key bridge measurer` | A renderer. Its measurer is an `html-measurer` on the same bridge unless one is given. |
| `render-draw-list renderer draw-list target &key (scale 1) (clear t)` | `target` is the canvas's name. One `canvas.draw` call. Returns the resolved draw list. `:clear nil` draws over what is there. |
| `encode-draw-list renderer draw-list` | The batch as JSON-ready data, and the resolved draw list. For a page that draws itself, and for tests. |

Every operation of `canvas-protocol`'s draw lists is drawn: shapes, paths with their fill
rule, strokes with caps, joins and dashes, linear and radial gradients, blur, shadows, images,
the transform and clip operations, layers with opacity. All 41 cases of
`canvas-protocol:run-draw-conformance` pass as pixels in a browser.

Refused, with `canvas-protocol:unsupported-draw-operation` and its restarts `skip-operation`
and `use-placeholder`:

- a text with `:direction :rtl` (no bidi layout);
- an image whose source is not an `html-image`.

A failure in JavaScript (no such canvas, no such image, a malformed batch) is
`js-bridge-protocol:js-call-error`; its name is `CanvasMissing`, `ImageMissing` or `BadBatch`.

## Text

Text is **laid out in Lisp and drawn by the browser**, and the two agree because the widths
come from the browser: for each run the browser says where its grapheme clusters end
(`Intl.Segmenter`), how wide each prefix that ends there is (`measureText`), and the font's
ascent and descent. Lisp needs no Unicode tables for it. A request covers all
unmeasured texts at once; `render-draw-list` first measures all texts of the picture, one call
a font. Results are cached by font and text (`html-measurer-cache-limit`, default 4096 runs;
`clear-measurer-cache` after a font has loaded).

| | |
|---|---|
| `make-html-measurer &key bridge cache-limit` | Capabilities `:cluster-boxes :hit-testing :word-ranges`. |
| `prime-measurer measurer style strings` | Measure these strings now, in one call. |
| `measurer-cache-count`, `clear-measurer-cache` | |
| `font-css style` | The CSS `font` value of a text style, e.g. `italic 700 13px "Fira Sans", serif`. |

Lines break by the rules of `canvas-protocol`'s fixed measurer (at spaces, inside a word only
when it alone is too wide), so a layout tested there breaks the same here with other widths.
A line is `size × line-height` high with the font's box in its middle, as in CSS; with no
line height it is ascent plus descent.

Fonts are named by family. Generic families (`serif`, `sans-serif`, `monospace`, `system-ui`
…) are written unquoted. A font file becomes a family with `load-font`:

```lisp
(canvas-backend-html:load-font "Inter" "fonts/inter.woff2"
                               (lambda (family) ...)   ; in a later message: draw again
                               :weight 400 :error-callback (lambda (condition) ...))
```

It uses `FontFace` and the worker's own font set (`self.fonts`); both exist in workers.

## Canvases, images, frames

| | |
|---|---|
| `canvas-info name` | `(:width :height :pixel-ratio)`, width and height in pixels. |
| `resize-canvas name width height` | In pixels. Clears the canvas, as the browser does. |
| `canvas-pixels name &key x y width height` | RGBA octets, width, height. For tests. |
| `make-html-image name width height pixels` | An image from one `(red green blue alpha)` a pixel, to use as the source of `draw-image`. `release-html-image` frees it. |
| `request-frame callback &key bridge` | `callback` gets the time of the browser's next animation frame, in a later message. Returns the call; `js-bridge-protocol:cancel-js-call` cancels it. |

Pixels cross the bridge as octet vectors, not as JSON. The worker has to call
`jsBridge.attach(miser)`; without it they travel as base64. On Miser in headless Chrome 160 (Apple
silicon), medians of 9:

| | 0.1.0, JSON numbers | 0.2.0 | 0.2.0 without `attach` |
|---|---|---|---|
| `canvas-pixels`, 640 × 360 | 2336 ms | 1.3 ms | 678 ms |
| `make-html-image`, 256 × 256 | 672 ms | 19 ms, 18 of them packing the lists in Lisp | 253 ms |

## JavaScript

`js/html-canvas.js` is registered as a JavaScript module of the system
(`js-bridge-protocol:js-modules`); a site's build copies it. It defines `globalThis.htmlCanvas`:

| | |
|---|---|
| `attach(name, canvas, { pixelRatio })` | A canvas, or an `OffscreenCanvas`, to draw on. |
| `attachRemote(name, post, { width, height, pixelRatio })` | No canvas here: each batch is given to `post`, for a page that draws with `run`. |
| `run(context, ops, scale, clear)` | Draw a batch on a 2D context. Needs no bridge. |
| `setPixelRatio(name, ratio)`, `detach(name)` | |
| `createCanvas(width, height)` | Makes the temporary canvases of layers and images; replace it where there is no `OffscreenCanvas`. |

## Tests

```
cl-repo test --system canvas-backend-html/tests
```

28 tests on the loopback bridge: golden batches, the measurer's conformance, agreement with
the fixed measurer over 390 layouts, calls and failures. Pixels are tested in a browser by the
demo `harness/web-worker-canvas` of `cl-stack-demos`.

## License

MIT
