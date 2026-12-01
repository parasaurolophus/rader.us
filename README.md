&copy; 2023-2026 Kirk Rader

# rader.us

[Vue] source for a vanity web site hosted at <https://www.rader.us>

See [./LICENSE](./LICENSE)

> _**Note:** Currently, only Windows is supported by the `clean` script in
> `package.json`. The `zip` script should work with any version of `tar` that
> supports zip file format based on the `.zip` file extension using the `a`
> option._

## Dependencies / Attributions

### Development Platform

- [git]
  - Developed and tested using version `2.55.0.windows.5`
- [Node]
  - Developed and tested using version `24.14.0` on Windows
- [npm]
  - Developed and test using version `11.19.1` on Windows

### Node Dependencies

- [@mdi/js]
- [mermaid]
- [qr]
- [vue-router]
- [@vitejs/plugin-vue]
- [vite]
- [vite-plugin-vue-devtools]

See `dependencies` and `devDependencies` blocks in [./package.json] for versions
in use. See [./package-lock.json] for transitive dependencies.

## Installation

```powerview
git clone git@github.com:parasaurolophus/rader.us.git
cd rader.us
npm i
```

If you are not me, either

- Fork <https://github.com/parasaurolophus/rader.us> and use your fork's git URL in `git clone`
- Use `git clone https://github.com/parasaurolophus/rader.us.git` to create a local clone

## Dev / Test

```powerview
clear; npm run clean; npm run dev
```

Use the displayed link in the console to open browser

## Build

```powerview
clear; npm run clean; npm run build
```

Output will be in `dist` subdirectory

## Deploy

```powerview
clear; npm run clean; npm run build; npm run zip
```

Upload and extract contents of `dist.zip` to web server's root directory

---

## Original Vue README.md content

### Recommended IDE Setup

[VS Code](https://code.visualstudio.com/) + [Vue (Official)](https://marketplace.visualstudio.com/items?itemName=Vue.volar) (and disable Vetur).

### Recommended Browser Setup

- Chromium-based browsers (Chrome, Edge, Brave, etc.):
  - [Vue.js devtools](https://chromewebstore.google.com/detail/vuejs-devtools/nhdogjmejiglipccpnnnanhbledajbpd)
  - [Turn on Custom Object Formatter in Chrome DevTools](http://bit.ly/object-formatters)
- Firefox:
  - [Vue.js devtools](https://addons.mozilla.org/en-US/firefox/addon/vue-js-devtools/)
  - [Turn on Custom Object Formatter in Firefox DevTools](https://fxdx.dev/firefox-devtools-custom-object-formatters/)

### Customize configuration

See [Vite Configuration Reference](https://vite.dev/config/).

### Project Setup

```sh
npm install
```

### Compile and Hot-Reload for Development

```sh
npm run dev
```

### Compile and Minify for Production

```sh
npm run build
```

## $\LaTeX$ and MathML Snippets

### _Undecidable_

#### Display Mode

$$
\begin{align*}
\text{Let} \ \Omega = \omega \ \omega \\
\text{where} \ \omega = \lambda x . x \ x
\end{align*}
$$

<math display="block">
    <mtable>
        <mtr>
            <mtd>
                <mtext>Let</mtext>
                <mspace width="0.5em" />
                <mrow>
                    <mi>Ω</mi>
                    <mo>=</mo>
                    <mrow>
                        <mi>ω</mi>
                        <mspace width="0.5em" />
                        <mi>ω</mi>
                    </mrow>
                </mrow>
            </mtd>
        </mtr>
        <mtr>
            <mtd>
                <mtext>where</mtext>
                <mspace width="0.5em" />
                <mrow>
                    <mi>ω</mi>
                    <mo>=</mo>
                    <mrow>
                        <mo>λ</mo>
                        <mu>x</mi>
                        <mo>.</mo>
                        <mrow>
                            <mi>x</mi>
                            <mspace width="0.5em" />
                            <mi>x</mi>
                        </mrow>
                    </mrow>
                </mrow>
            </mtd>
        </mtr>
    </mtable>
</math>

#### Inline Mode

$
\text{Let} \ \Omega = \omega \ \omega \
\text{where} \ \omega = \lambda x . x \ x
$

<math display="inline">
    <mtext>Let</mtext>
    <mspace width="0.5em" />
    <mrow>
        <mi>Ω</mi>
        <mo>=</mo>
        <mrow>
            <mi>ω</mi>
            <mspace width="0.5em" />
            <mi>ω</mi>
        </mrow>
    </mrow>
    <mspace width="0.5em" />
    <mtext>where</mtext>
    <mspace width="0.5em" />
    <mrow>
        <mi>ω</mi>
        <mo>=</mo>
        <mrow>
            <mo>λ</mo>
            <mu>x</mi>
            <mo>.</mo>
            <mrow>
                <mi>x</mi>
                <mspace width="0.5em" />
                <mi>x</mi>
            </mrow>
        </mrow>
    </mrow>
</math>

#### Abbreviated

$
(\lambda x . x \ x) \ (\lambda x . x \ x)
$

<math display="inline">
    <mrow>
        <mo>(</mo>
        <mo>λ</mo>
        <mu>x</mi>
        <mo>.</mo>
        <mrow>
            <mi>x</mi>
            <mspace width="0.5em" />
            <mi>x</mi>
        </mrow>
        <mo>)</mo>
    </mrow>
    <mrow>
        <mo>(</mo>
        <mo>λ</mo>
        <mu>x</mi>
        <mo>.</mo>
        <mrow>
            <mi>x</mi>
            <mspace width="0.5em" />
            <mi>x</mi>
        </mrow>
        <mo>)</mo>
    </mrow>
</math>

### IEEE 754 Division

#### Display Mode

$\text{(1)}$ if and only if $\text{(2)}$:

$$
\begin{align*}
\lim_{x \to \infty} \left( \frac 1 x \right) & = 0 & \text{(1)} \\
\lim_{x \to 0} \left( \frac 1 x \right) & = \infty & \text{(2)}
\end{align*}
$$

<math display="block">
    <mtable>
        <mtr>
            <mtd style="text-align: start;">
                <mrow>
                    <munder>
                        <mo>lim</mo>
                        <mrow>
                            <mi>x</mi>
                            <mo>→</mo>
                            <mn>∞</mn>
                        </mrow>
                    </munder>
                    <mo>(</mo>
                    <mfrac>
                        <mn>1</mn>
                        <mi>x</mi>
                    </mfrac>
                    <mo>)</mo>
                </mrow>
                <mo>=</mo>
                <mn>0</mn>
            </mtd>
            <mtd>
                <mtext>(1)</mtext>
            </mtd>
        </mtr>
        <mtr>
            <mtd style="text-align: start;">
                <mrow>
                    <munder>
                        <mo>lim</mo>
                        <mrow>
                            <mi>x</mi>
                            <mo>→</mo>
                            <mn>0</mn>
                        </mrow>
                    </munder>
                    <mo>(</mo>
                    <mfrac>
                        <mn>1</mn>
                        <mi>x</mi>
                    </mfrac>
                    <mo>)</mo>
                </mrow>
                <mo>=</mo>
                <mn>∞</mn>
            </mtd>
            <mtd>
                <mtext>(2)</mtext>
            </mtd>
        </mtr>
    </mtable>
</math>

#### Inline Mode

$( \lim_{x \to \infty} ( 1 / x) = 0 ) \equiv ( \lim_{x \to 0} (1 / x) = \infty )$

<math display="inline">
    <mrow>
        <mo>(</mo>
        <mrow>
            <msub>
                <mo>lim</mo>
                <mrow>
                    <mi>x</mi>
                    <mo>→</mo>
                    <mn>∞</mn>
                </mrow>
            </msub>
            <mo>(</mo>
            <mn>1</mn>
            <mo>/</mo>
            <mi>x</mi>
            <mo>)</mo>
        </mrow>
        <mo>=</mo>
        <mn>0</mn>
        <mo>)</mo>
    </mrow>
    <mo>≡</mo>
    <mrow>
        <mo>(</mo>
        <mrow>
            <msub>
                <mo>lim</mo>
                <mrow>
                    <mi>x</mi>
                    <mo>→</mo>
                    <mn>0</mn>
                </mrow>
            </msub>
            <mo>(</mo>
            <mn>1</mn>
            <mo>/</mo>
            <mi>x</mi>
            <mo>)</mo>
        </mrow>
        <mo>=</mo>
        <mn>∞</mn>
        <mo>)</mo>
    </mrow>
</math>

### Russell's Paradox

$$
\begin{align*}
S \in S & \equiv S \notin S \\
\text{where} \ S & = \{ s : s \notin s \}
\end{align*}
$$

<math display="block">
    <mtable>
        <mtr>
            <mtd>
                <mrow>
                    <mi>S</mi>
                    <mo>∈</mo>
                    <mi>S</mi>
                </mrow>
                <mo>≡</mo>
                <mrow>
                    <mi>S</mi>
                    <mo>∉</mo>
                    <mi>S</mi>
                </mrow>
            </mtd>
        </mtr>
        <mtr>
            <mtd>
                <mtext>where</mtext>
                <mspace width="0.5em" />
                <mrow>
                    <mi>S</mi>
                    <mo>=</mo>
                    <mrow>
                        <mo>{</mo>
                        <mi>s</mi>
                        <mspace width="0.25em" />
                        <mo>:</mo>
                        <mspace width="0.25em" />
                        <mrow>
                            <mi>s</mi>
                            <mo>∉</mo>
                            <mi>s</mi>
                        </mrow>
                        <mo>}</mo>
                    </mrow>
                </mrow>
            </mtd>
        </mtr>
    </mtable>
</math>

### Y Combinator

$$
\begin{align*}
Yf & \equiv f(Yf) \\
\text{where} \ Y & = \lambda f . (\lambda x . f (x \ x)) \ (\lambda x . f (x \ x))
\end{align*}
$$

<math display="block">
    <mtable>
        <mtr>
            <mtd>
                <mrow>
                    <mi>Y</mi>
                    <mi>f</mi>
                </mrow>
                <mo>≡</mo>
                <mrow>
                    <mi>f</mi>
                    <mo>(</mo>
                    <mi>Y</mi>
                    <mi>f</mi>
                    <mo>)</mo>
                </mrow>
            </mtd>
        </mtr>
        <mtr>
            <mtd>
                <mtext>where</mtext>
                <mspace width="0.5em" />
                <mrow>
                    <mi>Y</mi>
                    <mo>=</mo>
                    <mrow>
                        <mo>λ</mo>
                        <mi>f</mi>
                        <mo>.</mo>
                        <mrow>
                            <mrow>
                                <mo>(</mo>
                                <mi>f</mi>
                                <mo>(</mo>
                                <mi>x</mi>
                                <mi>x</mi>
                                <mo>)</mo>
                                <mo>)</mo>
                            </mrow>
                            <mrow>
                                <mo>(</mo>
                                <mi>f</mi>
                                <mo>(</mo>
                                <mi>x</mi>
                                <mi>x</mi>
                                <mo>)</mo>
                                <mo>)</mo>
                            </mrow>
                        </mrow>
                    </mrow>
                </mrow>
            </mtd>
        </mtr>
    </mtable>
</math>

---

$\text{(1)}$ and $\text{(2)}$ are mathematically equivalent, assuming
$\text{(3)}$:

$$
\begin{align}
& n! = n \times (n - 1)! \\
& n! = f(n, \ 1) \\
& \text{where} \ f(x, \ a) =
\begin{cases}
a & \text{if} \ x \le 1 \\
f(x - 1, \ x \times a) & \text{otherwise}
\end{cases}
\end{align}
$$

<math display="block">
    <mtable>
        <mtr>
            <mtd style="text-align:start;">
                <mrow>
                    <mi>n</mi>
                    <mo>!</mo>
                </mrow>
                <mo>=</mo>
                <mrow>
                    <mi>n</mi>
                    <mo>×</mo>
                    <mo>(</mo>
                    <mi>n</mi>
                    <mo>-</mo>
                    <mn>1</mn>
                    <mo>)</mo>
                    <mo>!</mo>
                </mrow>
            </mtd>
            <mtd>
                <mtext>(1)</mtext>
            </mtd>
        </mtr>
        <mtr>
            <mtd style="text-align; start;">
                <mrow>
                    <mi>n</mi>
                    <mo>!</mo>
                </mrow>
                <mo>=</mo>
                <mrow>
                    <mi>f</mi>
                    <mo>(</mo>
                    <mi>n</mi>
                    <mo>,</mo>
                    <mspace width="0.5em" />
                    <mn>1</mn>
                    <mo>)</mo>
                </mrow>
            </mtd>
            <mtd>
                <mtext>(2)</mtext>
            </mtd>
        </mtr>
        <mtr>
            <mtd style="text-align; start;">
                <mtext>where</mtext>
                <mspace width="0.5em" />
                <mrow>
                    <mrow>
                        <mi>f</mi>
                        <mo>(</mo>
                        <mi>x</mi>
                        <mo>,</mo>
                        <mspace width="0.5em" />
                        <mi>a</mi>
                        <mo>)</mo>
                    </mrow>
                    <mo>=</mo>
                    <mo>{</mo>
                    <mtable>
                        <mtr>
                            <mtd style="text-align:start;">
                                <mi>a</mi>
                            </mtd>
                            <mtd style="text-align:start;">
                                <mtext>if</mtext>
                                <mspace width="0.5em" />
                                <mrow>
                                    <mi>n</mi>
                                    <mo>≤</mo>
                                    <mn>1</mn>
                                </mrow>
                            </mtd>
                        </mtr>
                        <mtr>
                            <mtd style="text-align:start;">
                                <mi>f</mi>
                                <mo>(</mo>
                                    <mrow>
                                        <mi>n</mi>
                                        <mo>-</mo>
                                        <mn>1</mn>
                                    </mrow>
                                    <mo>,</mo>
                                    <mspace width="0.5em" />
                                    <mrow>
                                        <mi>x</mi>
                                        <mo>×</mo>
                                        <mi>a</mi>
                                    </mrow>
                                <mo>)</mo>
                            </mtd>
                            <mtd style="text-align:start;">
                                <mtext>otherwise</mtext>
                            </mtd>
                        </mtr>
                    </mtable>
                </mrow>
            </mtd>
            <mtd>
                <mtext>(3)</mtext>
            </mtd>
        </mtr>
    </mtable>
</math>

The latter definition of $n!$, $\text{(2)}$, is directly implemented in _Scheme_
by:

```scheme
(define (! n)
    (let f ((x n)
            (a 1))
        (if (<= x 1)
            a
            (f (- x 1) (* x a)))))
```

It is superior to the former definition of $n!$, $\text{(1)}$, because
$\text{(2)}$ is immune to stack overflow while a direct implementation of
$\text{(1)}$ is not.

[@mdi/js]: https://www.npmjs.com/package/@mdi/js
[git]: https://git-scm.com/
[mermaid]: https://www.npmjs.com/package/mermaid
[Node]: https://nodejs.org/
[npm]: https://www.npmjs.com/
[./package.json]: ./package.json
[./package-lock.json]: ./package-lock.json
[qr]: https://www.npmjs.com/package/qr
[Vue]: https://vuejs.org/
[vue-router]: https://www.npmjs.com/package/vue-router
[@vitejs/plugin-vue]: https://www.npmjs.com/package/@vitejs/plugin-vue
[vite]: https://www.npmjs.com/package/vite
[vite-plugin-vue-devtools]: https://www.npmjs.com/package/vite-plugin-vue-devtools
