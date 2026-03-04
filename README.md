# Site Synthesizer

Site Synthesizer (ss) is a utility designed to simplify the development of static websites by providing all the essential features without adding unnecessary complexity to the core trio of HTML, CSS, and JavaScript.
By incorporating a few macros into your meticulously crafted website files, you can access the vital functionalities offered by tools like Hugo, without needing to learn any new syntax.


## 🛠️ Tech Stack

- [Racket](https://www.racket-lang.org)


##  🚀 Quick Start

### 1. Clone the repository

```sh
git clone https://github.com/HeinrichTaver/ss.git
cd ss
```

### 2. Install Racket and dependencies

Install Racket by going to <https://download.racket-lang.org> and picking the right version for your operating system, or install through your package manager of choice.

With `raco` made available, install the necessary dependencies:

```sh
raco pkg install srfi
```

### 3. Try example website

An example is provided to help you understand a `ss` website structure.

```sh
cp -r example/* .
racket ss.rkt
```

Use your HTTP server of choice to serve the `pub/www` directory.

```sh
python3 -m http.server -d pub/www 8080
```

Now check <http://localhost:8080> in your browser.

### 4. Production build

By default, `ss` assumes your domain as being `example.com`.
When building for production, pass the option `--domain` (or `-d`) so it uses your domain of choice.
The `--compress` flag enables Gzip compression of all the resulting files.

```sh
racket ss.rkt --domain my-perfect-domain.com --compress
```


## ⚖️ Licensing

[MIT License](https://spdx.org/licenses/MIT.html), see `LICENSE`
