# Workshop apps: descriptive statistics

Two R Shiny apps for the workshops on descriptive statistics, published as a website with
GitHub Pages:

- **Descriptive statistics** (`apps/descriptives_app_design.R`)
- **Data integrity** (`apps/data_integrity_app_design.R`)

The apps are exported with [shinylive](https://posit-dev.github.io/r-shinylive/). They run in the
browser of the student (webR), so no R server is needed, and a file that a student uploads is
processed in the browser and not sent to a server.

## Layout of the repository

```
stat-apps/
├── apps/
│   ├── descriptives_app_design.R     source of app 1 (edit here)
│   └── data_integrity_app_design.R   source of app 2 (edit here)
├── site/
│   ├── index.html                    source of the start page (EN/NL, opens in NL)
│   └── favicon.svg                   tab icon of the start page and the apps
├── export_site.R                     builds docs/ from apps/ and site/
├── docs/                             the website (built by export_site.R; do not edit by hand)
└── README.md
```

`docs/` is rebuilt from scratch every time you run `export_site.R`. Changes made by hand in
`docs/` are lost.

## One-time setup

1. **Install the R packages** (once, in RStudio):
   ```r
   install.packages(c("shinylive", "httpuv"))
   ```
2. **Create a public repository on GitHub**, e.g. `stat-apps` (GitHub → New repository →
   Public). With a free GitHub account, GitHub Pages only works for public repositories, so the
   code is visible to anyone.
3. **Clone it to your computer** with GitHub Desktop (File → Clone repository) or with
   `git clone`. Uploading through the GitHub website is not practical: the website has many
   files and folders.
4. **Put the files in the folder**: `export_site.R`, `README.md`, `site/index.html`,
   `site/favicon.svg`, and the two app files in `apps/`.
5. **Build the website**: open the folder as an RStudio project (or set it as the working
   directory) and run
   ```r
   source("export_site.R")
   ```
   The first time takes a few minutes: shinylive downloads its files and the R packages for
   webR.
6. **Test locally** (see *Checks* below):
   ```r
   httpuv::runStaticServer("docs")
   ```
   This opens the start page in your browser. Opening `docs/index.html` by double-clicking does
   not work: shinylive needs a web server.
7. **Push to GitHub**: commit all files (including `docs/`) and push.
8. **Switch on GitHub Pages**: repository → Settings → Pages → *Build and deployment* →
   Source: *Deploy from a branch* → Branch: `main`, folder: `/docs` → Save.
   After a few minutes the site is at `https://<account>.github.io/stat-apps/`, where
  `<account>` is your user name or the name of the organisation that owns the repository
  (here: `https://statistics-workshops.github.io/stat-apps/`).

## Updating an app

1. Change the app in `apps/` and test it as usual in RStudio (Run App).
2. Run `source("export_site.R")`.
3. Test locally with `httpuv::runStaticServer("docs")`.
4. Commit and push. GitHub Pages is updated within a few minutes.

Students may see the old version for a while because their browser keeps a copy. A hard reload
(Ctrl+Shift+R, or Cmd+Shift+R on a Mac) shows the new version.

A new app: add a line to `apps` at the top of `export_site.R` and a card to `site/index.html`
(in the HTML and in both languages in the script at the bottom).

## Checks before a workshop

- **Every tab and button**, in particular the downloads (CSV, PNG) and the file upload: these
  are the parts most likely to behave differently in the browser than in RStudio.
- **No data leave the browser**: open an app, press F12 → tab *Network*, reload, upload a file
  and use the app. All requests should go to your own `github.io` address. If you see other
  addresses, note them: they may be relevant for privacy.
- **Loading time** on a normal laptop, and with several students at the same time on the
  wifi of the school. Ask students to open the apps once before the workshop: after that the
  browser has the files.
- **Versions**: `docs/versions.txt` records the versions of R and shinylive used for the
  export. If an app suddenly behaves differently after an update, compare this file.

## Settings in export_site.R

- `apps`: the apps, their source files and their folder name in the website.
- `app_default_lang`: the language in which the published apps open. It is `"nl"`, like the
  start page. It changes `default_lang` in the exported copy only, so the apps still open in the
  language of the source file when you run them in RStudio. `NULL` keeps the setting of the
  source file.
- `known_packages`: packages known to work under shinylive in these apps. An app that loads
  another package gives a warning: test it in the browser first.

## Troubleshooting

- **The site on GitHub is empty, or `docs/` does not appear in GitHub Desktop**: the
  `.gitignore` for R contains the line `docs/`. Put a `#` in front of it (`# docs/`), save, and
  commit again.
- **Warnings "Package version mismatch for ggplot2 …"** during the export: the apps in the browser
  use the WebAssembly versions of the packages (e.g. ggplot2 4.x), your RStudio may use older
  versions. The export still works, but a test in RStudio then does not show exactly what
  students see. Update the packages in RStudio and test the apps again:
  ```r
  install.packages(c("ggplot2", "scales", "tibble", "vctrs", "pillar", "isoband"))
  ```
  A warning for `lattice` can be ignored: the apps do not use it, and it is updated together
  with R itself.
- **"The folder docs/ could not be emptied"**: a program is using a file in `docs/`. Close File
  Explorer windows on that folder and pause OneDrive or Dropbox if the repository is in such a
  folder.

## Notes

- **Search engines**: every page has `<meta name="robots" content="noindex, nofollow">`, so
  search engines leave it out. This is not a protection: anyone with the link can open the
  apps.
- **Privacy**: uploaded files are processed in the browser. GitHub, like every web host, keeps
  technical logs of visits (such as IP addresses). The start page uses no external fonts,
  scripts or trackers. Students are asked not to upload names, student numbers or other data
  that lead to a person.
- **Size**: the website is several tens of MB (webR and the R packages). GitHub refuses single
  files over 100 MB; `export_site.R` warns about files over 50 MB.
- **Language of the start page**: it opens in Dutch. If a student switches to English, the
  browser remembers that choice for the next visit.
