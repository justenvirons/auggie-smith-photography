# auggie-smith-photography

Portfolio site for Auggie Smith Photography: a Quarto website (`*.qmd`, `R/gallery.R`)
plus a Shiny CMS (`cms/app.R`) for uploading photos and publishing the site.
Large uploads are resized automatically.

- **Deploys:** every push to `main` deploys to the server through
  `.github/workflows/deploy.yml`.
- **CMS content:** `cms/data/photos.json` and the uploaded images in `cms/images/`
  live only on the server and are not in git.
- **CMS login:** read from `/home/shiny/.Renviron` on the server (`CMS_USER`, `CMS_PASS`). There is no default login: with
  nothing set, every sign-in is refused. To try it locally:
  `cd cms && CMS_USER=me CMS_PASS=secret Rscript -e 'shiny::runApp()'`.
- **Server setup:** see [`server-setup-guide.qmd`](server-setup-guide.qmd).
