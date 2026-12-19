# Price dashboard for restaurants

A Shiny app (built with the [Rhino](https://appsilon.github.io/rhino/) framework)
that reads yearly item sales exports from a point-of-sale system and shows:

- **Überblick** – revenue, units sold and average revenue per unit by year
- **Preisentwicklung** – how item prices changed over the years
- **Sortiment** – the product range and its changes
- **Preisindex** – a simple Laspeyres price index, overall and by product group
- **Preis & Menge** – how price changes and changes in quantity sold relate
- **Daten** – the underlying table

The user interface and the code comments are in German.

**The data in this repository is synthetic.** It was generated with
`tools/erzeuge_demodaten.R` and does not come from a real business.

## Setup

1. Install R and restore the packages:

   ```r
   renv::restore()
   ```

2. Set a password. The app stores only a hash in the environment variable
   `VK_APP_HASH` and stays locked if it is missing. Create the hash in R from
   the app folder:

   ```r
   box::use(app/logic/auth)
   auth$hash_erzeugen("your-password-at-least-10-characters")
   ```

   and put the result in a file `.Renviron` in the app folder:

   ```
   VK_APP_HASH=<the generated value>
   ```

   `.Renviron` is listed in `.gitignore` and should not be committed.

3. Start the app:

   ```r
   shiny::runApp()
   ```

## Using your own data

Put one CSV export per year into `app/data`, or point the environment variable
`VK_DATA_DIR` to another folder. The expected format (semicolon separated,
decimal comma, latin1) is the one written by `tools/erzeuge_demodaten.R`; the
reading code is in `app/logic/vk_data.R`.

## Public demo

`VK_DEMO_OPEN=true` skips the login. It is meant only for the demo with
synthetic data; do not set it when the app shows real data.

## Tests

```r
rhino::test_r()
```
