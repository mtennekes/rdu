# rdu: wijzigingen voor de installatie van de nieuwste versie

Ten opzichte van de vorige versie (commit `e865e4a`). Details staan in de helppagina's van de genoemde functies.

## Installatie

- Nieuwe afhankelijkheid: `tibble`.
- Vervallen afhankelijkheid: `optparse`.
- `shiny`, `bslib` en `DT` zijn alleen nodig voor het dashboard (`rdu_dashboard()`), niet voor de verwerking.
- Licentie is nu GPL-3.

## Input

- OCR-bestand: naast Tesseract (`.tsv`) kan nu ook de PaddleOCR-uitvoer (`.json`) worden ingelezen.
- Het formaat wordt bepaald door de extensie van het bestand (`.json` = PaddleOCR).
- De json moet de standaarduitvoer van PaddleOCR 3.x zijn (`save_to_json()`, met woordboxen: `return_word_box = True`).
- `rdu_init()` heeft een nieuw, optioneel argument `templates` (alleen nodig als `shop` wordt opgegeven).
- Nieuwe functie `rdu_run()`: voert alle stappen in één keer uit; de losse stapfuncties werken nog zoals voorheen.
- Bij een fout stopt `rdu_run()` netjes; de foutmelding staat in het attribuut `"error"`.

## Parameters (`du_params.yaml`)

- Bestaande parameters zijn ongewijzigd.
- Nieuwe parameters zijn allemaal optioneel (met standaardwaarden): `match_tolerance_unique_rel`, `match_tolerance_required_unique`, `brand_min_lines`, `shop_fallback`, `realign_rows` en `quality$low_conf`.

## Templates

- Eén yaml-bestand per winkel in een map (bijv. `templates/AH.yaml`), in plaats van één `templates.yaml`.
- Inlezen met `rdu_read_templates(<map>)`; het oude enkele bestand wordt ook nog ondersteund.
- Een bestaande `templates.yaml` kan worden omgezet met `rdu_split_templates()`.
- Nieuwe winkel: DekaMarkt.
- Nieuwe, optionele velden:
  - `detect_shop_brand`: merknaam aan het begin van productregels (winkeldetectie)
  - `layout`: typische kolomposities, voor correctie van verschuiving en scheefstand van de foto
  - `discount_block`: kortingsregels tussen subtotaal en totaal
  - `total_discount$alternatives` en `total_discount$discount_total`: andere plekken om het totaalbedrag te lezen
  - `skip`: `in_total` (bedrag telt mee in het totaal, bijv. statiegeld) en `ignore_case`
- Bestaande templates zijn aangepast en uitgebreid; gebruik de nieuwe versies.
- Het package bevat alleen nog het Plus-template als voorbeeld; de volledige set templates wordt apart beheerd.

## Output (`rdu_write()`)

- Bestaande velden zijn ongewijzigd.
- Nieuw: `quality`, met
  - `status`: `verified` (prijzen kloppen met het totaal), `unverified` (geen totaal, wel alle prijzen) of `check` (handmatig controleren)
  - `reasons`: code en toelichting waarom een bon niet `verified` is
  - `indicators`: kwaliteitsindicatoren per bon
  - `rows`: kwaliteitsindicatoren per productregel
- Nieuw in `scores`: `sum_prices`, `sum_discount`, `sum_discount_inline`, `other_in_total` en `other_discount_block`.
- `table_processed` kan een extra regel `(korting niet toegewezen)` bevatten (zonder regelnummer): korting die niet aan een product gekoppeld kon worden.
