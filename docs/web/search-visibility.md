# Search visibility

Crawlers that do not run JavaScript (WhatsApp, Facebook, most AI crawlers) read only the HTML the server sends. Pages Functions add each public page's title, description, canonical address, share image and structured data to the app's HTML. The web app sets the same values once it runs.

| Address | Source of the metadata |
| --- | --- |
| `/artista/:slug`, `/a/:slug` | Public artist. `/artista/590` names `/artista/skanka` as canonical when the artist has a readable address. |
| `/directorio/:slug`, `/venues/:id`, `/clasificados/:slug` | Public directory record |
| `/eventos/:id` | `functions/_shared/event-preview.mjs` |
| `/conciertos/:city` | Upcoming public events whose venue is in that city |
| Fixed pages | `functions/_shared/public-pages.mjs` |

Rules:

- **Status.** A record that is not public answers 404. If the API cannot be reached, the edge asks once more after a quarter of a second, and then answers 503. The visitor gets the app in both cases.
- **Caching.** Pages about a record are not cached, because the record can be withdrawn at any moment.
- **City pages.** They appear when a city has upcoming events. A city with nothing on still opens, but asks not to be indexed and is not in the sitemap.
- **Private pages.** Sign-in, payment, order and ticket pages carry `X-Robots-Tag: noindex`. They are not blocked in `robots.txt`, because a blocked crawler would never see that header.

## Sitemap

`functions/sitemap.xml.js` answers `/sitemap.xml`. Fixed pages come from `tdf-hq-ui/public/sitemap.xml`; artists, profiles, events, venues, classifieds and cities come from the public API. If a listing cannot be read it answers 503, so search engines keep the last complete one. It is cached for an hour.

A new fixed page needs a line in the static sitemap and an entry in `public-pages.mjs`. A test fails if either is missing a title or description.

## After a release

Submit `https://www.tdfrecords.net/sitemap.xml` in Google Search Console and Bing Webmaster Tools, and check one page of each kind with Google's Rich Results Test.
