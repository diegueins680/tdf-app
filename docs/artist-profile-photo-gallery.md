# Artist profile photo gallery (ART-PROFILE-PHOTOS-001)

Requested by the product owner on 2026-12-05: photos an artist shares from the
phone must appear on the artist's public profile. Before this change a profile
held a single cover image (`artist_profile.hero_image_url`).

## Contract

| Route | Caller | Result |
| --- | --- | --- |
| `GET /artists/me/photos` | Artist, Artista or Admin role (the `/artists/me` guard) | The caller's photos, newest first. Creates the profile row when absent, like `GET /artists/me/profile`. |
| `POST /artists/me/photos` | Same | Multipart with exactly one part, `file`. Stores the image and answers its `ArtistProfilePhotoDTO`. |
| `DELETE /artists/me/photos/{photoId}` | Same | `204`. A photo of another artist answers `404`, like an absent one. |
| `GET /fans/artists/{artistId}/photos` | Anyone | The photos of a publicly listed artist, newest first. A hidden artist answers `404` (ART-PUBLIC-VISIBILITY-001). |

`ArtistProfilePhotoDTO` is `{ appPhotoId, appArtistId, appPublicUrl, appCreatedAt }`.

## Upload rules

- JPEG, PNG or WebP only; 1 byte to 10 MiB. The declared type, the file
  extension and the file signature must agree (`400` otherwise). Any other
  multipart field or file is refused.
- The file is written under the public assets root at
  `artists/{partyId}/photos/{uuid}.{jpg|png|webp}`. The name is made by the
  server; nothing from the client reaches the path.
- One artist never holds the same bytes twice. The row is unique on the artist
  and the SHA-256 of the content, so repeating an upload answers the stored
  photo and writes nothing.
- A gallery holds at most 60 photos; the next upload answers `409`.
- Uploads of one artist are serialized on the artist's party row, so the replay
  check, the limit and the insert see one gallery.
- Deleting removes the row first and then the file, best effort. A file that
  could not be removed is no longer listed or linked from the profile, but its
  address keeps answering until an operator removes it.

## Not covered

- No ordering, captions, cover selection or moderation queue. The cover stays
  `POST /artists/me/photo`.
- Images are stored as uploaded: no resizing, no metadata stripping. Clients
  should downscale before sending.
- An administrator cannot remove another artist's photo through these routes.
