# Fonts

Bundled so treehouse looks the same offline and loads nothing from the
internet. All three are under the SIL Open Font License 1.1 (the OFL-*.txt
files here), taken from the google/fonts repository.

- DM Sans (Latin text): `DMSans.woff2`, variable weight, converted to woff2.
- JetBrains Mono (code): `JetBrainsMono.woff2`, variable weight, converted to woff2.
- Noto Sans TC (Chinese): `NotoSansTC-big5.woff2`, variable weight, cut to
  the Big5 characters (about 13,000 Traditional Chinese characters) plus
  Latin, punctuation and full-width forms, and converted to woff2. A rare
  character outside Big5 falls back to the system font.

The OFL allows subsetting and converting. Only Noto Sans TC names a
Reserved Font Name ("Source"), which treehouse does not use. In the CSS the
families are called "TH DM Sans", "TH JetBrains Mono" and "TH Noto Sans TC".
