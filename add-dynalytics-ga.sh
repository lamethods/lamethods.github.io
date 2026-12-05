#!/bin/sh
# Adds the Dynalytics GA4 property (G-M4WK9QTCB5) beside the book's own (G-Y4VBV3J9WD) in every rendered page,
# so the books also count in the property shared with dynasite.org, saqr.me and lacarm.com.
# Quarto's google-analytics option takes one ID only, so this runs after rendering (compile.sh calls it).
# The second config goes inside Quarto's cookie-consent block: it fires only when the visitor accepts tracking,
# exactly like the first. Safe to run again: a page that already has it is left alone.
set -e
cd "$(dirname "$0")"
find docs -name '*.html' -exec grep -l "gtag('config', 'G-Y4VBV3J9WD'" {} + 2>/dev/null |
  xargs -r grep -L "G-M4WK9QTCB5" |
  xargs -r perl -0pi -e "s/(gtag\('config', 'G-Y4VBV3J9WD', \{ 'anonymize_ip': true\}\);)/\$1\ngtag('config', 'G-M4WK9QTCB5', { 'anonymize_ip': true});/"
echo "pages with the Dynalytics tag: $(grep -rl "G-M4WK9QTCB5" docs | grep -c '\.html$')"
