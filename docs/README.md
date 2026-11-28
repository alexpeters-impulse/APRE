# APRE10 Calculator (web)

Static, no-server version of the Impulse PT APRE10 calculator. Everything is in `index.html`.

- Live: https://alexpeters-impulse.github.io/APRE/
- WordPress: paste `wordpress-embed.html` into a Custom HTML block (or Elementor HTML widget). The frame auto-resizes.
- Protocol settings (tiers and percentages) are the `TIERS` array near the top of the script.
- Patient history is saved in the browser's localStorage only. No data leaves the device.

## Saving progress (personal link)

After each saved workout the app builds a personal link: the page address plus `#apre=<data>`, where the data is the compressed workout log. Patients bookmark it, add it to their home screen, or text it to themselves. Opening it on any device restores and merges their history.

- Nothing is uploaded. Browsers never send the part after `#` to a server.
- The log holds only exercise names, weights, reps and dates. No name or contact info.
- When embedded on WordPress, links point back to the WordPress page (only `impulseptwny.com` addresses are accepted).
