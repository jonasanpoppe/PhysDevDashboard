What to attack first in this project:

1. **Private data.** The repo is public. Does a personal value, target, route, place or
   result stand in code, tests, docs, a file name or a commit message? The leak guard does
   not see numbers: look at each new constant and fixture yourself, and ask where it comes
   from. In your answer give file and line, not the value.
2. **The numbers' one source.** Does a number come from `config/goals.yml` and the shared
   function, or was it written or computed a second time? Is there a check in
   `R/consistency.R` for a number a new view repeats?
3. **Sources and days.** One system of record per ride; no ride summed across sources;
   device eras not spliced silently; days are local dates, sleep on the wake-up day.
4. **Raw files.** Does anything write to `data/landing/`, or write to the database outside the build?
5. **Model outputs** stored and shown as such, with their uncertainty.
6. **The fresh clone.** Does it still work with only the `*.example.*` configs, as in CI and the demo?

Do not open `data/`, `db/`, `.env` or the private files of the main checkout.
