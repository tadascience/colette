# {{title}}

A development journal: what happened, why, and what is still open.

{{about}}

- Daily entries: `YYYY/MM/YYYY-MM-DD.{{format}}`.
- Overviews of a month, a quarter or a year: `YYYY/MM/index.{{format}}`, `YYYY/Qn/index.{{format}}`,
  `YYYY/index.{{format}}`.
- `github-events.csv` and the graphs next to them are made from
  {{activity}}, and can be made again.

Each page ends with a line that says who drafted it and who edited it.

It is kept with [colette](https://github.com/tadascience/colette), from R:

```r
colette::run_app()
```
