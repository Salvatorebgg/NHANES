# V5 CSS quote startup fix

This version fixes the startup parse error reported at `app.R:1915`.

## Cause

The CSS pseudo element used:

```css
content: "↗";
```

Because the CSS block is embedded inside an R double-quoted string, the double quote before the arrow was parsed as the end of the R string.

## Fix

Changed the CSS to use an escaped CSS unicode sequence inside single quotes:

```css
content: '\\2197';
```

## Scope

Only `app.R` was changed for this startup syntax fix.
The core analysis scripts remain unchanged:

- `R/analysis.R`
- `R/data.R`
