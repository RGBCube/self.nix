- Avoid unnecessary `let`s. Keep code local. Do not hoist. If you have to hoist,
  keep it close to the usage site.
- Avoid unnecessary parenthesis.
- Avoid `if ... then ... else`. Prefer `std.Bool.{branch,cond,thenSome,thenAttrs,thenList,thenString}`,
  `std.Option.{takeIf,mapOr,anyOf}`, `std.Function.{applyIf,applyIfNot,applyIfBy,branchBy}`,
  `std.Attrs.get` dispatch tables, and `std.throwIf`.
- Keep things uniform. Avoid reimplementing things. If a shared abstraction or
  helper is needed, notify the user.
