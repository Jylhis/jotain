import React from "react";
const isElement = (node) => node != null && typeof node === "object" && !Array.isArray(node);
const raw = (node) => {
  if (node == null || typeof node === "boolean") return "";
  if (typeof node === "string" || typeof node === "number") return String(node);
  if (Array.isArray(node)) {
    // Siblings next to an element are separate words: ["Size", <abbr>KB</abbr>].
    let out = "";
    node.forEach((child, i) => {
      const t = raw(child);
      const apart = isElement(child) || (i > 0 && isElement(node[i - 1]));
      out += (out && t && apart ? " " : "") + t;
    });
    return out;
  }
  return raw(node.props?.children);
};
// The plain text of a label node: strings, numbers, arrays and the children of
// elements (an <abbr> or <span> label), with whitespace collapsed. undefined
// when nothing textual is found.
const textOf = (node) => raw(node).replace(/\s+/g, " ").trim() || undefined;

export function Table({
  columns = [],
  rows = [],
  caption,
  zebra = false,
  layout = "stack",
  rowHeader = false,
  regionLabel = "table",
  className,
  ...rest
}) {
  // Two ways to meet a phone. "stack": below the sm breakpoint each row
  // becomes a block of label/value lines (the labels come from data-label).
  // "scroll": the grid keeps its shape and scrolls inside a focusable frame.
  // Explicit roles keep the table semantics when CSS changes the display.
  const captionId = React.useId();
  const cls = "ds-table ds-table--" + layout + (zebra ? " ds-table--zebra" : "") + (className ? " " + className : "");
  const cell = (row, col, c) => {
    const props = {
      "data-label": col.labelText ?? textOf(col.label),
      "data-align": col.align || undefined,
      "data-mono": col.mono ? "" : undefined,
    };
    // A row header names its row for screen readers; opt in with rowHeader.
    if (rowHeader && c === 0)
      return (
        <th key={c} {...props} scope="row" role="rowheader">
          {row[col.key]}
        </th>
      );
    return (
      <td key={c} {...props} role="cell">
        {row[col.key]}
      </td>
    );
  };
  // A column may be called `key`; its cells are data then, and need not be unique.
  const keyed = !columns.some((col) => col.key === "key");
  const table = (
    <table className={cls} role="table" {...rest}>
      {caption ? <caption id={captionId}>{caption}</caption> : null}
      <thead role="rowgroup">
        <tr role="row">
          {columns.map((col, c) => (
            <th key={c} scope="col" role="columnheader" data-align={col.align || undefined}>
              {col.label}
            </th>
          ))}
        </tr>
      </thead>
      <tbody role="rowgroup">
        {rows.map((row, i) => (
          <tr key={(keyed ? row.key : undefined) ?? i} role="row">
            {columns.map((col, c) => cell(row, col, c))}
          </tr>
        ))}
      </tbody>
    </table>
  );
  if (layout !== "scroll") return table;
  const name = caption ? { "aria-labelledby": captionId } : { "aria-label": regionLabel };
  return (
    <div className="ds-table-scroll" role="region" tabIndex={0} {...name}>
      {table}
    </div>
  );
}
