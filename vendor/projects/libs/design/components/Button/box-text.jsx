import React from "react";

// Text that lies straight in a flex box cannot shrink below its longest word, so a long word runs
// out of the box. In a span it can (.ds-box-text). Neighbouring pieces of text share one span.
export function boxText(children) {
  const parts = [];
  for (const child of React.Children.toArray(children)) {
    if (typeof child !== "string" && typeof child !== "number") parts.push(child);
    else if (Array.isArray(parts.at(-1))) parts.at(-1).push(child);
    else parts.push([child]);
  }
  return parts.map((part, i) =>
    Array.isArray(part) ? (
      <span key={`text-${i}`} className="ds-box-text">
        {part.join("")}
      </span>
    ) : (
      part
    ),
  );
}
