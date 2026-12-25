import { boxText } from "../Button/box-text.jsx";

export function Tag({ href, className, children, ...rest }) {
  const El = href ? "a" : "span";
  return (
    <El className={"ds-tag" + (className ? " " + className : "")} href={href} {...rest}>
      {boxText(children)}
    </El>
  );
}

export function TagList({ tags, hrefFor, className, ...rest }) {
  const safeTags = Array.isArray(tags) ? tags : [];
  if (!safeTags.length) return null;
  return (
    <ul className={"ds-tag-list" + (className ? " " + className : "")} {...rest}>
      {safeTags.map((t) => (
        <li key={t}>
          <Tag href={hrefFor ? hrefFor(t) : undefined}>{t}</Tag>
        </li>
      ))}
    </ul>
  );
}
