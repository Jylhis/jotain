export function ManLabel({ title = "", section = 7, className, ...rest }) {
  return (
    <span className={"ds-man-label" + (className ? " " + className : "")} {...rest}>
      {String(title).toLowerCase()}({section})
    </span>
  );
}
