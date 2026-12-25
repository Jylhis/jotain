export function Plate({ corner, cornerRight, scale, children, className, ...rest }) {
  const head = corner || cornerRight;
  return (
    <div className={"ds-plate" + (className ? " " + className : "")} {...rest}>
      {head ? (
        <div className="ds-plate__head">
          <span>{corner}</span>
          <span>{cornerRight}</span>
        </div>
      ) : null}
      <div className="ds-plate__body">{children}</div>
      {scale ? <div className="ds-plate__caption">{scale}</div> : null}
    </div>
  );
}
