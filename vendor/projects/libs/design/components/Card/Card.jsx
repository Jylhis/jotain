export function Card({ title, meta, href, footer, children, as: Tag = "article", ...rest }) {
  // One tone step up from the page plus the hairline. With `href` the whole
  // card is the hit area: the title link stretches over it, so there is still
  // exactly one link to tab to and one name read out.
  return (
    <Tag className={"ds-card ds-card--box" + (href ? " ds-card--link" : "")} {...rest}>
      {title ? (
        <h3 className="ds-card__title">
          {href ? (
            <a className="ds-card__link" href={href}>
              {title}
            </a>
          ) : (
            title
          )}
        </h3>
      ) : null}
      {meta ? <p className="ds-card__meta">{meta}</p> : null}
      {children ? <div className="ds-card__body">{children}</div> : null}
      {footer ? <div className="ds-card__foot">{footer}</div> : null}
    </Tag>
  );
}
