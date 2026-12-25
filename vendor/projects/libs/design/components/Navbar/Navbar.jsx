import React from "react";
import { Icon } from "../Icon/Icon.jsx";
import { Breadcrumb } from "../Breadcrumb/Breadcrumb.jsx";

const pad = (i) => String(i).padStart(2, "0");

function ColumnsBrand({ brand, name, tagline }) {
  return (
    <div className="ds-navbar__brand">
      {brand}
      {name || tagline ? (
        <span className="ds-navbar__id">
          {name ? <span className="ds-navbar__name">{name}</span> : null}
          {tagline ? <span className="ds-navbar__role">{tagline}</span> : null}
        </span>
      ) : null}
    </div>
  );
}

function ColumnsList({ links, current, label }) {
  return (
    <nav className="ds-navbar__cols" aria-label={label}>
      <ol className="ds-navbar__colist">
        {links.map((l, i) => (
          <li key={l.href}>
            <a
              className="ds-navbar__col"
              href={l.href}
              aria-current={l.href === current ? "page" : undefined}
            >
              <span className="ds-navbar__num">{l.number ?? pad(i + 1)}</span>
              <span className="ds-navbar__collabel">{l.label}</span>
            </a>
          </li>
        ))}
      </ol>
    </nav>
  );
}

// The numbered-columns header (pattern N01): brand, numbered columns, actions.
// Compact swaps the columns for a breadcrumb. Plain links without script.
function ColumnsNavbar({
  brand,
  name,
  tagline,
  links,
  current,
  actions,
  label,
  compact,
  breadcrumb,
  className,
  ...rest
}) {
  const cls = ["ds-navbar", "ds-navbar--columns", compact ? "is-compact" : "", className || ""];
  return (
    <header className={cls.filter(Boolean).join(" ")} {...rest}>
      <ColumnsBrand {...{ brand, name, tagline }} />
      {compact ? (
        <div className="ds-navbar__crumbs">
          {Array.isArray(breadcrumb) ? <Breadcrumb items={breadcrumb} /> : breadcrumb}
        </div>
      ) : (
        <ColumnsList {...{ links, current, label }} />
      )}
      {actions ? <div className="ds-navbar__actions">{actions}</div> : null}
    </header>
  );
}

// Escape, a press outside and focus that moves on close the open <details> menu (script only).
function useMenuDismiss(menuRef, menuOpen) {
  React.useEffect(() => {
    const menu = menuRef.current;
    if (!menuOpen || !menu) return undefined;
    const onKey = (e) => {
      if (e.key !== "Escape") return;
      const inside = menu.contains(document.activeElement);
      menu.open = false;
      if (inside) menu.querySelector("summary").focus();
    };
    const onDown = (e) => {
      if (!menu.contains(e.target)) menu.open = false;
    };
    // The open sheet covers the page below the bar, so it closes when Tab leaves it.
    const onOut = (e) => {
      if (e.relatedTarget && !menu.contains(e.relatedTarget)) menu.open = false;
    };
    document.addEventListener("keydown", onKey);
    document.addEventListener("pointerdown", onDown);
    menu.addEventListener("focusout", onOut);
    return () => {
      document.removeEventListener("keydown", onKey);
      document.removeEventListener("pointerdown", onDown);
      menu.removeEventListener("focusout", onOut);
    };
  }, [menuRef, menuOpen]);
}

function NavList({ cls, links, current }) {
  return (
    <ul className={cls}>
      {links.map((l) => (
        <li key={l.href}>
          <a
            className="ds-navbar__link"
            href={l.href}
            aria-current={l.href === current ? "page" : undefined}
          >
            {l.label}
          </a>
        </li>
      ))}
    </ul>
  );
}

export function Navbar(props) {
  const { brand, links = [], current, actions, label = "main", menuLabel = "menu", variant, ...others } = props;
  // Wide screens: the links sit in the bar. Below the sm breakpoint they fold
  // into a native <details> menu, so the phone layout works without script.
  const menuRef = React.useRef(null);
  const [menuOpen, setMenuOpen] = React.useState(false);
  useMenuDismiss(menuRef, menuOpen);
  if (variant === "columns") {
    return <ColumnsNavbar {...{ brand, links, current, actions, label }} {...others} />;
  }
  // The columns-only props must not reach the DOM of the default variant.
  const { name, tagline, compact, breadcrumb, className, ...rest } = others;
  return (
    <header className={"ds-navbar" + (className ? " " + className : "")} {...rest}>
      <div className="ds-navbar__brand">{brand}</div>
      <nav className="ds-navbar__nav" aria-label={label}>
        <NavList cls="ds-navbar__links" {...{ links, current }} />
        <details
          ref={menuRef}
          className="ds-navbar__menu"
          onToggle={(e) => setMenuOpen(e.currentTarget.open)}
        >
          <summary className="ds-navbar__toggle">
            <Icon name="menu" />
            {menuLabel}
          </summary>
          <NavList cls="ds-navbar__sheet" {...{ links, current }} />
        </details>
      </nav>
      {actions ? <div className="ds-navbar__actions">{actions}</div> : null}
    </header>
  );
}
