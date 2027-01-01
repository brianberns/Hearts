// The previous client's script had this name. A browser that still has that client's page
// loads this instead, which fetches the current page and shows it.
fetch(location.href, { cache: "reload" }).then(() => location.reload());
