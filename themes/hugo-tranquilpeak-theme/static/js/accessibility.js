// Keep the theme's existing transitions and expose their state to keyboard users.
const sidebar = document.getElementById('sidebar');
const menuButton = document.getElementById('btn-open-sidebar');
if (sidebar && menuButton) {
  let closePending = false;
  const syncSidebar = () => {
    const collapsible = menuButton.getClientRects().length > 0;
    const open = sidebar.classList.contains('pushed');
    const wasOpen = menuButton.getAttribute('aria-expanded') === 'true';
    if (collapsible && !open && sidebar.contains(document.activeElement)) {
      menuButton.focus({preventScroll: true});
    }
    sidebar.inert = collapsible && !open;
    menuButton.setAttribute('aria-expanded', String(collapsible && open));
    if (closePending && !sidebar.classList.contains('processing')) {
      closePending = false;
      if (open) menuButton.click();
    }
    if (open && !wasOpen && document.activeElement === menuButton) {
      sidebar.querySelector('a[href]')?.focus({preventScroll: true});
    }
  };
  new MutationObserver(syncSidebar).observe(sidebar, {attributes: true, attributeFilter: ['class']});
  window.addEventListener('resize', syncSidebar);
  document.addEventListener('keydown', event => {
    if (event.key === 'Escape' && !event.defaultPrevented &&
        !document.querySelector('.fancybox-wrap') && menuButton.getAttribute('aria-expanded') === 'true' &&
        (sidebar.contains(document.activeElement) || document.activeElement === menuButton)) {
      if (sidebar.classList.contains('processing')) closePending = true;
      else menuButton.click();
      event.preventDefault();
    }
  });
  syncSidebar();
}

const about = document.getElementById('about');
const aboutClose = document.getElementById('about-btn-close');
const blog = document.getElementById('blog');
if (about && aboutClose && blog) {
  let trigger;
  let open = false;
  blog.addEventListener('click', event => {
    const link = event.target.closest('#sidebar a[href$="#about"], #header a[href$="#about"]');
    if (link) trigger = link;
  }, true);
  const focusClose = new IntersectionObserver(entries => {
    if (open && entries.some(entry => entry.isIntersecting)) {
      aboutClose.focus({preventScroll: true});
      focusClose.unobserve(aboutClose);
    }
  });
  new MutationObserver(() => {
    const visible = getComputedStyle(about).display !== 'none';
    if (visible === open) return;
    open = visible;
    blog.inert = open;
    if (open) {
      focusClose.observe(aboutClose);
    } else {
      focusClose.unobserve(aboutClose);
      if (trigger?.closest('[inert]')) menuButton?.focus({preventScroll: true});
      else trigger?.focus({preventScroll: true});
    }
  }).observe(about, {attributes: true, attributeFilter: ['style']});
  document.addEventListener('keydown', event => {
    if (!open) return;
    if (event.key === 'Escape') {
      event.preventDefault();
      aboutClose.click();
    }
    if (event.key === 'Tab') {
      const targets = [...about.querySelectorAll('a[href], button')].filter(el => el.getClientRects().length);
      const boundary = event.shiftKey ? targets[0] : targets.at(-1);
      if (boundary === document.activeElement || !about.contains(document.activeElement)) {
        event.preventDefault();
        (event.shiftKey ? targets.at(-1) : targets[0])?.focus({preventScroll: true});
      }
    }
  });
}

document.querySelectorAll('[data-widget-title] .widgetframe').forEach(widget => {
  const nameFrame = () => {
    const frame = widget.querySelector('iframe');
    if (frame && !frame.title) frame.title = widget.closest('[data-widget-title]').dataset.widgetTitle;
  };
  new MutationObserver(nameFrame).observe(widget, {childList: true});
  nameFrame();
});
