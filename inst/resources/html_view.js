{
  const back = document.querySelector('#xfun-html-view-back'),
        forward = document.querySelector('#xfun-html-view-forward'),
        latest = +document.currentScript.dataset.latest,
        range = document.createRange();
  range.setStart(document.body, 0);
  range.setEndBefore(back);
  const position = () => document.documentElement.style.setProperty(
    '--xfun-view-center',
    `${Math.min(range.getBoundingClientRect().bottom + scrollY, innerHeight) / 2}px`
  );
  position();
  addEventListener('resize', position);
  addEventListener('load', position);
  const observer = new ResizeObserver(position);
  for (const el of document.body.children)
    if (el !== back && el !== forward) observer.observe(el);
  for (const el of [back, forward]) {
    if (el.hasAttribute('href')) el.classList.add('xfun-html-view-show');
    setTimeout(() => el.classList.remove('xfun-html-view-show'), 5000);
  }
  setInterval(async () => {
    const n = parseInt(await (await fetch('?v=', {cache: 'no-store'})).text(), 10);
    if (n > latest) location.assign(`?v=${n}`);
  }, 1000);
}
