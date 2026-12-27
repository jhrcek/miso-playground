# venus-orbit

An interactive explainer of the transits of Venus: why Venus crosses the Sun twice in eight years, and then not for more
than a century. Built with [miso](https://haskell-miso.org).

- `src/Calendar.hs`: dates, Julian before 15 October 1582
- `src/Orbit.hs`: positions of Venus and the Earth from JPL's orbital elements, and the view from the Earth
- `src/Transit.hs`: meetings (inferior conjunctions), transits, and the slow motion around them
- `test/Spec.hs`: tests, among them all transits of 1000 to 2200 against NASA's catalogue
- `app/Draw.hs`: SVG drawings
- `app/Main.hs`: model, update and page text
- `static/`: page and styles

```sh
miso dev --port 8055   # serve, rebuild and reload
miso test              # native tests of the astronomy
miso build             # release, in public/
```
