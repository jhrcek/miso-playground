// <tex-math tex="..." display="block">: renders its attribute with KaTeX.
// miso sees an element without children, so its diffing never touches KaTeX's output.
customElements.define("tex-math", class extends HTMLElement {
  static observedAttributes = ["tex", "display"];
  connectedCallback() { this.render(); }
  attributeChangedCallback() { if (this.isConnected) this.render(); }
  render() {
    katex.render(this.getAttribute("tex") ?? "", this, {
      displayMode: this.getAttribute("display") === "block",
      throwOnError: false, // show the source in red instead
    });
  }
});
