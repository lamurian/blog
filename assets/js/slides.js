// Starts a lecture deck. S opens the speaker notes; "?print-pdf" in the address
// lays the slides out for printing.
Reveal.initialize({
  width: 1280,
  height: 720,
  margin: 0.04,
  center: false,
  hash: true,
  slideNumber: "c/t",
  transition: "none",
  // One page per slide, with all its steps shown.
  pdfSeparateFragments: false,
  pdfMaxPagesPerSlide: 1,
  plugins: [RevealNotes],
});
