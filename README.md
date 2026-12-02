# Interpretable Machine Learning (IML)

[![Course Website](https://img.shields.io/badge/Main_Course_Site-517FF7)](https://slds-lmu.github.io/iml/)
[![slide-check](https://github.com/slds-lmu/lecture_iml/actions/workflows/slide-check.yaml/badge.svg?branch=master)](https://github.com/slds-lmu/lecture_iml/actions/workflows/slide-check.yaml)
[![Slide status page](https://img.shields.io/badge/Slide_status_page-E0911F)](https://slds-lmu.github.io/lecture_iml/)

This Project offers a free, open source introductory and an overview of interpretable machine learning methods. 

# Contents, License, Team and Further Info
Please see the main course site.

# How to Cite

If you want to cite this repository in your work, please cite it as:

> Casalicchio, G., Bischl, B., Lindauer, M., Wright, M. N., Dandl, S., Ewald, F. K., König, G., Scholbeck, C., Freiesleben, T. & Herbinger, J. (2025). *Lecture Materials on Interpretable Machine Learning*. GitHub. https://github.com/slds-lmu/lecture_iml

BibTeX:
```bibtex
@misc{iml_lecture_2025,
  author       = {Giuseppe Casalicchio and Bernd Bischl and Marius Lindauer and Marvin N. Wright and Susanne Dandl and Fiona Katharina Ewald and Gunnar König and Christian Scholbeck and Timo Freiesleben and Julia Herbinger},
  title        = {Lecture Materials on Interpretable Machine Learning},
  year         = {2025},
  howpublished = {\url{https://github.com/slds-lmu/lecture_iml}},
  note         = {Accessed: 2025-05-25}
}
```

# Help is appreciated and welcome!

We hope to continously improve and expand this course over the coming years. 
We strongly believe in open source and collaborative work. Please contact us if 
you think likewise and would like to contribute. 
See also our [contributing guidelines](CONTRIBUTING.md)

- Are you a lecturer and like the course, but have some feedback or consider 
  extending it? 
  Open an [issue](https://github.com/slds-lmu/lecture_iml/issues) and we can discuss your proposal.
- Are you a student taking the lecture and you spotted a typo, think we 
  should rephrase something be or even would like to 
  provide a new quiz question or coding example? Please consider providing a 
  pull request. Opening an 
  [issue](https://github.com/slds-lmu/lecture_iml/issues) with suggested 
  improvements is obviously very welcome as well!
- You are none of the above but would like to contribute, get in touch / open
  [issues](https://github.com/slds-lmu/lecture_iml/issues) / create pull
  requests! We are happy about any help.

## Overleaf

The slides compile on Overleaf: open a deck (`slides/<NN>-<chapter>/<NN>-<topic>.tex`) and recompile.
Overleaf compiles the file open in the editor; if it compiles another file, set the deck as main document
in the menu. This works through two files that come from
[`lecture_service_2`](https://github.com/slds-lmu/lecture_service_2), the central slide build:

- `slidemk/`: a read-only copy of the central slide style and `latex-math`. The workflow `sync-slidemk`
  refreshes it weekly.
- `latexmkrc` (repo root): puts `slidemk/` on LaTeX's search path when Overleaf (or plain `latexmk`)
  compiles a deck.

Do not edit `slidemk/` or `latexmkrc`, neither here nor on Overleaf: changes go to `lecture_service_2`.
Outside Overleaf, build the slides with `slidemk` (see `lecture_service_2`).

Switching an Overleaf project that uses GitHub Sync to this layout (once, when the slidemk migration PR is
merged):

1. Before the merge, everyone pushes their Overleaf changes to GitHub; then nobody edits in Overleaf
   until step 3.
2. The migration PR is merged.
3. Right after the merge, pull the GitHub changes into Overleaf. The switchover changes many files at once
   (Overleaf recommends fewer than 100 per commit), so the pull may be slow.
4. If the pull fails or leaves the project broken: New Project > Import from GitHub (a fresh project;
   share it again and archive the old one, which keeps its comments and history).
5. Folders the migration deleted or renamed may stay behind in Overleaf as empty folders: delete them
   there.

## License

<a rel="license" href="http://creativecommons.org/licenses/by/4.0/"><img alt="Creative Commons License" style="border-width:0" src="https://i.creativecommons.org/l/by/4.0/88x31.png" /></a><br />This work is licensed under a <a rel="license" href="http://creativecommons.org/licenses/by/4.0/">Creative Commons Attribution 4.0 International License</a>.

We would appreciate if you contact us in case you are re-using our course.
Knowing this helps us to keep the project alive. Thank you!
