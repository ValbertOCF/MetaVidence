# MetaVidence
Hi everyone, my name is Valbert, I'm a Brazilian bioinformatician/medical student. I've put my heart and my soul into developing Metavidence and I hope it helps you in the statistical analysis of your meta-analysis and you have a great experience. I'll always welcome feedback, if you have any, please email me at: appmetavidence@gmail.com

Meta-analysis without code. A Shiny application that walks the researcher
through three steps (data, parameters, results) up to publication-ready plots
and tables.

## How to use

Take a look in our [tutorial](https://metavidence.com/tutorials/en/get-started.html)

### Online, nothing to install

**https://metavidence.com**

It runs entirely in your browser, compiled to WebAssembly. No account, no
upload: the spreadsheet is read in the tab itself and no data is sent to any
server. The first visit downloads R and the statistical packages, which takes a
few minutes; after that it starts much faster.

### Locally in R, faster

Install it for Windows and Mac: [Download](https://metavidence.com/tutorials/en/get-started.html)

### The three steps

1. Pick the kind of data you have.
2. Load the spreadsheet (Excel or CSV), paste straight from Google Sheets, or
   start from the example dataset. Each screen lists the required columns and
   has a button to download the spreadsheet template.
3. Set the parameters. Every field has a "?" explaining what it does.
4. Preview, then download the plots and the statistical summaries.

For several outcomes in one run, upload an Excel file with **one sheet per
outcome**; the sheet name becomes the outcome name in the plots and files.

Full documentation, in English and Portuguese, is at
[metavidence.com/tutorials](https://metavidence.com/tutorials/).

## Available analyses

| Module | What it does |
|---|---|
| **Binary outcomes** | RR, OR and RD from event counts and sample sizes |
| **Continuous outcomes** | MD and SMD, from mean + SD, from median + IQR, or from both mixed in one file |
| **Pre-calculated effects** | TE with 95% CI, TE with standard error, or the full set: HR, RR, OR, RD, MD or SMD |
| **Single-arm meta-analysis** | Single proportions and single means |
| **Network meta-analysis** | Frequentist NMA: binary, continuous or pre-calculated TE |
| **Diagnostic test accuracy** | Sensitivity, specificity, DOR, bivariate summary point and comparison of two tests |

Every module offers fixed-effect and random-effects models, a forest plot and
export to PNG (600 DPI) and vector PDF. What varies:

## How to cite

If MetaVidence produced results you are publishing, cite the paper that describes and validates it:

> Costa Filho VO, Passos PRC, Noronha MM, Nohmi RL, da Silva LFL, Saldanha EF,
> Leite GGF (2026). Development and Validation of MetaVidence: A No-Code
> Application for Accessible and Reproducible Meta-analysis. medRxiv.
> doi:10.64898/2026.11.17.26368328

```bibtex
@Article{metavidence2026,
  title   = {Development and Validation of {MetaVidence}: A No-Code Application for Accessible and Reproducible Meta-analysis},
  author  = {Valbert Oliveira {Costa Filho} and Pedro Robson Costa Passos and Mariana Macambira Noronha and Rafael Lara Nohmi and Luis Felipe Leite {da Silva} and Erick F. Saldanha and Giuseppe G. F. Leite},
  journal = {medRxiv},
  year    = {2026},
  doi     = {10.64898/2026.11.17.26368328}
}
```

## Project structure

| File | Role |
|---|---|
| `app.R` | The whole application: interface, server and statistics |
| `easymeta.css` | Design system (colors, typography, components) |
| `easymeta.js` | Usability layer: stepper, import tabs, parameter sections, tooltips and the download bridge |
| `docs/` | WebAssembly build published on Cloudflare Pages |
| `tutorials/` | Quarto sources for the tutorial pages, in `pt/` and `en/` |
| `build_shinylive.R` | Rebuilds `docs/`, writes the cache rules, injects the loading screen and renders the tutorials |
| `build_package.R` | Assembles the R package in `pkg/` from the root `app.R` |
| `pkg/` | Package sources (DESCRIPTION, R/, man/); `inst/` is generated |
| `loading_screen.html` | Screen shown while R loads in the browser |
| `DEPLOY.md` | How to rebuild and publish |


## Credits

The analyses use the packages
[meta](https://cran.r-project.org/package=meta),
[metafor](https://cran.r-project.org/package=metafor),
[netmeta](https://cran.r-project.org/package=netmeta) and
[lme4](https://cran.r-project.org/package=lme4). When publishing results, cite
those packages and record the version you used.

Thank you for reading 

## Licence

GPL-3.


```text

!~~~~!!~~~!!!!!!!!!!!!!!~~~~~~!!!!!!!!!!!!!~?!^^^^::::^~~~~?~~^^^:..:^
!!!!!!!!!!!!!!!!!!!!!!~~!!!77????????????JJ?J?JJ?7!!~!~~~~~?!~^:::::^~
~~~~~~~~~~~~~~~~~~~~~!77?????777777777777777???JJJ?7!~~!!77J77!!!!7777
............:::^^^~!????77777777777777777777777777???7~^^^:?~:::^~~!!7
^:......:^^~~~~~!???7777777777777777777777777777777777??!:.?~::^~~~~~!
:....:^^^~~~~~!???77777777777777777777777777777777777777??!J~^~~~~~~~~
::....:J?!~^^7?7777777777777777777777777777777777777777777?Y7~~~~~~~~~
....::.?#@@##GY777777777777777777777777777777777777777777777J?~~~~~^^^
:::^^~^Y@@@@@@@&J??777777777777777777777777777777777777777777J?~~~^::~
::...::7@@@@@@@@?~!!7??777777777777777777777777777777777777777J7^::::~
^::::::.5@@@@@@@Y~~~~!!G#P?777777777777777777777777777777777777J^::::~
~~~^^^^:J@@@@@@@G~~~~~~5@@@&GY?77777777777777777777777777777777?577!!7
^^^^^::!5J@@@@@@#~~~~~~7@@@@@@&BY7777777777777??JY5Y?PB##&&&&&&&&&B#BG
.......?575@@@@@&!~~~~~~&@@@@@@@@&GY7777?J??7775@@@B~#@@@@@@@@@@GP@@@&
       7PJ?P@@@@@7~~~~~~G@@@@@@@@@@@&##&@&!~~~~7@@@B^B@@@@@@@@@@@@@@57
.:.   .?Y?77Y5YJJ?J!~~~~J@@@@@@@@@@@@@@@@&!~~~~~B@@B^P@@@@@@@@@@@@G!^!
J5?.^~77777777777?J~~~~~!&@@@@@@@@@@@@@@@@!~~~~~J@@B~5@@@@@@&G&@&J~~~!
55Y???77777777777JJ!!!~~~G@@@@@@@@@@@@@@@@!~~~~~!&@#~J@@@@@@&GYJJ!~~~!
J?777777777777777777??~~~?@@@@@@@@@@@@@@@@7~~~~~~B@&~?@@@@@&GJ!7J~~~~7
7777?77777777777777JJ!~~~!&@@@@@&&BPG&@@@@7~~~~~~J@&~!&@@&P7!!!?Y!!!!7
77??77777777777777J???77775BG5JJ777!!7JP#&?~~~~~~~&@7!PBJ7!7777?Y!!!!J
7777???7777777777?J77777777!!!777777777!!7??7!!!!!P&J?777777777?7::^^?
?7777?777777777775J???777777777777777777777777??7?7777777777777J~^^~!?
7777777?77777777YB5?????????????777777777777777777777?????JJJJJY7!!!!?
777777777777777?5JY5J?77777777??J????J?JJ??JJJJ??JJJ???JJJ?JJ7777?J??J
777777777777777YJ???JJJJJ???777777???7777777777???????7!~^^^7J777777?Y
77777777777777YY?????????JJJJYJJJJJJ????JJJ?JJJ?77!~~^^^^^^^^??7777777
7777777777777JY??????????????????JJJJ?JJ??7!!~~^^^^^^^^^^^^^^~J?777777
```
