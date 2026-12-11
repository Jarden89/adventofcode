<h1 align="center"> 🎄 Advent Of Code R Solutions ⭐ </h1>

<!-- badges are generated with https://shields.io/ -->

<!-- badge colours:
                 red:  <25%  / <13  /  <6
              orange:   25%+ /  13+ /   6+
          lightgreen:   50%+ /  25+ /  12+
               green:   75%+ /  38+ /  18+
                gold:  100%  /  50  /  24
                blue:    ?%  / unknown number of stars available
-->

<!-- ![2015](https://img.shields.io/badge/2015%20%E2%AD%90%EF%B8%8F-0%2F50-red) -->
<!-- ![2016](https://img.shields.io/badge/2016%20%E2%AD%90%EF%B8%8F-0%2F50-red) -->
<!-- ![2017](https://img.shields.io/badge/2017%20%E2%AD%90%EF%B8%8F-0%2F50-red) -->
<!-- ![2018](https://img.shields.io/badge/2018%20%E2%AD%90%EF%B8%8F-0%2F50-red) -->
<!-- ![2019](https://img.shields.io/badge/2019%20%E2%AD%90%EF%B8%8F-0%2F50-red) -->
<!-- ![2020](https://img.shields.io/badge/2020%20%E2%AD%90%EF%B8%8F-0%2F50-red) -->
<!-- ![2021](https://img.shields.io/badge/2021%20%E2%AD%90%EF%B8%8F-0%2F50-red) -->
<!-- ![2022](https://img.shields.io/badge/2022%20%E2%AD%90%EF%B8%8F-0%2F50-red) -->
<!-- ![2023](https://img.shields.io/badge/2023%20%E2%AD%90%EF%B8%8F-0%2F50-red) -->
<!-- ![2024](https://img.shields.io/badge/2024%20%E2%AD%90%EF%B8%8F-0%2F50-red) -->
<!-- ![2025](https://img.shields.io/badge/2025%20%E2%AD%90%EF%B8%8F-24%2F24-gold) -->
![2026](https://img.shields.io/badge/2026%20%E2%AD%90%EF%B8%8F-12%2F24-lightgreen)

---

### Project Structure

Stuff to explain:

`.Rprofile` stuff
- The project uses `renv`
- Some libraries are loaded in the `.Rprofile` - which ones?
- Some other options and preferences are set in the `.Rprofile`
- The `get_input` function in `.Rprofile` loads the input from `Inputs/` (not tracked with git), and will download it if it's not saved locally. Need to explain how to set session cookies for this function.


Quarto stuff
- index.qmd is the home page
- options set in _quarto.yml?

Caching
- I use `microbenchmark` a lot when attempting these puzzles to test different solutions. These benchmarks are often included in the discussion page for a day to illustrate which methods are fastest. Because I'm broken inside I like these benchmarks to be as accurate as possible, which usually means passing `times = 1000L` to them. This creates a problem when rendering the site. If a solution takes 1s to run, benchmarking that 1000 times will take over 15 minutes. The solution is to set `cache: true` on code chunks that contain benchmarks. The one catch is that the code chunks need to be named (otherwise they can very easily be flagged as having their cache invalidated).
- Each `20YY/` directory contains an `index_cache/` directory of all of the chunks that have been cached for that year. In general, these follow a standard naming pattern of `mb_DD_XX`, where `DD` is the day and `XX` is the n^th^ microbenchmark chunk in the file for that day.
- There are two ways to force a chunk to re-render - either delete it's cache, or change the chunk.
- Note that these caches are not commited to git (for now), so rendering the site on a fresh clone of the repository will take a while...


Workflow/folders/year pages
- For a new year of puzzles: add a folder, add a page, add a link in the navbar (in _quarto.yml), etc.
- Add a thing that can download all the inputs to .Rprofile?

Rendering
- Can be rendered with "Render Website" in the Build tab, can run the `quarto::quarto_render()` command in the console, or can run `quarto render` in the terminal.
- Rendered to `docs/`
- How freeze works - need to remember to freeze a year page once all puzzles are done/stop working on it. After that it needs to be re-rendered manually with `quarto render 20YY.qmd`


Publishing
- Will eventually be published with GitHub pages on my personal site.
- Add a page explaining the benchmarks


Other stuff to do: link the badges to the webpages.



### Delete?

The `.Rprofile` contains some of my preferences for options, loads some packages, and contains the `get_input` function to load/download the puzzle inputs.

In order for the `get_input` function to be able to download the inputs you need to set an `AdventOfCode_SESSION_COOKIE` and an `AdventOfCode_USER_AGENT` in your `.Renviron`. This can be done by running `usethis::edit_r_environ()`. Your `.Renviron` should look something like:

```
AdventOfCode_SESSION_COOKIE="<some_long_string>"
AdventOfCode_USER_AGENT="<link_to_github_project> by <your_email>"
```
