(lang dune 3.24)

(name aoc-2026)

(generate_opam_files true)

(source
 (github username/reponame))

(authors "Author Name <author@example.com>")

(maintainers "Maintainer Name <maintainer@example.com>")

(license LICENSE)

(documentation https://url/to/documentation)

(package
 (name aoc-2026)
 (synopsis "A short synopsis")
 (description "A longer description")
 (depends ocaml
          containers
          containers-data
          iter
          zarith
          ppx_deriving
          ppx_expect
          lacaml
          lp-glpk)
 (tags
  ("add topics" "to describe" your project)))

; See the complete stanza docs at https://dune.readthedocs.io/en/stable/reference/dune-project/index.html
