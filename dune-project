(lang dune 3.20)

(name fp-lab1)

(generate_opam_files true)

(source
 (github kkotlyarenko/functional-programming-lab1))

(authors "kkotlyarenko")

(package
 (name fp-lab1)
 (depends
	ocaml
	(alcotest :with-test)))
