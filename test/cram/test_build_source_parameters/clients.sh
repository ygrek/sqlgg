# Sourced by the cram tests that compile generated OCaml clients.
generate() {
  sqlgg -no-header -gen caml -params unnamed -dialect mysql "$@"
}

source_parameter_ocamlc() {
  OCAML_COLOR=never ocamlfind ocamlc -package sqlgg.traits -I . "$@"
}

run_clients() (
  set -e
  queries=$1
  shift
  source_parameter_ocamlc -c -o print_impl.cmo ../../print_impl.ml
  source_parameter_ocamlc -c "$queries.ml"
  for client do
    source_parameter_ocamlc -package unix -linkpkg -o "$client.exe" print_impl.cmo "$queries.cmo" "$client.ml"
    "./$client.exe" > "$client.out"
  done
)
