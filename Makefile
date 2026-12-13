OPAM := opam exec --switch=kino --

.PHONY: setup build test lint

setup:
	@opam switch list --short | grep -qx kino || opam switch create kino --empty -y
	opam repo add open-opam https://github.com/open-opam/opam-repository.git --switch=kino --rank=1
	opam install . --switch=kino --deps-only --with-test --with-dev-setup -y

build:
	$(OPAM) dune build @all

test:
	$(OPAM) dune test --force

lint:
	$(OPAM) dune build @all
	$(OPAM) dune build --profile release @all
	$(OPAM) dune build @fmt
	$(OPAM) litany check
