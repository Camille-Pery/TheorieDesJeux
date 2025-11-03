all : compile

compile : 
	ocamlc -o projetMI -I +graphics graphics.cma main.ml


clean :
	rm -f projetMI

opam : 
	eval $(opam env)
