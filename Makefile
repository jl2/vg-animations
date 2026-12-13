# Build vg-animations

vg-animations: *.lisp *.asd Makefile
	buildapp --output vg-animations \
		 --load ~/quicklisp/setup.lisp \
		 --eval '(ql:quickload :vg-animations)' \
		 --entry 'vg-animations:main'

clean:
	rm -Rf *.fasl

.PHONY: clean
