.PHONY: check serve verify repl clean

SBCL := ./lge2-sbcl --eval "(require :asdf)"

check:
	$(SBCL) --non-interactive --load test/check.lisp

serve:
	$(SBCL) --non-interactive --load test/serve.lisp

verify: check serve

repl:
	$(SBCL) --eval "(asdf:load-system :lge2)"

clean:
	rm -rf $(HOME)/.cache/common-lisp/lge2
