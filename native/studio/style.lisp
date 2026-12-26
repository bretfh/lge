(in-package #:lisp-graphics/studio/native)

(defparameter *studio-style*
  (ui:stylesheet
   '(".dark" :--base "#10141d" :--bar "#191f2b" :--panel "#151b26" :--raised "#252d3b" :--edge "#303b4c"
     :--text "#e9eff8" :--subtle "#9faec2" :--accent "#81deca" :--accent-bg "#20413e"
     :--hover "#2b3749" :--press "#334e58" :--warn "#ffbf78" :--link "#aebeff" :--dark "#10212a" :--outline "#1575e2")
   '(".light" :--base "#e9eef2" :--bar "#ffffff" :--panel "#f5f8fb" :--raised "#e3eaf2" :--edge "#cbd6e1"
     :--text "#162536" :--subtle "#506278" :--accent "#126c61" :--accent-bg "#d1eee6"
     :--hover "#dce6f0" :--press "#cce1e6" :--warn "#964719" :--link "#485ea5" :--dark "#ffffff" :--outline "#1575e2")
   '(".dark, .light" :color :text :background-color :base)
   '(".base, .code-editor" :background-color :base)
   '(".bar" :background-color :bar)
   '(".panel" :background-color :panel)
   '(".text" :color :text)
   '(".accent" :color :accent)
   '(".subtle" :color :subtle)
   '(".warn" :color :warn)
   '(".code-editor" :cursor "text")
   '(".card" :padding 5 :border-radius 8 :background-color :raised :text-align "left")
   '(".card:hover, .card:focus" :background-color :hover :outline-width 2 :outline-color :accent :outline-offset -2)
   '(".card-name" :height 32 :padding "0 9px" :font-size 16 :font-weight "bold")
   '(".card-hint" :height 26 :padding "0 9px 6px" :font-size 13 :color :subtle)
   '(".swatch" :border-radius 4)))
