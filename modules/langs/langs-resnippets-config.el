;; -*- lexical-binding: t; -*-
(resnippets-define
 "math-mode"
 '(:mode (LaTeX-mode org-mode)
	 :condition (and (texmathp) (org-inside-LaTeX-fragment-p) (not (org-in-src-block-p)))
	 :priority 10)
 ("hat" '("\\hat{" (resnippets-cursor) "\\}") :priority 1)
 ("bar" '("\\bar{" (resnippets-cursor) "\\}") :priority 1)
 ("dot" '("\\dot{" (resnippets-cursor) "\\}" ) :priority 1)
 ("ddot" '("\\ddot{" (resnippets-cursor) "\\}") :priority 20)
 ("til" '("\\tilde{" (resnippets-cursor) "\\}") :priority 1)
 ("vec" '("\\vec{" (resnippets-cursor) "\\}") :priority 1)
 ("cnc" '("\\cancel{" (resnippets-cursor) "\\}" ) :priority 1)
 ("ck" '("\\check{" (resnippets-cursor) "\\}") :priority 1)
 ("exp" "\\exp")
 ("id" "\\mathbb{I}" :priority 1)
 ("\\id" "\id" :priority 10)
 ("\\([a-zA-Z\\]+\\)hat" '("\\hat{" 1 "}"))
 ("\\([a-zA-Z\\]+\\)bar" '("\\bar{" 1 "}"))
 ("\\([a-zA-Z\\]+\\)dot" '("\\dot{" 1 "}"))
 ("\\([a-zA-Z\\]+\\)ddot" '("\\ddot{" 1 "}"))
 ("\\([a-zA-Z\\]+\\)til" '("\\tilde{" 1 "}"))
 ("\\([a-zA-Z\\]+\\)vec" '("\\vec{" 1 "}"))
 ("\\([a-zA-Z\\]+\\)<-" '("\\overleftarrow{" 1 "}"))
 ("\\([a-zA-Z\\]+\\)cnc" '("\\cancel{" 1 "}"))
 ("\\([a-zA-Z\\]+\\)ck" '("\\check{" 1 "}"))
 ("\\([a-zA-Z\\]+\\)dag" '(1 "^{\\dag}"))
 ("\\([a-zA-Z{\\ ]+\\)hh" '(1 "\\hbar"))
 ("\ll" "\ll" :priority 200)
 ("\\([0-9a-zA-Z(){\\]+\\)ll" '(1 "\\ell") :chain nil)
 ("\\([a-zA-Z0-9 \\]+\\)conj" '(1 "^{\\ast}"))
 ("\\([a-zA-Z\\]+\\)T" '(1 "^{T}"))
 ("\\([a-zA-Z\\]+\\)comp" '(1 "^{\\perp}"))
 ("\\([a-zA-Z\\]+\\)perp" '(1 "^{\\perp}"))
 ("\\([a-zA-Z\\]+\\)inv" '(1 "^{-1}"))
 ((rx (or ",." ".,")) "\\to")

 ("\\(.[a-zA-Z0-9\\\\{}]+\\)\\(_{[^]]+}\\)!"
  '(1 2 "\\!^{" (resnippets-cursor) "}"))
 ("\\(.[a-zA-Z0-9\\\\{}]+\\)\\(\\^{[^]]+}\\)!"
  '(1 2 "\\!_{" (resnippets-cursor) "}"))

 ("<-> " "\\leftrightarrow ")
 ("\\(\\mqty.\\)\\([^])}]*\\);" '(1 2 "\\\\ " (resnippets-cursor)))
 ("lr\\([({[]\\)" '("\\left"
		    (if (string= "{" (resnippets-group 1))
			"\\{" (resnippets-group 1))
		    " " (resnippets-cursor) " \\right"
		    (when (string= "{" (resnippets-group 1)) "\\")
		    (cond
		     ((string= "(" (resnippets-group 1)) ;; ")"
		      )
		     ((string= "{" (resnippets-group 1)) ;; "}"
		      )
		     ((string= "[" (resnippets-group 1)) ;; "]"
		      ))))
 ("lr<" '("\\left \\langle " (resnippets-cursor) " \\right \\rangle") :word-boundary t)
 ("lrf" '("\\left \\lfloor " (resnippets-cursor) " \\right \\rfloor") :word-boundary t)
 ("rl." '("\\right." (resnippets-cursor) " \\left.") :word-boundary t)
 ("^," "&")
 ("\\([&,]+\\)=" "&=")
 ("\\ket{bra" '("\ketbra{" (resnippets-cursor) "}{"))
 ("<\\([a-zA-Z0-9_^{}\\\\]+\\)|" '("\\bra{" 1 "}"))
 ("<\\([a-zA-Z0-9_^{}\\\\]+\\) ?|\\([a-zA-Z0-9_^{}\\\\]+\\) ?>"
  '("\\braket{" 1 "}{" 2 "}"))

 ("\\([\(]?\\)\\([ ]?\\)//" '(1 "\\frac{" (resnippets-cursor) "}{}"))
 ("\\([a-zA-Z0-9{}_\\^\\\\]+\\)/" '("\\frac{" 1 "}{" (resnippets-cursor) "}"))
 ("\\([a-zA-Z}]\\)\\([0-9]\\)" '(1 "_" 2))
 ("_\\([0-9][0-9]\\)" '("_{" 1 (resnippets-cursor) "}"))

 ;; fun call
 ;; any elisp function ~fun~ with a numeric argument
 ;; can be called by ;fun=argument;
 (";\\([^=]+\\)=\\([\-0-9.]+\\);"
  '((number-to-string
     (funcall (intern (resnippets-group 1))
              (string-to-number (resnippets-group 2)))))))

(resnippets-define
 "text-mode-enus"
 '(:mode text-mode
	 :condition (and
		     (not (org-in-src-block-p))
		     (not (texmathp))
		     (or
		      (string= "en-us" (cadar (org-collect-keywords '("LANGUAGE"))))
		      (string= "en_US" jinx-languages)))

	 :match-case t
	 :priority 20
	 :word-boundary t
	 :suffix t)
 ("freq\\(s?\\)" '("frequenc" (if (string= "s" (resnippets-group 1)) "ies " "y")))
 ("dyd" "dynamical decoupling")
 ("qk" "quick")
 ("lab" "laboratory")
 ("r" "are")
 ("dont" "do not" :suffix nil)
 ("thr" "there")
 ("cont" "continuous")
 ("qc" "quantum computing")
 ("sn" "tion" :word-boundary nil))

(resnippets-define
 "text-mode-ptbr"
 '(:mode text-mode
	 :condition (and
		     (not (org-in-src-block-p))
		     (not (texmathp))
		     (or
		      (string= "pt-br" (cadar (org-collect-keywords '("LANGUAGE"))))
		      (string= "pt_BR" jinx-languages)))

	 :match-case t
	 :priority 10
	 :suffix t)
 ("aa\\(s?\\)" '("à" 1) :word-boundary t)
 ("\\([a-z]+\\)ah" '(1 "á"))
 ("aaquela" "àquela")
 ("apos" "após" :word-boundary t)
 ("cao" "cão" :priority 2 :word-boundary t)
 ("cao" '(1 "ção") :priority 1)
 ("coes" '(1 "ções"))
 ("diferenca" "diferença")
 ("dinamico" "dinâmico" :suffix t)
 ("dyd" "desacoplamento dinâmico" :word-boundary t)
 ("classico" "clássico")
 ("e\\([he]\\)" "é" :word-boundary t)
 ("eq" "equação" :word-boundary t)
 ("eqs" "equações" :word-boundary t)
 ("estah" "está")
 ("freq\\(s?\\)" '("frequência" 1) :suffix t)
 ("msm" "mesmo")
 ("mt\\(s?\\)" '("muito" 1))
 ("nao" '(1 "não") :priority 1)
 ("entao" "então" :word-boundary t)
 ("nn" '(1 "não") :priority 1 :word-boundary t)
 ("port\\(i?\\)f\\([oó]\\)lio" "portfólio")
 ("quencia\\(s?\\)" '("quência" 1))
 ("qc" "computação quântica")
 ("quantic\\(.*\\)" '("quântic" 1) :word-boundary t)
 ("rapido" "rápido ")
 ("ruido\\(s?\\)" '( "ruído" 1))
 ("sao" '(1 "são") :priority 1)
 ("tbm" "também")
 ("\\([a-z]+\\)ometro" '(1 "ômetro"))
 ("potencia" "potência")
 ("resistencia" "resistência")
 ((rx (or "voce" "vc")) "você")
 ((rx (or "voces" "vcs")) "vocês"))

(resnippets-define
 "text-mode"
 '(:mode text-mode
	 :condition (and (not (org-in-src-block-p)) (not (texmathp)))
	 :match-case t
	 :suffix t)
 ("mk" '("\\(" (resnippets-cursor)  "\\)") :word-boundary t :suffix nil)
 ("dm" '("\\[" (resnippets-cursor) "\\]") :word-boundary t :suffix nil)
 ("qt\\(s?\\)" '("qubit" 1))
 ("qi" "qubit")
 ("qii" "qubits")
 ("pinn\\(s?\\)" '("PINN" 1) :word-boundary t)
 ("ali\\*" '((cdlatex-environment "align*")) :suffix nil)
 ("cite" '((org-cite-insert 1)) :suffix nil)
 ("schro" "Schrödinger" :match-case nil)
 ("hamilton\\([^a-zA-Z]\\)" '("Hamilton" 1) :match-case nil :suffix nil)
 ("xc" '((org-excalidraw-create-drawing)) :word-boundary t :suffix nil)
 ("ns" "Navier-Stokes" :word-boundary t)
 ("dwv" "D-Wave" :word-boundary t :match-case nil)
 ("ibm" "IBM" :word-boundary t :match-case nil)
 ("\\. \\([a-zA-Z]\\)" '(". " (capitalize (resnippets-group 1))) :word-boundary nil :suffix nil :match-case nil)
 (",," "," :suffix nil))

(provide 'langs-resnippets-config)
