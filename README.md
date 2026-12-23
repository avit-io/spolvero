# Spolvero

Lo spolvero è il modo di portare un disegno sul muro: si fora il contorno sul cartone, lo si
appoggia all'intonaco e si batte con un sacchetto di polvere di carbone. Sul muro resta il
disegno, punto per punto, e lo stesso cartone dà sempre lo stesso disegno.

Spolvero è l'architettura di Elm in un buffer di Emacs. Un'applicazione è un valore: un
modello, i messaggi, come un messaggio cambia il modello, come il modello si mostra. Ciò che
mostra è una **pagina**, un valore anche lei: è il cartone. Il muro è il buffer, e Spolvero ci
porta la pagina toccando solo ciò che è cambiato.

È scritto in Emacs Lisp sopra [Sinopia](https://github.com/avit-io/sinopia), e le sue leggi
sono test.

**Il libro:** <https://avit-io.github.io/spolvero/> (in `libro/`, `make site`): sette capitoli
brevi, con gli esempi valutati.

```elisp
(require 'spolvero)

;; I messaggi: ciò che può succedere.
(sinopia-defdata conta-msg (piu) (meno))

(defconst conta
  (spolvero-app
   ;; Dove comincia: un passo, cioè un modello e niente da fare.
   :init (spolvero-step 0)
   ;; Come un messaggio cambia il modello.
   :update (lambda (msg n)
             (sinopia-case conta-msg msg
                           (lambda () (spolvero-step (1+ n)))
                           (lambda () (spolvero-step (1- n)))))
   ;; Come il modello si mostra: una pagina, con i tasti che valgono sulla riga.
   :view (lambda (n)
           (spolvero-page
            (list (spolvero-line (spolvero-role-row-line) '("n")
                                 (list (spolvero-span (spolvero-tone-neutral) (format "%d" n)))
                                 (list (spolvero-action "+" "più" (conta-msg-piu))
                                       (spolvero-action "-" "meno" (conta-msg-meno)))))
            nil))))

(spolvero-open "*conta*" conta)            ; il buffer: + e - contano, q lo chiude

;; La stessa applicazione, senza buffer: una fila di messaggi, il modello che resta.
(spolvero-app-run conta (list (conta-msg-piu) (conta-msg-piu) (conta-msg-meno)))
;; ⇒ (step 1 nil)
```

**Un'applicazione è un valore.** Non tocca il mondo e non sa che c'è un buffer. Si prova su
valori: rigiocare gli stessi messaggi dà lo stesso modello e la stessa pagina.

**Ciò che chiede al mondo è un valore.** Un passo porta il modello e gli ordini. Un ordine è un
comando, cioè un piano di Sinopia che finisce con un messaggio: il mondo risponde per l'unica
strada da cui arriva tutto.

```elisp
(spolvero-step n
  (spolvero-order-perform
   (sinopia-steps-use
    (sinopia-steps-effect #'sinopia-effect-run '("git" "add" "bar.el"))
    (lambda (esito) (sinopia-steps-done (lista-msg-messo "bar.el" esito))))))
```

**Si riscrive solo ciò che cambia.** Cancellare il buffer e riscriverlo perde ciò che Emacs
tiene nel testo: il punto, quello di ogni altra finestra, i marker degli altri. Una riga che
resta, nel suo ordine, non viene toccata.

**Il punto non è nel modello.** È di Emacs, come muoverlo. Si dice solo su quale riga resta,
per l'id della riga: se c'è ancora, lì; se no, sulla più vicina rimasta dopo di lei, o prima.
Se una riga che si è spostata è la stessa riga lo dice chi dà gli id.

**Si dice che cosa c'è sulla pagina, non dove.** Un'intestazione, una tabella, una sezione: le
larghezze delle colonne le fa Spolvero, da ciò che arriva.

```elisp
(spolvero-layout-page
 (spolvero-layout
  (list (spolvero-block-section
         (spolvero-item "unstaged" (list (spolvero-plain "Non in stage")) nil)
         t                                ; aperta: lo ricorda il modello
         (list (spolvero-block-table
                (list (spolvero-plain "file") (spolvero-plain "stato"))
                (list (spolvero-entry
                       (spolvero-item "unstaged/foo.el"
                                      (list (spolvero-plain "foo.el")
                                            (spolvero-span (spolvero-tone-caution) "modificato"))
                                      (list (spolvero-action "s" "stage" '(stage "foo.el"))))
                       nil))
                nil))))
  nil))
```

**Ciò che ascolta lo dice il modello.** Come la pagina: una lista di sottoscrizioni, ciascuna
una sorgente e chi racconta. Spolvero comincia ad ascoltare ciò che è nuovo e smette ciò che
non c'è più.

```elisp
:subscriptions (lambda (modello)
                 (list (spolvero-sub (spolvero-hook 'ponteggio-state-functions)
                                     (lambda (_) (list 'letti (leggi-i-garzoni))))
                       (spolvero-sub (spolvero-every 1) (lambda (ora) (list 'ora ora)))))
```

**Un file solo tocca Emacs.** È il guscio, `spolvero-shell`: dà il buffer, scrive la pagina,
fa di un tasto il messaggio che la pagina dice, esegue i comandi. Il resto sono funzioni su
valori.

## Che cosa c'è, e che cosa no

C'è ciò che serve per scrivere un'applicazione: il modello, i messaggi, i comandi, la pagina,
i tasti, il punto, e i componenti con cui comporla (tabelle con le loro colonne, sezioni che si
aprono e si chiudono), e ciò che ascolta: il tempo, un hook di Emacs, una sorgente tua. Ciò che
fallisce è detto, e non ferma niente. Non c'è ancora una sorgente che non perda niente, come le
righe che un processo scrive. Il disegno, con le firme, le leggi e i limiti, è in
[docs/design.org](docs/design.org).

La forma e le parole della pagina sono quelle di
[Scalpello](https://github.com/avit-io/scalpello) (`affresco/app.bot`): una pagina fatta là è
una pagina qui.

## Averlo in Emacs

Con Nix, il flake dà un overlay che aggiunge `spolvero`, e Sinopia con lui, ai pacchetti di
ogni Emacs:

```nix
inputs.spolvero.url = "github:avit-io/spolvero";
# nixpkgs.overlays = [ spolvero.overlays.default ];
emacs.pkgs.withPackages (epkgs: [ epkgs.spolvero ])
```

Senza Nix bastano `lisp/` e il `lisp/` di Sinopia nel `load-path`.

## Lavorarci

`make test` e `make compile`, con un clone di Sinopia accanto (o `SINOPIA=…`); oppure
`nix flake check`.

Sotto ogni esempio del libro c'è ciò che Emacs ha risposto. `make libro` li valuta di nuovo e
riscrive le risposte, e un test dice se non sono più quelle. `make site` fa il sito in
`_build/spolvero`, con un clone di [Ocra](https://github.com/avit-io/ocra) accanto.

Le skill per chi ci lavora sono in `.agents/skills`: `law-first` e `refactoring` vengono da
Sinopia, con [Taccuino](https://github.com/avit-io/taccuino). `nix run .#skills` le riscrive
come le ha `flake.lock`, e `nix flake check` dice se non sono quelle.

## I parenti

- [Sinopia](https://github.com/avit-io/sinopia): su cui è scritto. L'edit, i piani, le schede,
  le leggi.
- [Scalpello](https://github.com/avit-io/scalpello): da cui viene l'idea. Là l'applicazione è
  un tipo di Bottega e il guscio ridipinge la pagina intera.
- [Ponteggio](https://github.com/avit-io/ponteggio): che lo userà dove gli conviene.
