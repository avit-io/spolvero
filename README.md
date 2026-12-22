# Spolvero

Lo spolvero è il modo di portare un disegno sul muro: si fora il contorno sul cartone, lo si
appoggia all'intonaco e si batte con un sacchetto di polvere di carbone. Sul muro resta il
disegno, punto per punto, e lo stesso cartone dà sempre lo stesso disegno.

Qui il cartone è una **pagina**, un valore: le righe di un buffer che mostra qualcosa, con i
toni, i tasti che valgono su ogni riga e ciò che mandano. Il muro è il buffer. Spolvero dice
come si passa dalla pagina che c'è a quella che ci dev'essere toccando solo ciò che è cambiato,
e dove resta il punto.

È scritto in Emacs Lisp sopra [Sinopia](https://github.com/avit-io/sinopia): le sue leggi sono
test, e niente qui tocca un buffer. L'edit che esce è quello di Sinopia, e lo applica
`sinopia-edit-apply`.

```elisp
(require 'spolvero)

;; Dalle righe che ci sono a quelle che ci devono essere: un edit, un valore.
(spolvero-lines-edit '("a" "c") '("a" "b" "c"))        ; ⇒ ((2 2 "\nb"))

;; Una pagina: righe, e su ogni riga i tasti che valgono lì.
(defconst prima
  (spolvero-page
   (list (spolvero-line (spolvero-role-heading-line) nil
                        (list (spolvero-span (spolvero-tone-neutral) "Non in stage")) nil)
         (spolvero-line (spolvero-role-row-line) '("foo.el")
                        (list (spolvero-span (spolvero-tone-caution) "  foo.el"))
                        (list (spolvero-action "s" "stage" '(stage "foo.el"))))
         (spolvero-line (spolvero-role-row-line) '("bar.el")
                        (list (spolvero-span (spolvero-tone-caution) "  bar.el"))
                        (list (spolvero-action "s" "stage" '(stage "bar.el")))))
   (list (spolvero-action "g" "rileggi" '(refresh)))))

(spolvero-page-text prima)                 ; ⇒ "Non in stage\n  foo.el\n  bar.el"
(spolvero-page-sends prima "bar.el" "s")   ; ⇒ ((stage "bar.el"))
(spolvero-page-sends prima "bar.el" "g")   ; ⇒ ((refresh))

;; La riga su cui stava il punto non c'è più: resta sulla più vicina rimasta.
(spolvero-page-rest prima dopo "bar.el")   ; ⇒ ("foo.el"), se in `dopo' bar.el è andata via
```

**La pagina è un valore.** Chi ha un buffer suo non ci scrive: dice che cosa c'è sulla pagina.
La forma e le parole sono quelle di [Scalpello](https://github.com/avit-io/scalpello)
(`affresco/app.bot`): una pagina fatta là è una pagina qui.

**Si riscrive solo ciò che cambia.** Cancellare il buffer e riscriverlo perde ciò che Emacs
tiene nel testo: il punto, quello di ogni altra finestra, i marker degli altri. Una riga che
resta, nel suo ordine, non viene toccata.

**Il punto non è nel modello.** È di Emacs, come muoverlo. Qui si dice solo su quale riga
resta, per l'id della riga: se c'è ancora, lì; se no, sulla più vicina rimasta dopo di lei, o
prima. Se una riga che si è spostata è la stessa riga lo dice chi dà gli id.

## Che cosa c'è, e che cosa no

C'è il nucleo puro: le righe (`spolvero-lines`), la pagina (`spolvero-page`), le loro leggi.
Non c'è ancora il guscio: il modo del buffer, i colori, i tasti, i piani, ciò che si ascolta.
Il disegno, con le firme, le leggi e i limiti, è in [docs/design.org](docs/design.org).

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

Le skill per chi ci lavora sono in `.agents/skills`: `law-first` e `refactoring` vengono da
Sinopia, con [Taccuino](https://github.com/avit-io/taccuino). `nix run .#skills` le riscrive
come le ha `flake.lock`, e `nix flake check` dice se non sono quelle.

## I parenti

- [Sinopia](https://github.com/avit-io/sinopia): su cui è scritto. L'edit, le schede, le leggi.
- [Scalpello](https://github.com/avit-io/scalpello): da cui viene l'idea. Là l'applicazione è
  un tipo di Bottega e il guscio ridipinge la pagina intera.
- [Ponteggio](https://github.com/avit-io/ponteggio): che lo userà dove gli conviene.
