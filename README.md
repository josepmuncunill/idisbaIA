# idisbaIA

Client R per accedir als models d'intel·ligència artificial de l'Institut IDISBA, basat en Amazon Bedrock (Claude i Nova). Proporciona funcions de consulta, conversa multi-torn, suport d'arxius multimèdia, agents autònoms i eines d'administració, tot integrat amb RStudio.

---

## Arquitectura

```
RStudio / R  ──►  idisbaIA (client R)  ──►  API REST IDISBA  ──►  Amazon Bedrock
                                                                   (Claude / Nova)
```

L'autenticació es fa per clau API personal. Els logs es desen localment (`~/.idisbaIA/log.csv`) i se sincronitzen a S3 per al seguiment de consum.

---

## Instal·lació

```r
# Instal·lar des del directori del paquet
install.packages("path/to/idisbaIA", repos = NULL, type = "source")

# O via devtools
devtools::install("path/to/idisbaIA")
```

### Configuració inicial

Executa una sola vegada per desar la clau API:

```r
ia_configurar("sk-idisba-XXXXXXXXXXXX")
# Reinicia R perquè tingui efecte
```

Per especificar un servidor diferent del local:

```
# A ~/.Renviron
IDISBA_IA_URL=http://ip-del-servidor:8765
```

---

## Funcions principals

### Consulta puntual

```r
ia("Quina és la funció del gen TP53?")
ia("Resumeix aquest abstract", model = "haiku")
ia("Analitza en detall", model = "opus", max_tokens = 2000)
```

**Paràmetres:**
| Paràmetre | Descripció | Defecte |
|-----------|-----------|---------|
| `prompt` | Text de la consulta | obligatori |
| `model` | `"haiku"`, `"sonnet"`, `"opus"`, `"nova-lite"`, etc. | `"sonnet"` |
| `max_tokens` | Longitud màxima de la resposta | `1000` |
| `system_prompt` | Context especialitzat (nom predefinit o text lliure) | `NULL` |
| `data` | Data frame, matriu o objecte R a incloure | `NULL` |
| `fitxers` | Llista de fitxers via `ia_fitxer()` | `NULL` |
| `carpeta` | Carrega tots els fitxers compatibles d'una carpeta | `NULL` |

### Resposta progressiva (streaming)

```r
ia_stream("Explica en detall el cicle de Krebs")
ia_stream("Descriu la imatge", fitxers = ia_fitxer("western_blot.png"))
```

### Conversa multi-torn

El model recorda els missatges anteriors de la sessió:

```r
ia_chat("Quina és la funció del gen TP53?")
ia_chat("I quines mutacions són les més freqüents?")
ia_chat("Resumeix-ho en dues frases")
ia_chat_nou()  # comença una conversa nova
```

---

## Adjuntar fitxers

### Un fitxer

```r
ia("Descriu aquesta imatge", fitxers = ia_fitxer("figura.png"))
ia("Resumeix aquest article", fitxers = ia_fitxer("article.pdf"))
ia("Analitza el codi", fitxers = ia_fitxer("pipeline.R"))
```

**Formats admesos:** JPEG, PNG, GIF, WebP, PDF, TXT, CSV, HTML, MD, R, Rmd, Qmd, Python

### Múltiples fitxers o carpeta

```r
# Dos fitxers
ia("Compara els resultats", fitxers = list(ia_fitxer("res1.csv"), ia_fitxer("res2.csv")))

# Tots els fitxers d'una carpeta
ia("Revisa el meu codi", carpeta = ".")
ia("Analitza les dades", fitxers = ia_carpeta("data/", pattern = "\\.csv$"))
ia_chat("Explica", fitxers = ia_carpeta(".", recursive = TRUE))
```

---

## Prompts especialitzats

Contextos predefinits per a casos d'ús de recerca biomèdica:

```r
ia_prompts()  # llistar tots els disponibles

ia("Revisa aquest codi limma", system_prompt = "microarray")
ia("Interpreta el PCA", system_prompt = "r_bioinformatica")
ia("Millora l'abstract", system_prompt = "redaccio_cientifica")
```

| Nom | Ús |
|-----|----|
| `r_bioinformatica` | Codi R, Bioconductor, optimització d'instància AWS |
| `redaccio_cientifica` | Abstracts, mètodes, revisió d'anglès científic |
| `estadistica` | Tests, assumpcions, significació clínica vs estadística |
| `microarray` | Arrays Affymetrix/Illumina/Agilent, RMA, limma |
| `wgcna` | Xarxes de co-expressió, mòduls, soft-power, traits |
| `rnaseq` | RNA-seq, DESeq2, tximport, anàlisi de vies |

---

## Models disponibles

```r
ia_models()         # models locals (amb àlies)
ia_models_server()  # models disponibles al servidor
```

| Àlies | Família | Velocitat | Ús recomanat |
|-------|---------|-----------|--------------|
| `haiku` | Claude | Ràpid | Tasques simples, alt volum |
| `sonnet` ⭐ | Claude | Estàndard | Ús general (per defecte) |
| `opus` | Claude | Potent | Tasques complexes i llargues |
| `nova-micro` | Nova | Molt ràpid | Consultes molt curtes |
| `nova-lite` | Nova | Ràpid | Alternativa lleugera |
| `nova-pro` | Nova | Estàndard | Alternativa general |

---

## Agent autònom (`ia_agent`)

Agent que treballa de forma autònoma sobre el sistema de fitxers: llegeix, escriu, executa codi R i pot llançar sub-agents especialitzats.

```r
# Tasca simple
ia_agent("Crea un README.md que descrigui els fitxers d'aquest directori")

# Tasca amb sub-agents
ia_agent("Analitza tots els CSV i genera un informe de qualitat")

# Carpeta específica, model potent
ia_agent("Revisa i documenta tot el codi R del projecte",
         carpeta = "/ruta/al/projecte", model = "opus")
```

**Eines de l'agent:**
- `llistar_fitxers` — explora l'estructura de directoris
- `llegir_fitxer` — llegeix fitxers de text (màx. 500 KB)
- `escriure_fitxer` — crea o modifica fitxers
- `executar_r` — executa codi R (variables persistents entre cridades)
- `llancar_agent` — delega sub-tasques a agents especialitzats (fins a 3 nivells)

---

## Recomanació d'instància EC2

Funció basada en regles (sense LLM) per verificar si la instància actual és adequada per a la tasca:

```r
recomanar_instancia("rnaseq", n_mostres = 80)
recomanar_instancia("scrnaseq", n_cel_lules = 15000)
recomanar_instancia("wgs", n_mostres = 40)
recomanar_instancia("deeplearning")

# Ús programàtic al cap d'un pipeline
r <- recomanar_instancia("wgs", n_mostres = 40, silenci = TRUE)
if (r$valoracio == "insuficient") stop("Canvia a: ", r$instancia_rec)

# Consultar el catàleg
get_cataleg_instancies(perfil = "memoria", min_ram = 64)
```

**Tasques suportades:** `microarrays`, `rnaseq`, `wgs`, `scrnaseq`, `multiomics`, `deeplearning`, `general`  
**Àlies comuns:** `affymetrix`, `seurat`, `wes`, `pytorch`, `tensorflow`, `scvi`, etc.

La sortida inclou la instància recomanada, la valoració de l'actual (adequada / sobredimensionada / insuficient), alertes de RAM i disc, i les comandes AWS per canviar d'instància si cal.

---

## Consum i costos

```r
ia_consum()          # tokens usats aquest mes (usuari actual)
ia_admin_consum()    # consum de tots els usuaris (només administradors)
ia_historial()       # darreres 20 consultes locals
ia_historial(n = 50) # darreres 50 consultes

# Costos estimats per logs locals (administradors)
ia_cost_log()
ia_cost_log(mes = "2026-05", usuari = "nom_usuari")

# Cost real via AWS Cost Explorer (requereix permís IAM ce:GetCostAndUsage)
ia_cost_aws()
ia_cost_aws(mes = "2026-05")

# Resum combinat: factura AWS + desglos per usuari
ia_cost_resum()
```

---

## Addin RStudio

Interfície gràfica Shiny integrada a RStudio. Accedeix via **Addins → IA IDISBA** o:

```r
ia_addin()
```

**Funcionalitats:**
- Pestanya **Consulta**: selecció de model i prompt especialitzat, mode conversa amb historial visual, botó per inserir la resposta a l'editor, recompte de tokens
- Pestanya **Costos**: factura AWS i desglos per usuari, selecció de mes

Si hi ha text seleccionat a l'editor quan s'obre l'addin, s'usa com a prompt inicial.

---

## Referència ràpida

```r
ia_ajuda()  # mostra totes les funcions disponibles
```

| Funció | Descripció |
|--------|-----------|
| `ia(prompt, ...)` | Consulta puntual |
| `ia_stream(prompt, ...)` | Resposta progressiva |
| `ia_chat(prompt, ...)` | Conversa (recorda context) |
| `ia_chat_nou()` | Esborra l'historial de la sessió |
| `ia_fitxer(path)` | Prepara un fitxer per adjuntar |
| `ia_carpeta(path, ...)` | Carrega fitxers d'una carpeta |
| `ia_agent(prompt, ...)` | Agent autònom amb eines |
| `ia_models()` | Models locals disponibles |
| `ia_models_server()` | Models disponibles al servidor |
| `ia_prompts()` | Prompts especialitzats |
| `ia_consum()` | Tokens usats aquest mes |
| `ia_admin_consum()` | Consum global (admin) |
| `ia_historial(n)` | Darreres consultes locals |
| `ia_configurar(clau)` | Desa la clau API |
| `ia_addin()` | Interfície gràfica RStudio |
| `recomanar_instancia(tasca, ...)` | Recomana instància EC2 |
| `get_cataleg_instancies(...)` | Catàleg d'instàncies EC2 |
| `ia_cost_log(...)` | Cost estimat per logs |
| `ia_cost_aws(mes)` | Cost real AWS |
| `ia_cost_resum(mes)` | Resum combinat de costos |

---

## Dependències

```
httr2, jsonlite, base64enc, tools,
miniUI, shiny, rstudioapi,
paws.storage, paws.machine.learning
```

Per `ia_cost_aws()` i `ia_cost_resum()` es necessita addicionalment `paws.cost.management`.

---

## Llicència

MIT — Institut IDISBA Bioinformàtica · <bioinformatica@idisba.es>
