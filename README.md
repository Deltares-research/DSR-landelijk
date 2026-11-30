# RWS Digitale Watersysteemrapportages

## Doel

Dit project beoogt om actuele en relevante informatie over alle Rijkswateren toegankelijk te maken in de vorm van visualisaties voor toestanden en trends. 

## Inleiding




## Methodiek

### Algemene methodiek

De digitale systeemrapportages worden opgebouwd uit gegevens uit verschillende bronnen. Per bron wordt een workflow ontwikkeld om relevante informatie op een toegankelijke manier in het rapport op te nemen. We houden de volgende criteria aan voor de methodiek

- Transparant
- Reproduceerbaar
_ Schaalbaar
- ...

De overall workflow is

- Data downloaden
- Figuren maken
- Maak mappenstructuur voor Quarto files
- Maak index.qmd files
- Maak hoofdstukken qmd files
- render alle qmd files naar html
- publiceer html rapportages

Teksten voor hoofdstukken, paragrafen en figuurteksten worden uit een centrale bibliotheek gehaald.

Beschrijvende (duidende) teksten voor bij de figuren worden op dit moment nog niet gemaakt.

Mappenstructuur van de rapportages:

```text
_quarto.yml

index.qmd

markermeer/  
    ├── index.qmd  
    ├── waterkwaliteit.qmd  
    └── vogels.qmd  
  
Haringvliet/  
    ├── index.qmd  
    ├── waterkwaliteit.qmd  
    ├── vogels.qmd  
    └── other_chapters.qmd  
  
Other water systems/  
    ├── index.qmd  
    ├── waterkwaliteit.qmd  
    ├── vogels.qmd  
    └── other_chapters.qmd  
```


### Beoogde gebieden

Alle Rijkswateren.

### Beoogde waarnemingssoorten

- Concentraties van opgeloste, en aan deeltjes gebonden stoffen die van belang zijn voor KRW of die op een andere manier voor het beheer van belang zijn. 
- Voor wateren waar peilbeheer belangrijk is: Waterstanden
- Meteogegevens
- Vogels
_ Macro-evertebraten
- Fytoplankton
- Over meer wordt nog nagedacht

## First Viable Product

In 2026 wordt een eerste werkende versie gemaakt met nog een beperkt aantal gebieden en waarnemingssoorten.

Welke Rijkswateren? 
: - Bergsche Maas
: - Markermeer
: - Haringvliet

Waarnemingssoorten waterkwaliteit
: Voor de FVP worden de volgende tien parameters uit WADAR gebruikt  
  - 'T' (Temperatuur)
  - 'Cl' (Chloride)
  - 'Ntot' (Totaal stikstof)
  - 'GELDHD' (Geleidendheid)
  - 'Ptot'  (Totaal fosfor)
  - 'As'  (Arsenicum)
  - 'Cu' (Koper)
  - 'imdcpd' (imidacloprid)
  - 'PCB101' (2,2',4,5,5'-pentachloorbifenyl)
  - 'Flu' (fluorantheen)

## Rapportages

## Opbouwen qmd files



## Renderen qmd files


De rapportages worden opgebouwd via Github actions, and 


