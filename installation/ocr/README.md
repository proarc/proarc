# PERO OCR a Tužka OCR

ProArc podporuje dva poskytovatele OCR: `pero` a `tuzka`. Tužka používá pouze
nativní HTTP API `/api/v1/`; legacy endpointy nejsou využité.

## Konfigurace Tužky

Do `proarc.cfg` přidejte adresu své instance Tužky a případně její API klíč:

```properties
import.ocr_generator.processor=tuzka
processor.tuzka.type=tuzka
processor.tuzka.url=http://localhost:8000
processor.tuzka.key=
processor.tuzka.domain=default
processor.tuzka.timeout=600000
processor.tuzka.httpTimeout=30000
processor.tuzka.pollInterval=2000
```

`url` je základní adresa služby, případně včetně `/api/v1`. Časy jsou
v milisekundách a musí být kladné. `timeout` omezuje celé zpracování jedné
stránky včetně uploadu a stažení. `httpTimeout` omezuje připojení a čekání na
data. Klíč se odesílá jako `X-API-Key`; prázdný klíč hlavičku neposílá.

Pro souběžné používání PERO ponechte jeho konfiguraci samostatně:

```properties
processor.pero.type=pero
processor.pero.url=https://pero-ocr.fit.vutbr.cz/api/
processor.pero.key=VÁŠ_KLÍČ
```

Bez položky `type` zůstává poskytovatelem PERO. Dosavadní pojmenování
procesoru tak zůstává funkční. U vlastního názvu procesoru nastavte např.
`import.ocr_generator.processor=mojeTuzka` a `processor.mojeTuzka.type=tuzka`.
Při explicitním výběru jiného poskytovatele se čte `processor.pero.*`,
respektive `processor.tuzka.*`.

Samotné zapnutí generování v importním profilu se nemění: výběr poskytovatele
nenahrazuje nastavení požadovaných datastreamů nebo importního handleru.
Výsledky používají `import.text_ocr.file.suffix` a `import.alto.file.suffix`
(výchozí `.ocr.txt` a `.ocr.xml`).

## REST API a klient

Následující operace přijímají volitelné formulářové parametry `ocrProvider`
(`pero` nebo `tuzka`) a `tuzkaOcrDomain`:

- `POST /rest/v2/import/batch`
- `POST /rest/v2/import/batches`
- `POST /rest/v2/import/generate`
- `POST /rest/v2/import/generateAlto`
- `POST /rest/v2/object/generateAlto`

Stejné parametry podporuje i REST v1. Operace `generateAlto` navíc přijímají
`peroOcrEngine`; běžný import jej podporuje nadále. Číselný engine PERO a
řetězcová doména Tužky jsou oddělené parametry. `tuzkaOcrDomain` vyžaduje
efektivního poskytovatele `tuzka`.

Pokud `ocrProvider` chybí, použije se poskytovatel nastavený v konfiguraci
příslušného importního profilu; dodatečné generování používá výchozí
konfiguraci aplikace. Nová dávka ukládá efektivního poskytovatele a doménu do
`BatchParams`, takže pozdější změna výchozího poskytovatele/domény neovlivní
čekající dávku. Staré dávky bez `ocrProvider` nadále používají PERO.
Přístupová adresa a klíč se nadále čtou z konfigurace při spuštění dávky.
Dodatečné OCR Tužkou má profil `externalProfile.tuzka`.

`GET /rest/v2/valuemap/tuzka` načítá domény z nové služby přes
`GET /api/v1/models`, včetně vlastních domén. Vrací obvyklou obálku ProArc
s mapou `tuzkaOcr.domains`; jednotlivé hodnoty obsahují řetězce `id` a `label`.
`GET /rest/v2/valuemap/pero` nadále vrací číselné enginy PERO.

`GET /rest/v2/valuemap/ocr` vrací mapu `ocr.defaults` s nastaveným
`ocrProvider` a případně `tuzkaOcrDomain`. Všechny tři OCR valuemap operace
přijímají volitelný query parametr `profile` s ID importního profilu.
Klient proto zobrazí modely/domény nastavené služby i při volbě podle
konfigurace serveru. Tento popis konfigurace neobsahuje klíče ani URL služby.

Klient `proarc-client` nabízí výběr služby při importu a v dialogu generování
OCR existujícího objektu. Při výběru Tužky načte tuto mapu a odesílá například
`ocrProvider=tuzka&tuzkaOcrDomain=handwritten`. Volba podle konfigurace serveru
ponechá poskytovatele i model/doménu na backendu. Uživatelský postup popisuje
`docs/ocr.md` v projektu `proarc-client`.

## Zpracování a chyby

Každý obrázek se odešle jednou na `POST /api/v1/process` v poli `image`,
s parametry `fmt=multi`, `alto_profile=ndk` a vybranou doménou. ProArc sleduje
`/api/v1/status/{job_id}` a po dokončení stáhne ALTO i text z
`/api/v1/result/{job_id}?which=alto`, respektive `?which=txt`.

Oba soubory se nejprve stáhnou do dočasných souborů. Před jejich použitím se
ověří XML proti podporovaným schématům ALTO. Chybný nebo neúplný výsledek
nesmí být považovaný za úspěšné OCR; prázdný prostý text je přípustný pro
prázdnou stránku. Při importu existujícího objektu se zachovává také obvyklá
validace ALTO podle konfigurace ProArcu.

Odpověď `503` se opakuje v rámci celkového časového limitu s ohledem na
`Retry-After`, odpověď výsledku `202` vede k dalšímu čekání. Ostatní HTTP
chyby, stav `failed`, neznámý stav a neplatné odpovědi ukončí zpracování
chybou. Po nejednoznačné síťové chybě se upload automaticky neopakuje.
Identifikátor úlohy a chyba jsou součástí diagnostiky dávky.

Integrace pracuje s jednotlivými obrázky stránek. PDF a doplňkové funkce
Tužky (např. detekce článků) nejsou součástí této integrace.

Oficiální kontrakt služby: <https://github.com/moravianlibrary/TuzkaOCR/blob/main/docs/api.md>.
