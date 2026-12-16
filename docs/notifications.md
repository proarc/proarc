# Notifikace

API `/rest/v2/notification` vrací pole `group`:

- `komentarWf`: komentáře workflow, s `jobId` a `conversationId`.
- `obecnyChat`: obecný chat bez vazby na záměr, s ID zprávy v `conversationId`.
- `system`: systémová upozornění bez vazby na workflow.

Volitelný query parametr `group` filtruje notifikace podle jedné z těchto skupin,
například `GET /rest/v2/notification?group=system`. Bez parametru se vrací všechny
skupiny. Filtr lze kombinovat s `state=UNREAD` nebo `state=READ`; vždy se vrací
jen notifikace přihlášeného uživatele. Neznámá skupina je neplatný požadavek.

`PUT /rest/v2/notification/readAll` označí všechny nepřečtené notifikace
přihlášeného uživatele jako přečtené. Volitelný query parametr `group` omezí
operaci na jednu skupinu, například `PUT /rest/v2/notification/readAll?group=system`.
Odpověď v `response.data[0]` obsahuje počet změněných notifikací. Již přečtené
notifikace ani notifikace jiných uživatelů se nemění.

Tlačítko „Přečteno vše“ na klientovi použije právě vybranou skupinu; ve filtru
„Vše“ označí notifikace ze všech skupin.

## Uživatelské nastavení příjmu

Na stránce notifikací lze v části „Nastavení notifikací“ nezávisle zapnout nebo
vypnout upozornění na komentáře workflow (`komentarWf`) a obecný chat (`obecnyChat`).
Obě volby jsou ve výchozím stavu zapnuté. Systémová upozornění jsou vždy zapnutá.
Vypnutí se týká nových notifikací; existující notifikace ani zprávy se nemažou.
Pravidla pro příjemce zůstávají stejná (u workflow předchozí autoři konverzace,
u obecného chatu ostatní uživatelé), navíc se uplatní jejich uložené volby.

- `GET /rest/v2/notification/preferences` vrací jednu položku v `response.data`
  s poli `komentarWf`, `obecnyChat` a `system` (vždy `true`).
- `PUT /rest/v2/notification/preferences` přijímá formulářové booleany
  `komentarWf` a `obecnyChat`, oba povinné. Příjemce určuje přihlášená session.
  Pole `system` není editovatelné.

Migrace na verzi 27 přidává tabulku `PROARC_NOTIFICATION_PREFERENCE`. Chybějící
záznam znamená obě volby zapnuté. Nastavení se ukládá odděleně od ostatních
uživatelských voleb a platí i po odhlášení nebo přihlášení na jiném zařízení.

Migrace databáze na verzi 26 přiřadí existujícím notifikacím `komentarWf`
a povolí `JOB_ID = NULL` v tabulce `PROARC_WF_CONVERSATION` pro obecný chat.
`conversationId` v notifikaci odkazuje na konkrétní zprávu.

Obecný chat je dostupný přihlášeným uživatelům přes `GET/POST /rest/v2/chat`.
GET bez kurzoru vrátí nejnovějších 10 zpráv. Zprávy v každé stránce jsou řazeny
od nejstarší po nejnovější. `limit` lze změnit v rozsahu 1–500.

- Při posunu na začátek konverzace se starší zprávy načtou pomocí
  `GET /rest/v2/chat?beforeId=<nejmenší načtené ID>&limit=10` a přidají před dosavadní zprávy.
- Nové zprávy se načítají přes `GET /rest/v2/chat?afterId=<největší načtené ID>&limit=10`.
  Plná stránka může znamenat další nové zprávy; klient pokračuje s posledním ID.
- Oba kurzory jsou výlučné, nezáporné celočíselné hodnoty a nelze je kombinovat.
  Prázdná stránka znamená, že v daném směru nejsou další zprávy.

Nová zpráva upozorní všechny ostatní uživatele.

## Autoři konverzací napříč organizacemi

`GET /rest/v2/user/directory` vrací všem přihlášeným uživatelům seznam všech
uživatelů bez omezení na organizaci. Každá položka obsahuje pouze `userId`,
`name` (uživatelské jméno), `forename`, `surname` a `organization` v obálce `response.data`.
Používá se pro zobrazení autorů v obecném chatu i v konverzaci u záměru.
Pokud jméno chybí, klient může zobrazit uživatelské jméno nebo ID autora.
Organizace se v obou chatech zobrazuje v závorce za jménem autora; prázdná
nebo nevyplněná organizace se nezobrazuje.

Stávající `GET /rest/v2/user` zůstává beze změny: běžný uživatel dostává
seznam uživatelů své organizace a administrátor může získat všechny profily.
Adresář nezpřístupňuje e-maily, oprávnění ani další údaje správy uživatelů.

## Zaplnění disků

Do `proarc.properties` lze nastavit:

```properties
notification.disk.thresholdPercent=95
```

Povolený rozsah je více než 0 až 100 včetně; podporuje desetinné hodnoty.
Notifikace vzniká při **překročení** limitu obsazenosti disku.
Výchozími příjemci jsou všichni uživatelé bez ohledu na oprávnění.

Kontrola běží po startu aplikace a pak každou minutu. Používá poslední měření
z `statistics.serverUsage.actualFile` (výchozí `server-usage-actual.json`
v `PROARC_HOME`). Měření zajišťují skripty popsané v
[`_scripts/server-usage/README.md`](../_scripts/server-usage/README.md).
Bez měření nebo pro disky s chybou upozornění nevzniká.

Pro disk a příjemce se stejným limitem vznikne nejvýše jedna notifikace za den
měření. Přečtení notifikace ani restart aplikace ji znovu nevytvoří. Pokud
nové měření další den stále překračuje limit, přijde nové upozornění.
