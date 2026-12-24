# A link that opens a ticket's admission QR (EVT-TICKET-PASS-LINK-001)

Source: product owner request on 2026-12-24. Two courtesy tickets for the
Jueves de Jam session of that day (event 243) were issued for a guest without
an account. The courtesy card showed two 36-character codes and nothing else,
so the guest received codes to read out at the door. The owner's correction:
"Deberían mostrar QR y links a la entrada". The QR images for that guest were
made by hand that day; this requirement gives the organizer both in the product.

## Guarantees

1. After a courtesy issue, the card shows for each ticket its admission QR,
   its code, a link to the ticket and a button that copies the link. With more
   than one ticket, one button copies all the links, one per line. A copy that
   the browser refuses is reported, so the organizer selects the link by hand.
2. The link is `/eventos/{eventId}/entradas#entrada={code}`: the event's
   existing ticket page with the code in the fragment, which a browser does
   not send to the server, to the analytics client (it removes fragments) or
   in the Referer header. Without that fragment the address shows the ticket
   storefront as before.
3. The page at that link draws the QR in the browser from the fragment, with
   the same encoding as the order page and "Mis entradas" (the bare code), so
   the door scanner reads it. It needs no account.
4. The page shows the event's public title, date in the event's time zone and
   venue when the public ticket storefront can be read, and the QR without
   them when it cannot.
5. A link whose fragment is missing or is not a ticket code shows a message
   and no QR, and asks the server for nothing.
6. The page is kept out of search by its robots meta, and it adds no route:
   the ticket page's entry decides between the storefront and the ticket.

## Not covered

- The page does not ask the server about the code. It cannot say that a ticket
  is valid, used, cancelled or for another event, nor show the holder's name;
  the door scan decides admission. A public lookup by code would need a server
  route with its own abuse limits.
- The link is a bearer credential, as the code already was: whoever has it can
  be admitted once. The card and the page say so.
- The card shows links only right after issuing. Reloading the event page
  loses them; the order list still shows the codes.
- The confirmation email sent when a guest email is given is unchanged and
  still carries codes, not links.
- The mobile app does not issue courtesies.
