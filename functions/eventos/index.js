// /eventos has no page of its own: event pages live at /eventos/{id}. Send the
// bare address to the public agenda, as /conciertos does.
export function onRequestGet(context) {
  return Response.redirect(new URL('/social/eventos', context.request.url).toString(), 301);
}
