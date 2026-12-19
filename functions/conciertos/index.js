export function onRequestGet(context) {
  return Response.redirect(new URL('/social/eventos', context.request.url).toString(), 301);
}
