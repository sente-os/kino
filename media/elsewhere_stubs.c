// The Media Kit is Haiku's. Elsewhere the program links, so that it builds and
// its tests run, and a call says so.

#include <caml/fail.h>
#include <caml/mlvalues.h>

#define NOT_HERE(name) \
  value name(value unused) { caml_failwith(#name ": only on Haiku"); }

NOT_HERE(kino_player_create)
NOT_HERE(kino_player_open)
NOT_HERE(kino_player_stop)
NOT_HERE(kino_player_pause)
NOT_HERE(kino_player_seek)
NOT_HERE(kino_player_volume)
NOT_HERE(kino_player_state)
NOT_HERE(kino_player_take)
NOT_HERE(kino_player_tracks)
NOT_HERE(kino_language_name)

value kino_player_choose(value handle, value video, value number) {
  (void)handle;
  (void)video;
  (void)number;
  caml_failwith("kino_player_choose: only on Haiku");
}
