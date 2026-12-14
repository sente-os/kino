#include <Language.h>
#include <String.h>

#include <memory>
#include <string>

#include "film.h"

extern "C" {
#include <caml/alloc.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>
#include <caml/signals.h>
}

namespace {

struct Player {
  std::shared_ptr<Screen> screen;
  std::shared_ptr<Film> film;
};

Player* of(value handle) { return reinterpret_cast<Player*>(Nativeint_val(handle)); }

std::string text_of(value text) { return std::string(String_val(text), caml_string_length(text)); }

// The film there was, stopped and done with, so that two never play at once.
void finish(Player* player) {
  std::shared_ptr<Film> film = std::move(player->film);
  if (film == nullptr) return;
  caml_enter_blocking_section();
  film->Finish();
  caml_leave_blocking_section();
}

}  // namespace

extern "C" {

value kino_player_create(value fd) {
  return caml_copy_nativeint(
      reinterpret_cast<intnat>(new Player{std::make_shared<Screen>(Int_val(fd)), nullptr}));
}

value kino_player_open(value handle, value path) {
  Player* player = of(handle);
  std::string film = text_of(path);
  finish(player);
  player->film = std::make_shared<Film>(player->screen, film);
  player->film->Start();
  return Val_unit;
}

value kino_player_stop(value handle) {
  finish(of(handle));
  return Val_unit;
}

value kino_player_pause(value handle, value paused) {
  Player* player = of(handle);
  if (player->film != nullptr) player->film->Pause(Bool_val(paused));
  return Val_unit;
}

value kino_player_seek(value handle, value us) {
  Player* player = of(handle);
  if (player->film != nullptr) player->film->Seek(Long_val(us));
  return Val_unit;
}

value kino_player_volume(value handle, value volume) {
  of(handle)->screen->volume = Double_val(volume);
  return Val_unit;
}

// The state, why it failed, whether it is paused, where it is and how long it
// is, in microseconds.
value kino_player_state(value handle) {
  CAMLparam1(handle);
  CAMLlocal2(found, said);
  Player* player = of(handle);
  std::string why;
  State state = kIdle;
  bool paused = false;
  bigtime_t position = 0, duration = 0;
  if (player->film != nullptr) {
    state = player->film->Now(&why);
    paused = player->film->Paused();
    position = player->film->Position();
    duration = player->film->Duration();
  }
  said = caml_alloc_initialized_string(why.size(), why.data());
  found = caml_alloc_small(5, 0);
  Field(found, 0) = Val_int(state);
  Field(found, 1) = said;
  Field(found, 2) = Val_bool(paused);
  Field(found, 3) = Val_long(position);
  Field(found, 4) = Val_long(duration);
  CAMLreturn(found);
}

// The tracks, each its number, whether it is a picture's, and its language
// and title, empty where it has none; then the numbers of those played, -1
// for none.
value kino_player_tracks(value handle) {
  CAMLparam1(handle);
  CAMLlocal4(found, list, track, text);
  Player* player = of(handle);
  std::vector<TrackInfo> tracks;
  int32 video = -1, audio = -1;
  if (player->film != nullptr) tracks = player->film->Tracks(&video, &audio);
  list = caml_alloc(tracks.size(), 0);
  for (size_t i = 0; i < tracks.size(); i++) {
    track = caml_alloc(4, 0);
    Store_field(track, 0, Val_int(tracks[i].number));
    Store_field(track, 1, Val_bool(tracks[i].video));
    text = caml_copy_string(tracks[i].language.c_str());
    Store_field(track, 2, text);
    text = caml_copy_string(tracks[i].title.c_str());
    Store_field(track, 3, text);
    Store_field(list, i, track);
  }
  found = caml_alloc_tuple(3);
  Store_field(found, 0, list);
  Store_field(found, 1, Val_int(video));
  Store_field(found, 2, Val_int(audio));
  CAMLreturn(found);
}

value kino_player_choose(value handle, value video, value number) {
  Player* player = of(handle);
  if (player->film != nullptr) player->film->Choose(Bool_val(video), Int_val(number));
  return Val_unit;
}

// The language's name, in the person's own, as the Locale Kit gives it; empty
// where it knows none.
value kino_language_name(value code) {
  CAMLparam1(code);
  std::string asked = text_of(code);
  BLanguage language;
  BString name;
  if (language.SetTo(asked.c_str()) != B_OK || language.GetName(name) != B_OK ||
      name == asked.c_str())
    name = "";
  CAMLreturn(caml_copy_string(name.String()));
}

value kino_player_take(value handle) {
  CAMLparam1(handle);
  CAMLlocal3(pixels, picture, some);
  Player* player = of(handle);
  Picture taken;
  if (player->film == nullptr || !player->film->Take(&taken)) CAMLreturn(Val_none);
  pixels = caml_alloc_initialized_string(taken.pixels.size(), taken.pixels.data());
  picture = caml_alloc_small(3, 0);
  Field(picture, 0) = Val_int(taken.width);
  Field(picture, 1) = Val_int(taken.height);
  Field(picture, 2) = pixels;
  some = caml_alloc_some(picture);
  CAMLreturn(some);
}

}  // extern "C"
