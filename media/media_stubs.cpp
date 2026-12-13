#include <memory>
#include <string>

#include "film.h"

extern "C" {
#include <caml/alloc.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>
}

namespace {

struct Player {
  std::shared_ptr<Screen> screen;
  std::shared_ptr<Film> film;
};

Player* of(value handle) { return reinterpret_cast<Player*>(Nativeint_val(handle)); }

std::string text_of(value text) { return std::string(String_val(text), caml_string_length(text)); }

}  // namespace

extern "C" {

value kino_player_create(value fd) {
  return caml_copy_nativeint(
      reinterpret_cast<intnat>(new Player{std::make_shared<Screen>(Int_val(fd)), nullptr}));
}

value kino_player_open(value handle, value path) {
  Player* player = of(handle);
  if (player->film != nullptr) player->film->Stop();
  player->film = std::make_shared<Film>(player->screen, text_of(path));
  player->film->Start();
  return Val_unit;
}

value kino_player_stop(value handle) {
  Player* player = of(handle);
  if (player->film != nullptr) player->film->Stop();
  player->film = nullptr;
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
