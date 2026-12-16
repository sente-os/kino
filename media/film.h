// A film played from a file: pictures and sound decoded by the Media Kit, each
// on a thread of its own, the pictures shown in time with the sound, as
// Telly's broadcasts are; and paused, and sought, as a broadcast is not.

#pragma once

#include <Entry.h>
#include <MediaFile.h>
#include <MediaTrack.h>
#include <Message.h>
#include <OS.h>
#include <SoundPlayer.h>
#include <string.h>
#include <unistd.h>

#include <algorithm>
#include <atomic>
#include <condition_variable>
#include <memory>
#include <mutex>
#include <string>
#include <thread>
#include <vector>

struct Picture {
  int32 width = 0, height = 0;
  std::vector<char> pixels;  // B_RGB32, rows without gaps
};

enum State { kIdle, kOpening, kPlaying, kEnded, kFailed };

// A track of the file's pictures or sound, by its number in the file.
struct TrackInfo {
  int32 number = -1;
  bool video = false;
  std::string language, title;  // as the file says, or empty
};

// What every film of a program shares.
struct Screen {
  explicit Screen(int fd) : fd(fd) {}

  const int fd;  // a byte is written to it when something happens
  std::atomic<float> volume{1};

  void Wake() const {
    char byte = 0;
    if (write(fd, &byte, 1) < 0) {
      // A full pipe already wakes whoever waits.
    }
  }
};

class Film : public std::enable_shared_from_this<Film> {
 public:
  Film(std::shared_ptr<Screen> screen, std::string path)
      : screen_(std::move(screen)), path_(std::move(path)) {}

  // Its threads keep it until they are done.
  void Start() {
    {
      std::lock_guard<std::mutex> guard(lock_);
      started_ = true;
    }
    std::thread([self = shared_from_this()] { self->Run(); }).detach();
  }

  // Stops it, and waits until its sound has stopped too: a sound player still
  // running as the program ends outlives the Media Kit it runs on, and
  // crashes the program.
  void Finish() {
    std::unique_lock<std::mutex> held(lock_);
    stopped_ = true;
    changed_.notify_all();
    changed_.wait(held, [&] { return done_ || !started_; });
  }

  void Pause(bool paused) {
    {
      std::lock_guard<std::mutex> guard(lock_);
      if (paused == paused_) return;
      paused_ = paused;
      if (!sounds_ && begun_) {
        // Without sound the clock is the system's, held still while paused.
        if (paused)
          base_ += system_time() - based_;
        else
          based_ = system_time();
      }
      changed_.notify_all();
    }
    screen_->Wake();
  }

  // From [to] on, in microseconds from the start.
  void Seek(bigtime_t to) {
    {
      std::lock_guard<std::mutex> guard(lock_);
      seek_to_ = std::max((bigtime_t)0, duration_ > 0 ? std::min(to, duration_) : to);
      generation_++;
      changed_.notify_all();
    }
    screen_->Wake();
  }

  State Now(std::string* why) {
    std::lock_guard<std::mutex> guard(lock_);
    *why = why_;
    return state_;
  }

  bool Paused() {
    std::lock_guard<std::mutex> guard(lock_);
    return paused_;
  }

  bigtime_t Duration() {
    std::lock_guard<std::mutex> guard(lock_);
    return duration_;
  }

  // Its tracks, known once it plays, and those played.
  std::vector<TrackInfo> Tracks(int32* video, int32* audio) {
    std::lock_guard<std::mutex> guard(lock_);
    *video = want_video_;
    *audio = want_audio_;
    return tracks_;
  }

  // Plays the track of this number in place of the one of its kind, from
  // where the film is, as a seek there does.
  void Choose(bool video, int32 number) {
    {
      std::lock_guard<std::mutex> guard(lock_);
      int32& wanted = video ? want_video_ : want_audio_;
      if (wanted == number) return;
      bool known = false;
      for (const TrackInfo& track : tracks_)
        known = known || (track.number == number && track.video == video);
      if (!known) return;
      wanted = number;
      if (begun_ && playing_ == generation_) seek_to_ = std::max((bigtime_t)0, Clock());
      generation_++;
      changed_.notify_all();
    }
    screen_->Wake();
  }

  // Where the film is, in microseconds from its start.
  bigtime_t Position() {
    std::lock_guard<std::mutex> guard(lock_);
    // Until it plays from where it was sent, it is there.
    if (!begun_ || playing_ != generation_) return seek_to_;
    return std::max((bigtime_t)0, Clock());
  }

  // The picture to show, once.
  bool Take(Picture* picture) {
    std::lock_guard<std::mutex> guard(lock_);
    if (!fresh_) return false;
    fresh_ = false;
    std::swap(*picture, shown_);
    return true;
  }

 private:
  static constexpr bigtime_t kLate = 80000;
  static constexpr bigtime_t kAstray = 8000000;  // a clock that jumped
  static constexpr int kRing = 3;                // in seconds
  static constexpr float kLead = 0.2;            // before sound begins
  static constexpr int kTolerated = 100;         // bad frames on end

  void Say(State state, const std::string& why = {}) {
    {
      std::lock_guard<std::mutex> guard(lock_);
      if (stopped_) return;
      state_ = state;
      why_ = why;
    }
    screen_->Wake();
  }

  // Under the lock: what the film's own clock says it is now.
  bigtime_t Clock() const {
    if (!sounds_) return paused_ ? base_ : base_ + system_time() - based_;
    return running_ ? base_ + (system_time() - based_) : base_;
  }

  bigtime_t Since() {
    std::lock_guard<std::mutex> guard(lock_);
    return from_;
  }

  // Under the lock: whether the work of [generation] is to end.
  bool Gone(int generation) const { return stopped_ || generation != generation_; }

  // The file's track of this number, decoded as [type] is played, or nullptr.
  // Not released, as it is the file's one of that number, maybe in use.
  static BMediaTrack* Open(BMediaFile& file, int32 number, media_format* format,
                           media_type type) {
    if (number < 0) return nullptr;
    BMediaTrack* track = file.TrackAt(number);
    if (track == nullptr || track->InitCheck() != B_OK) return nullptr;
    format->Clear();
    format->type = type;
    if (type == B_MEDIA_RAW_VIDEO) {
      format->u.raw_video = media_raw_video_format::wildcard;
      format->u.raw_video.display.format = B_RGB32;
    } else {
      format->u.raw_audio = media_raw_audio_format::wildcard;
      format->u.raw_audio.format = media_raw_audio_format::B_AUDIO_FLOAT;
    }
    if (track->DecodedFormat(format) == B_OK && format->type == type) return track;
    return nullptr;
  }

  // The tracks of pictures and sound that can be played, in the file's order.
  // A video track of one frame is a cover's picture, as Matroska attaches
  // one, and no film.
  static std::vector<TrackInfo> List(BMediaFile& file) {
    std::vector<TrackInfo> found;
    for (int32 i = 0; i < file.CountTracks(); i++) {
      BMediaTrack* track = file.TrackAt(i);
      if (track == nullptr || track->InitCheck() != B_OK) continue;
      media_format encoded, decoded;
      encoded.Clear();
      if (track->EncodedFormat(&encoded) != B_OK) continue;
      TrackInfo info;
      info.number = i;
      info.video = encoded.IsVideo();
      if (info.video && track->CountFrames() <= 1) continue;
      if (!info.video && !encoded.IsAudio()) continue;
      if (Open(file, i, &decoded, info.video ? B_MEDIA_RAW_VIDEO : B_MEDIA_RAW_AUDIO) == nullptr)
        continue;
      BMessage about;
      const char* text = nullptr;
      if (track->GetMetaData(&about) == B_OK) {
        if (about.FindString("language", &text) == B_OK) info.language = text;
        if (about.FindString("title", &text) == B_OK) info.title = text;
      }
      found.push_back(info);
    }
    return found;
  }

  static int32 First(const std::vector<TrackInfo>& tracks, bool video) {
    for (const TrackInfo& track : tracks)
      if (track.video == video) return track.number;
    return -1;
  }

  void Run() {
    Play();
    std::lock_guard<std::mutex> guard(lock_);
    done_ = true;
    changed_.notify_all();
  }

  void Play() {
    Say(kOpening);
    entry_ref ref;
    if (get_ref_for_path(path_.c_str(), &ref) != B_OK) {
      Say(kFailed, "The file cannot be found.");
      return;
    }
    BMediaFile file(&ref);
    std::vector<TrackInfo> tracks;
    if (file.InitCheck() == B_OK) tracks = List(file);
    int32 video_number = First(tracks, true), audio_number = First(tracks, false);
    media_format pictures, sounds;
    BMediaTrack* video = Open(file, video_number, &pictures, B_MEDIA_RAW_VIDEO);
    BMediaTrack* audio = Open(file, audio_number, &sounds, B_MEDIA_RAW_AUDIO);
    if (video == nullptr && audio == nullptr) {
      Say(kFailed, "This computer cannot play it.");
      return;
    }
    {
      std::lock_guard<std::mutex> guard(lock_);
      duration_ = std::max(video != nullptr ? video->Duration() : 0,
                           audio != nullptr ? audio->Duration() : 0);
      tracks_ = tracks;
      want_video_ = video_number;
      want_audio_ = audio_number;
    }
    bool heard = audio != nullptr && Listen(sounds.u.raw_audio);
    {
      std::lock_guard<std::mutex> guard(lock_);
      sounds_ = heard;
    }
    for (;;) {
      int generation;
      {
        std::lock_guard<std::mutex> guard(lock_);
        if (stopped_) break;
        generation = generation_;
      }
      {
        std::lock_guard<std::mutex> guard(lock_);
        playing_ = generation;
      }
      Say(kPlaying);
      std::thread listening;
      if (heard) listening = std::thread([&] { Hear(audio, sounds.u.raw_audio, generation); });
      if (video != nullptr) See(video, pictures.u.raw_video, generation);
      if (listening.joinable()) listening.join();
      std::unique_lock<std::mutex> held(lock_);
      if (stopped_) break;
      if (generation == generation_) {
        // It came to its end: it waits there for a seek, or to be stopped.
        held.unlock();
        Say(kEnded);
        held.lock();
        changed_.wait(held, [&] { return stopped_ || generation != generation_; });
        if (stopped_) break;
      }
      // Sought, or another track chosen: everything from the new place on.
      bigtime_t to = seek_to_;
      int32 want_video = want_video_, want_audio = want_audio_;
      ring_start_ = ring_count_ = 0;
      upto_ = 0;
      waiting_ = true;
      heard_all_ = begun_ = running_ = fresh_ = first_ = false;
      base_ = to;
      from_ = to;
      held.unlock();
      if (want_video != video_number) {
        video_number = want_video;
        video = Open(file, video_number, &pictures, B_MEDIA_RAW_VIDEO);
      }
      if (want_audio != audio_number) {
        // The sound of another track may be at another rate, played by a
        // player of its own.
        if (player_ != nullptr) player_->Stop();
        player_.reset();
        audio_number = want_audio;
        audio = Open(file, audio_number, &sounds, B_MEDIA_RAW_AUDIO);
        heard = audio != nullptr && Listen(sounds.u.raw_audio);
        std::lock_guard<std::mutex> guard(lock_);
        sounds_ = heard;
      }
      bigtime_t found = to;
      if (video != nullptr) video->SeekToTime(&found, B_MEDIA_SEEK_CLOSEST_BACKWARD);
      bigtime_t sound_at = found;
      if (audio != nullptr) audio->SeekToTime(&sound_at, B_MEDIA_SEEK_CLOSEST_BACKWARD);
    }
    if (player_ != nullptr) player_->Stop();
    player_.reset();
  }

  // The pictures.
  void See(BMediaTrack* track, const media_raw_video_format& format, int generation) {
    size_t width = format.display.line_width, height = format.display.line_count;
    size_t row = std::max((size_t)format.display.bytes_per_row, width * 4);
    std::vector<char> frame(row * height + row);
    bigtime_t period = format.field_rate > 0 ? 1000000 / format.field_rate : 40000;
    bigtime_t last = -period, skew = 0;
    int bad = 0, dropped = 0;
    for (;;) {
      int64 count = 0;
      media_header header = {};
      status_t status = track->ReadFrames(frame.data(), &count, &header);
      {
        std::lock_guard<std::mutex> guard(lock_);
        if (Gone(generation)) return;
      }
      if (status == B_LAST_BUFFER_ERROR) return;
      if (status != B_OK) {
        if (++bad > kTolerated) return;
        snooze(5000);
        continue;
      }
      bad = 0;
      bigtime_t when = header.start_time >= 0 ? header.start_time : last + period;
      last = when;
      // Decoded from the keyframe before where it was sent, and not shown.
      if (when + period <= Since()) continue;
      bigtime_t late = Wait(when, &skew, generation);
      {
        std::lock_guard<std::mutex> guard(lock_);
        if (Gone(generation)) return;
      }
      // Of those that are late, one in a while, so that something moves.
      if (late > kLate && ++dropped % 8 != 0) continue;
      const media_video_header& now = header.u.raw_video;
      if (now.display_line_width > 0 && now.display_line_count > 0 &&
          now.bytes_per_row >= now.display_line_width * 4 &&
          (size_t)now.bytes_per_row * now.display_line_count <= frame.size()) {
        width = now.display_line_width;
        height = now.display_line_count;
        row = now.bytes_per_row;
      }
      Show(frame, width, height, row, generation);
    }
  }

  // Until it is time for the picture of [when], or how late it is.
  bigtime_t Wait(bigtime_t when, bigtime_t* skew, int generation) {
    std::unique_lock<std::mutex> held(lock_);
    for (;;) {
      if (Gone(generation)) return 0;
      // The first picture after a start or a seek is shown at once, paused or
      // not, so that what is there can be seen.
      if (!first_) return 0;
      if (!sounds_ && !begun_) {
        begun_ = true;
        base_ = when;
        based_ = system_time();
      }
      if (sounds_ && !begun_) {
        changed_.wait_for(held, std::chrono::milliseconds(20));
        continue;
      }
      bigtime_t clock = Clock();
      bigtime_t ahead = when + *skew - clock;
      if (ahead > kAstray || ahead < -kAstray) {
        *skew = clock - when;
        ahead = 0;
      }
      if (ahead <= 1000) return -ahead;
      changed_.wait_for(held, std::chrono::microseconds(std::min(ahead, (bigtime_t)20000)));
    }
  }

  void Show(const std::vector<char>& frame, size_t width, size_t height, size_t row,
            int generation) {
    {
      std::lock_guard<std::mutex> guard(lock_);
      if (Gone(generation)) return;
      shown_.width = width;
      shown_.height = height;
      shown_.pixels.resize(width * height * 4);
      for (size_t y = 0; y < height; y++)
        memcpy(&shown_.pixels[y * width * 4], &frame[y * row], width * 4);
      fresh_ = true;
      first_ = true;
    }
    screen_->Wake();
  }

  // The sound.
  bool Listen(const media_raw_audio_format& wanted) {
    if (wanted.frame_rate <= 0 || wanted.channel_count == 0 || wanted.buffer_size == 0) return false;
    rate_ = (int)wanted.frame_rate;
    ring_.assign((size_t)rate_ * kRing * 2, 0);
    media_raw_audio_format format = media_raw_audio_format::wildcard;
    format.frame_rate = rate_;
    format.channel_count = 2;
    format.format = media_raw_audio_format::B_AUDIO_FLOAT;
    format.byte_order = B_MEDIA_HOST_ENDIAN;
    format.buffer_size = 2048 * 2 * sizeof(float);
    auto player = std::make_unique<BSoundPlayer>(&format, "Kino", &Film::Filled, nullptr, this);
    if (player->InitCheck() != B_OK || player->Start() != B_OK) return false;
    player->SetHasData(true);
    latency_ = player->Latency();
    player_ = std::move(player);
    return true;
  }

  void Hear(BMediaTrack* track, const media_raw_audio_format& format, int generation) {
    size_t channels = format.channel_count;
    std::vector<float> buffer(format.buffer_size / sizeof(float) + 4096 * channels);
    bigtime_t next = -1;
    int bad = 0;
    for (;;) {
      int64 frames = 0;
      media_header header = {};
      status_t status = track->ReadFrames(buffer.data(), &frames, &header);
      std::unique_lock<std::mutex> held(lock_);
      if (Gone(generation)) return;
      if (status == B_LAST_BUFFER_ERROR || (status != B_OK && ++bad > kTolerated)) {
        heard_all_ = true;
        return;
      }
      if (status != B_OK) {
        changed_.wait_for(held, std::chrono::milliseconds(5));
        continue;
      }
      bad = 0;
      if (header.start_time >= 0) next = header.start_time;
      if (next < 0) next = base_;
      // Before where it was sent, it is not heard.
      int64 skipped = 0;
      if (next < from_) skipped = std::min(frames, (int64)((from_ - next) * rate_ / 1000000));
      next += skipped * 1000000 / rate_;
      if (skipped == frames) continue;
      size_t room = ring_.size() / 2;
      changed_.wait(held, [&] { return Gone(generation) || ring_count_ + frames <= room; });
      if (Gone(generation)) return;
      for (int64 i = skipped; i < frames; i++) {
        const float* from = &buffer[i * channels];
        float left = from[0], right = channels > 1 ? from[1] : from[0];
        if (channels >= 5) {
          // Front, center, (low,) and surround, as they come from a film.
          size_t side = channels >= 6 ? 4 : 3;
          left = (left + 0.7f * from[2] + 0.5f * from[side]) * 0.6f;
          right = (right + 0.7f * from[2] + 0.5f * from[side + 1]) * 0.6f;
        }
        size_t at = (ring_start_ + ring_count_) % room * 2;
        ring_[at] = left;
        ring_[at + 1] = right;
        ring_count_++;
      }
      next += (frames - skipped) * 1000000 / rate_;
      upto_ = next;
    }
  }

  static void Filled(void* cookie, void* buffer, size_t size, const media_raw_audio_format&) {
    static_cast<Film*>(cookie)->Fill(static_cast<float*>(buffer), size / sizeof(float) / 2);
  }

  void Fill(float* out, size_t frames) {
    std::unique_lock<std::mutex> held(lock_);
    bigtime_t heard = system_time() + latency_;
    size_t given = 0, room = ring_.size() / 2;
    float volume = screen_->volume;
    if (stopped_ || paused_) {
      if (running_) base_ += system_time() - based_;
      running_ = false;
      waiting_ = true;
    } else if (waiting_ && (ring_count_ >= rate_ * kLead || heard_all_)) {
      waiting_ = false;
    }
    if (!waiting_) given = std::min(frames, ring_count_);
    if (given > 0) {
      base_ = upto_ - (bigtime_t)ring_count_ * 1000000 / rate_;
      based_ = heard;
      begun_ = running_ = true;
    }
    for (size_t i = 0; i < given; i++) {
      size_t at = (ring_start_ + i) % room * 2;
      out[i * 2] = ring_[at] * volume;
      out[i * 2 + 1] = ring_[at + 1] * volume;
    }
    ring_start_ = (ring_start_ + given) % room;
    ring_count_ -= given;
    if (given < frames && !waiting_ && !heard_all_) {
      waiting_ = true;
      if (running_) base_ += system_time() - based_;
      running_ = false;
    }
    changed_.notify_all();
    held.unlock();
    std::fill(out + given * 2, out + frames * 2, 0.0f);
  }

  const std::shared_ptr<Screen> screen_;
  const std::string path_;
  std::mutex lock_;
  std::condition_variable changed_;
  // Under the lock.
  bool stopped_ = false, paused_ = false;
  bool started_ = false, done_ = false;
  State state_ = kOpening;
  std::string why_;
  bigtime_t duration_ = 0;
  std::vector<TrackInfo> tracks_;
  int32 want_video_ = -1, want_audio_ = -1;  // the tracks chosen, by number
  int generation_ = 0;     // one more at each seek or choice
  bigtime_t seek_to_ = 0;  // where the last seek was to
  int playing_ = -1;       // the generation that plays
  bigtime_t from_ = 0;     // where what plays now was sent
  Picture shown_;
  bool fresh_ = false, first_ = false;
  std::vector<float> ring_;  // stereo
  size_t ring_start_ = 0, ring_count_ = 0;
  bool waiting_ = true, heard_all_ = false;
  bigtime_t upto_ = 0;  // when what the ring holds ends
  // At [based_], the film is at [base_].
  bool begun_ = false, running_ = false;
  bigtime_t base_ = 0, based_ = 0;
  bool sounds_ = false;
  // Set before the threads that read them.
  int rate_ = 0;
  bigtime_t latency_ = 0;
  std::unique_ptr<BSoundPlayer> player_;
};
