// hunt.unit may be linked into browser bundles, by a library that keeps its tests (their bodies are
// stripped there). A browser never runs a test, so every stub is inert.
//Provides: hunt_runnable_ns const
function hunt_runnable_ns(_unit) { return 0; }

//Provides: hunt_now_ns const
function hunt_now_ns(_unit) { return 0; }

//Provides: hunt_usage
function hunt_usage(_unit) { return [0, 0, -1]; }

//Provides: hunt_isatty_stdout const
function hunt_isatty_stdout(_unit) { return 0; }

//Provides: hunt_divert
function hunt_divert(_which, _path) { return -1; }

//Provides: hunt_restore
function hunt_restore(_which, _fd) { return 0; }

//Provides: hunt_is_link const
function hunt_is_link(_path) { return 0; }

//Provides: hunt_setenv const
function hunt_setenv(_k, _v) { return 0; }

//Provides: hunt_lock_open const
function hunt_lock_open(_path) { return -1; }

//Provides: hunt_lock_close const
function hunt_lock_close(_fd) { return 0; }

//Provides: hunt_lock const
function hunt_lock(_fd, _kind, _len) { return 0; }

//Provides: hunt_getpid const
function hunt_getpid(_unit) { return 0; }

//Provides: hunt_getppid const
function hunt_getppid(_unit) { return 0; }

//Provides: hunt_real_path const
function hunt_real_path(path) { return path; }

//Provides: hunt_custom_id
//Requires: caml_string_of_jsbytes
function hunt_custom_id(_v) { return caml_string_of_jsbytes(""); }

//Provides: hunt_cpus const
function hunt_cpus(_unit) { return 1; }

//Provides: hunt_cpu_ticks
function hunt_cpu_ticks(_unit) { return [0, 0, 0, 0]; }

//Provides: hunt_throttled const
function hunt_throttled(_unit) { return 0; }

//Provides: hunt_slot_take const
function hunt_slot_take(_fd, _i) { return 0; }

//Provides: hunt_slot_give const
function hunt_slot_give(_fd, _i) { return 0; }

//Provides: hunt_slot_free const
function hunt_slot_free(_fd, _i) { return 0; }

//Provides: hunt_queue const
function hunt_queue(_work) { return -1; }

//Provides: hunt_queue_take const
function hunt_queue_take(_fd) { return -1; }

//Provides: hunt_queue_close const
function hunt_queue_close(_fd) { return 0; }

//Provides: hunt_worker const
function hunt_worker(_program, _argv, _fd) { return -1; }

//Provides: hunt_wait const
function hunt_wait(_pid) { return 0; }

//Provides: hunt_alarm_in const
function hunt_alarm_in(_ms) { return 0; }

//Provides: hunt_alarm_test const
function hunt_alarm_test(_mark, _name, _file, _line, _since) { return 0; }

//Provides: hunt_alarm_here const
function hunt_alarm_here(_unit) { return 1; }

//Provides: hunt_alarm_over const
function hunt_alarm_over(_unit) { return 0; }

//Provides: hunt_alarm_heard const
function hunt_alarm_heard(_words) { return 0; }

//Provides: hunt_unsetenv
function hunt_unsetenv(_k) { return 0; }

//Provides: hunt_real_ns
function hunt_real_ns(_unit) { return 0; }

//Provides: hunt_move_clock
function hunt_move_clock(_ns) { return 0; }

//Provides: hunt_clock_moved_by
function hunt_clock_moved_by(_unit) { return 0; }

//Provides: hunt_clock_can_move
function hunt_clock_can_move(_unit) { return 0; }
