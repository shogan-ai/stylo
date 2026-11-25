type packed =
  (module Storable_messages_intf.S
     with type Stable.With_bork.Wrapped_message.Latest.t = wrapped_msg_t
      and type t = int)

type packed2 =
  (module (* some comment *) Storable_messages_intf.S
     with type Stable.With_bork.Wrapped_message.Latest.t = wrapped_msg_t
      and type t = int)

type packed3 =
  (module (* some
             multiline
             comment *) Storable_messages_intf.S
     with type Stable.With_bork.Wrapped_message.Latest.t = wrapped_msg_t
      and type t = int)

type packed4 =
  (module (* {v some really
             multiline
             comment. v} *) Storable_messages_intf.S
     with type Stable.With_bork.Wrapped_message.Latest.t = wrapped_msg_t
      and type t = int)
