let handle_stored_message
  (type wrapped_msg_t)
  t
  (module Messages : Storable_messages_intf.S
     with type Stable.With_bork.Wrapped_message.Latest.t = wrapped_msg_t)
  (wrapped_message : wrapped_msg_t)
  =
  Messages.store t wrapped_message
;;

let handle_stored_message2
  (type wrapped_msg_t)
  t
  (module (* some comment *) Messages : Storable_messages_intf.S
     with type Stable.With_bork.Wrapped_message.Latest.t = wrapped_msg_t)
  (wrapped_message : wrapped_msg_t)
  =
  Messages.store t wrapped_message
;;

let handle_stored_message3
  (type wrapped_msg_t)
  t
  (module (* some
             multiline
             comment *) Messages : Storable_messages_intf.S
     with type Stable.With_bork.Wrapped_message.Latest.t = wrapped_msg_t)
  (wrapped_message : wrapped_msg_t)
  =
  Messages.store t wrapped_message
;;

let handle_stored_message4
  (type wrapped_msg_t)
  t
  (module (* {v some really
             multiline
             comment. v} *) Messages : Storable_messages_intf.S
     with type Stable.With_bork.Wrapped_message.Latest.t = wrapped_msg_t)
  (wrapped_message : wrapped_msg_t)
  =
  Messages.store t wrapped_message
;;

let handle_stored_message5
  (type wrapped_msg_t)
  t
  (module Messages : (* some comment *) Storable_messages_intf.S
     with type Stable.With_bork.Wrapped_message.Latest.t = wrapped_msg_t)
  (wrapped_message : wrapped_msg_t)
  =
  Messages.store t wrapped_message
;;

let handle_stored_message6
  (type wrapped_msg_t)
  t
  (module Messages : (* {v some really
             multiline
             comment. v} *) Storable_messages_intf.S
     with type Stable.With_bork.Wrapped_message.Latest.t = wrapped_msg_t)
  (wrapped_message : wrapped_msg_t)
  =
  Messages.store t wrapped_message
;;
