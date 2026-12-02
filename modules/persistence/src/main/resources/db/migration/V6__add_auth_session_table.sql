CREATE TABLE IF NOT EXISTS auth_session
(
  token_hash bytea PRIMARY KEY,
  user_id    UUID                                   NOT NULL REFERENCES users (id) ON DELETE CASCADE,
  created_at TIMESTAMP WITH TIME ZONE DEFAULT now() NOT NULL,
  expires_at TIMESTAMP WITH TIME ZONE               NOT NULL
);

CREATE INDEX IF NOT EXISTS auth_session_user_id_idx ON auth_session (user_id);
CREATE INDEX IF NOT EXISTS auth_session_expires_at_idx ON auth_session (expires_at);
