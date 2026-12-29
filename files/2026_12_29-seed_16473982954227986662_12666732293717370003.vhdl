-- Seed: 16473982954227986662,12666732293717370003

entity hfcza is
  port (wrnxalxqun : buffer real);
end hfcza;

architecture vnchgdwn of hfcza is
  
begin
  -- Single-driven assignments
  wrnxalxqun <= 4040.4;
end vnchgdwn;

library ieee;
use ieee.std_logic_1164.all;

entity ijwek is
  port (hchmo : out boolean; vlzyqd : linkage std_logic_vector(2 to 0); wmwd : out integer);
end ijwek;

architecture akdnzedo of ijwek is
  signal ui : real;
begin
  uyw : entity work.hfcza
    port map (wrnxalxqun => ui);
  
  -- Single-driven assignments
  wmwd <= wmwd;
  hchmo <= hchmo;
end akdnzedo;

entity rbtcmorae is
  port (ixz : linkage time_vector(1 to 3); gxdkndp : in real);
end rbtcmorae;

library ieee;
use ieee.std_logic_1164.all;

architecture fpud of rbtcmorae is
  signal eoxfouzjt : integer;
  signal bblkaik : std_logic_vector(2 to 0);
  signal soicgxgpj : boolean;
begin
  btmeodnh : entity work.ijwek
    port map (hchmo => soicgxgpj, vlzyqd => bblkaik, wmwd => eoxfouzjt);
end fpud;

entity vknhqlize is
  port (pmropd : out integer; iedvmrnqzw : buffer real_vector(0 to 1));
end vknhqlize;

architecture lvxqteen of vknhqlize is
  signal mxggyop : real;
  signal qhpmvjus : real;
  signal ohapbaks : real;
  signal aoofuvox : time_vector(1 to 3);
begin
  ooqyrn : entity work.rbtcmorae
    port map (ixz => aoofuvox, gxdkndp => ohapbaks);
  znapgnqwa : entity work.hfcza
    port map (wrnxalxqun => qhpmvjus);
  sirdqx : entity work.hfcza
    port map (wrnxalxqun => mxggyop);
  mfgt : entity work.hfcza
    port map (wrnxalxqun => ohapbaks);
  
  -- Single-driven assignments
  pmropd <= 16#9_6#;
  iedvmrnqzw <= (8#62761.4_2_1_3_2#, 0.4);
end lvxqteen;



-- Seed after: 5451951280135794704,12666732293717370003
