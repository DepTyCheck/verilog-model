-- Seed: 17863781059893275030,14388069477362555709

library ieee;
use ieee.std_logic_1164.all;

entity s is
  port (pkpxfi : out std_logic; aynalcd : buffer character; blsfmuh : out time);
end s;

architecture ftf of s is
  
begin
  -- Single-driven assignments
  blsfmuh <= blsfmuh;
  aynalcd <= 'k';
end ftf;

entity slfmns is
  port (melp : buffer time);
end slfmns;

library ieee;
use ieee.std_logic_1164.all;

architecture d of slfmns is
  signal hqvivjcje : character;
  signal ycjj : std_logic;
  signal jcndsjem : time;
  signal yshz : character;
  signal m : time;
  signal earmtwzyi : character;
  signal zcobaad : std_logic;
begin
  lqzeapgqr : entity work.s
    port map (pkpxfi => zcobaad, aynalcd => earmtwzyi, blsfmuh => m);
  ji : entity work.s
    port map (pkpxfi => zcobaad, aynalcd => yshz, blsfmuh => jcndsjem);
  nozpelzmw : entity work.s
    port map (pkpxfi => ycjj, aynalcd => hqvivjcje, blsfmuh => melp);
  
  -- Multi-driven assignments
  ycjj <= 'Z';
  zcobaad <= 'W';
end d;



-- Seed after: 3510593225950166695,14388069477362555709
