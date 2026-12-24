-- Seed: 8039798236112356031,2091696136730620127

library ieee;
use ieee.std_logic_1164.all;

entity bldhm is
  port (bu : buffer std_logic_vector(3 to 2); ga : buffer character; xhbstmy : buffer integer);
end bldhm;

architecture by of bldhm is
  
begin
  -- Single-driven assignments
  xhbstmy <= xhbstmy;
  
  -- Multi-driven assignments
  bu <= bu;
  bu <= bu;
  bu <= bu;
  bu <= (others => '0');
end by;

entity afck is
  port (lbgyzkh : out time);
end afck;

library ieee;
use ieee.std_logic_1164.all;

architecture kkcxqjjzx of afck is
  signal krxjpelvjf : integer;
  signal cydccgipx : character;
  signal z : integer;
  signal u : character;
  signal ujmbn : std_logic_vector(3 to 2);
begin
  euf : entity work.bldhm
    port map (bu => ujmbn, ga => u, xhbstmy => z);
  fsj : entity work.bldhm
    port map (bu => ujmbn, ga => cydccgipx, xhbstmy => krxjpelvjf);
  
  -- Multi-driven assignments
  ujmbn <= (others => '0');
  ujmbn <= ujmbn;
  ujmbn <= ujmbn;
end kkcxqjjzx;

library ieee;
use ieee.std_logic_1164.all;

entity osdtkogo is
  port (ghunkty : in std_logic_vector(1 to 0));
end osdtkogo;

library ieee;
use ieee.std_logic_1164.all;

architecture fqqnggownc of osdtkogo is
  signal jmlxy : integer;
  signal qi : character;
  signal hyoo : std_logic_vector(3 to 2);
  signal bdoupwjr : time;
begin
  lqjkvzbzz : entity work.afck
    port map (lbgyzkh => bdoupwjr);
  oq : entity work.bldhm
    port map (bu => hyoo, ga => qi, xhbstmy => jmlxy);
end fqqnggownc;



-- Seed after: 8332496018560397883,2091696136730620127
