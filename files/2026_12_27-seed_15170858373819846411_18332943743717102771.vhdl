-- Seed: 15170858373819846411,18332943743717102771

library ieee;
use ieee.std_logic_1164.all;

entity cullyxqc is
  port (i : out std_logic_vector(4 downto 4));
end cullyxqc;

architecture l of cullyxqc is
  
begin
  
end l;

library ieee;
use ieee.std_logic_1164.all;

entity h is
  port (coa : linkage integer; jzlrn : out std_logic_vector(1 to 2); mnjobdetbk : in integer; nfcqqohwi : in std_logic_vector(0 to 0));
end h;

library ieee;
use ieee.std_logic_1164.all;

architecture rlgonvt of h is
  signal pq : std_logic_vector(4 downto 4);
  signal brfj : std_logic_vector(4 downto 4);
begin
  xuoivpzbg : entity work.cullyxqc
    port map (i => brfj);
  gwvuxva : entity work.cullyxqc
    port map (i => pq);
  czsjvkzqxk : entity work.cullyxqc
    port map (i => pq);
  
  -- Multi-driven assignments
  brfj <= "-";
  pq <= "W";
end rlgonvt;

entity ldwyzzna is
  port (gb : out integer; lzyiefz : out boolean_vector(1 to 2));
end ldwyzzna;

architecture khvrakrcde of ldwyzzna is
  
begin
  -- Single-driven assignments
  lzyiefz <= (TRUE, TRUE);
  gb <= 3_2_0;
end khvrakrcde;

entity wksflwli is
  port (bhedzzw : out time; chr : inout severity_level; rmgn : linkage bit);
end wksflwli;

library ieee;
use ieee.std_logic_1164.all;

architecture ae of wksflwli is
  signal qqfjhhxscx : std_logic_vector(4 downto 4);
  signal irjz : std_logic_vector(4 downto 4);
  signal c : std_logic_vector(1 to 2);
  signal omsp : integer;
begin
  qulpct : entity work.h
    port map (coa => omsp, jzlrn => c, mnjobdetbk => omsp, nfcqqohwi => irjz);
  vkwl : entity work.cullyxqc
    port map (i => qqfjhhxscx);
  jsmdnvelk : entity work.cullyxqc
    port map (i => irjz);
  
  -- Single-driven assignments
  chr <= chr;
  bhedzzw <= 1 sec;
  
  -- Multi-driven assignments
  c <= ('-', 'Z');
  irjz <= "-";
end ae;



-- Seed after: 12827335868927021927,18332943743717102771
