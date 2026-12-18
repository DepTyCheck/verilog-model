-- Seed: 11035721308897453911,11247572906553390835

library ieee;
use ieee.std_logic_1164.all;

entity bdzgnsa is
  port (oi : in bit; nh : out std_logic_vector(4 downto 3); x : inout integer; bicxh : inout time);
end bdzgnsa;

architecture xme of bdzgnsa is
  
begin
  -- Single-driven assignments
  bicxh <= 2#1_0_0_1_0# ms;
  x <= 16#E#;
  
  -- Multi-driven assignments
  nh <= "W-";
  nh <= nh;
  nh <= ('0', 'U');
end xme;

entity wjc is
  port (ww : linkage character);
end wjc;

library ieee;
use ieee.std_logic_1164.all;

architecture zytchwyxdm of wjc is
  signal sjnfnq : time;
  signal mljsutg : integer;
  signal tht : std_logic_vector(4 downto 3);
  signal klqjee : bit;
  signal fpwczortai : time;
  signal ubsnapnzfw : integer;
  signal gmcvj : std_logic_vector(4 downto 3);
  signal w : bit;
begin
  ftnrc : entity work.bdzgnsa
    port map (oi => w, nh => gmcvj, x => ubsnapnzfw, bicxh => fpwczortai);
  meglbeylw : entity work.bdzgnsa
    port map (oi => klqjee, nh => tht, x => mljsutg, bicxh => sjnfnq);
  
  -- Single-driven assignments
  w <= '0';
  klqjee <= '0';
  
  -- Multi-driven assignments
  tht <= "UH";
end zytchwyxdm;



-- Seed after: 15131733715043339873,11247572906553390835
