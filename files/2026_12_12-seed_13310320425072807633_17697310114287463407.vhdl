-- Seed: 13310320425072807633,17697310114287463407

library ieee;
use ieee.std_logic_1164.all;

entity vcjsifeg is
  port (ifvevlapv : in std_logic; m : buffer std_logic_vector(1 downto 1));
end vcjsifeg;

architecture v of vcjsifeg is
  
begin
  
end v;

entity rxongqcyvs is
  port (sjguqj : out time);
end rxongqcyvs;

library ieee;
use ieee.std_logic_1164.all;

architecture evnf of rxongqcyvs is
  signal sxwhiem : std_logic;
  signal jr : std_logic_vector(1 downto 1);
  signal zopzfu : std_logic;
  signal muqjts : std_logic;
  signal imppmomw : std_logic_vector(1 downto 1);
  signal gperslemj : std_logic;
begin
  t : entity work.vcjsifeg
    port map (ifvevlapv => gperslemj, m => imppmomw);
  vwkbxbpm : entity work.vcjsifeg
    port map (ifvevlapv => muqjts, m => imppmomw);
  j : entity work.vcjsifeg
    port map (ifvevlapv => zopzfu, m => jr);
  r : entity work.vcjsifeg
    port map (ifvevlapv => sxwhiem, m => imppmomw);
  
  -- Single-driven assignments
  sjguqj <= 16#C_1_A_A.E# ps;
  
  -- Multi-driven assignments
  sxwhiem <= '0';
  imppmomw <= "X";
  gperslemj <= zopzfu;
  gperslemj <= '-';
end evnf;



-- Seed after: 4589769917827604888,17697310114287463407
