-- Seed: 4104095001554865760,17697310114287463407

entity bb is
  port (mpmnq : buffer bit_vector(4 downto 4));
end bb;

architecture vwiz of bb is
  
begin
  -- Single-driven assignments
  mpmnq <= (others => '0');
end vwiz;

library ieee;
use ieee.std_logic_1164.all;

entity awhfbzw is
  port (iy : in boolean_vector(3 to 3); anbccfb : linkage integer; hjjlm : linkage std_logic);
end awhfbzw;

architecture hlhmw of awhfbzw is
  signal sqhpgjqco : bit_vector(4 downto 4);
  signal nfvwend : bit_vector(4 downto 4);
  signal tnvpcdexe : bit_vector(4 downto 4);
begin
  ggfpw : entity work.bb
    port map (mpmnq => tnvpcdexe);
  aohpfhm : entity work.bb
    port map (mpmnq => nfvwend);
  tekgcjop : entity work.bb
    port map (mpmnq => sqhpgjqco);
end hlhmw;



-- Seed after: 12996556003023421420,17697310114287463407
