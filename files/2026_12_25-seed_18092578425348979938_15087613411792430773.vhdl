-- Seed: 18092578425348979938,15087613411792430773

library ieee;
use ieee.std_logic_1164.all;

entity oliqsx is
  port (enzphvxwiv : out real_vector(4 downto 1); ybtgwqezro : in std_logic_vector(4 to 0); aanknxlp : buffer std_logic_vector(4 downto 0));
end oliqsx;

architecture cslalt of oliqsx is
  
begin
  -- Single-driven assignments
  enzphvxwiv <= (2#1_1_0_1_0.0_1_0_0#, 16#2_1_1.3#, 2#0000.1011#, 2#0.0_0_0#);
end cslalt;

entity wh is
  port (lsmuxlqhs : out integer);
end wh;

library ieee;
use ieee.std_logic_1164.all;

architecture a of wh is
  signal qlxa : std_logic_vector(4 to 0);
  signal bvqzx : real_vector(4 downto 1);
  signal ueamlvd : std_logic_vector(4 downto 0);
  signal jusq : std_logic_vector(4 to 0);
  signal ganj : real_vector(4 downto 1);
begin
  yhdzhowvob : entity work.oliqsx
    port map (enzphvxwiv => ganj, ybtgwqezro => jusq, aanknxlp => ueamlvd);
  edknly : entity work.oliqsx
    port map (enzphvxwiv => bvqzx, ybtgwqezro => qlxa, aanknxlp => ueamlvd);
  
  -- Single-driven assignments
  lsmuxlqhs <= 4_3_4_1;
end a;



-- Seed after: 3619684452260625340,15087613411792430773
