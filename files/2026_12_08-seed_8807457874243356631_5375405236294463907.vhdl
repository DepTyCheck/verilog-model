-- Seed: 8807457874243356631,5375405236294463907

library ieee;
use ieee.std_logic_1164.all;

entity yfzdmidd is
  port (lvrwwr : buffer std_logic_vector(1 to 4); vskehg : buffer bit_vector(0 downto 2));
end yfzdmidd;

architecture ulvidb of yfzdmidd is
  
begin
  -- Single-driven assignments
  vskehg <= vskehg;
  
  -- Multi-driven assignments
  lvrwwr <= lvrwwr;
  lvrwwr <= lvrwwr;
  lvrwwr <= lvrwwr;
end ulvidb;

library ieee;
use ieee.std_logic_1164.all;

entity fegydlx is
  port (qizqmua : buffer std_logic_vector(1 downto 2); dbrfjbdelh : buffer std_logic);
end fegydlx;

library ieee;
use ieee.std_logic_1164.all;

architecture zvadowtlz of fegydlx is
  signal pfq : bit_vector(0 downto 2);
  signal ge : std_logic_vector(1 to 4);
  signal kqcx : bit_vector(0 downto 2);
  signal qg : bit_vector(0 downto 2);
  signal znrdx : std_logic_vector(1 to 4);
begin
  viqzvslv : entity work.yfzdmidd
    port map (lvrwwr => znrdx, vskehg => qg);
  yjzucoeyi : entity work.yfzdmidd
    port map (lvrwwr => znrdx, vskehg => kqcx);
  q : entity work.yfzdmidd
    port map (lvrwwr => ge, vskehg => pfq);
  
  -- Multi-driven assignments
  dbrfjbdelh <= 'X';
end zvadowtlz;



-- Seed after: 2171453109823383669,5375405236294463907
