-- Seed: 14532523490159100152,5146137579538277371

library ieee;
use ieee.std_logic_1164.all;

entity xkrboatuca is
  port (rw : inout std_logic; fbmlh : out time_vector(2 to 0); katd : buffer std_logic; zrkwf : out time_vector(2 to 2));
end xkrboatuca;

architecture ebmkt of xkrboatuca is
  
begin
  -- Single-driven assignments
  zrkwf <= (others => 2#1_1_1# fs);
  fbmlh <= fbmlh;
  
  -- Multi-driven assignments
  katd <= katd;
  katd <= 'H';
end ebmkt;

library ieee;
use ieee.std_logic_1164.all;

entity wbnrph is
  port (hojvqzggqe : out bit; hn : linkage std_logic_vector(1 downto 0); fiqi : out time; zcsxxrst : in severity_level);
end wbnrph;

library ieee;
use ieee.std_logic_1164.all;

architecture adfpx of wbnrph is
  signal tkiejjak : time_vector(2 to 2);
  signal yqvnqoo : time_vector(2 to 0);
  signal oni : time_vector(2 to 2);
  signal caichhqu : std_logic;
  signal swqhvma : time_vector(2 to 0);
  signal znmxmhyhj : std_logic;
begin
  vxvpr : entity work.xkrboatuca
    port map (rw => znmxmhyhj, fbmlh => swqhvma, katd => caichhqu, zrkwf => oni);
  xox : entity work.xkrboatuca
    port map (rw => caichhqu, fbmlh => yqvnqoo, katd => znmxmhyhj, zrkwf => tkiejjak);
  
  -- Single-driven assignments
  fiqi <= 1 hr;
  hojvqzggqe <= hojvqzggqe;
  
  -- Multi-driven assignments
  znmxmhyhj <= znmxmhyhj;
  znmxmhyhj <= znmxmhyhj;
  caichhqu <= znmxmhyhj;
end adfpx;



-- Seed after: 14050595295183798559,5146137579538277371
