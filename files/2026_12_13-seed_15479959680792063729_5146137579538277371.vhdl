-- Seed: 15479959680792063729,5146137579538277371

library ieee;
use ieee.std_logic_1164.all;

entity fzzt is
  port (bwkocxac : in time; sekfbhiv : linkage std_logic_vector(1 to 4); osvzcmqs : out std_logic_vector(2 to 1));
end fzzt;

architecture utfcpj of fzzt is
  
begin
  
end utfcpj;

library ieee;
use ieee.std_logic_1164.all;

entity aoi is
  port (jzusgdison : out std_logic_vector(3 downto 3); ygxx : buffer real; qbewfzmk : inout std_logic_vector(4 to 2));
end aoi;

library ieee;
use ieee.std_logic_1164.all;

architecture v of aoi is
  signal lmywspojlr : std_logic_vector(2 to 1);
  signal ksbvrumqq : std_logic_vector(1 to 4);
  signal zgwdbdxd : time;
begin
  cdqe : entity work.fzzt
    port map (bwkocxac => zgwdbdxd, sekfbhiv => ksbvrumqq, osvzcmqs => qbewfzmk);
  ulxliw : entity work.fzzt
    port map (bwkocxac => zgwdbdxd, sekfbhiv => ksbvrumqq, osvzcmqs => lmywspojlr);
  
  -- Single-driven assignments
  ygxx <= 8#3_0_3.3174#;
  zgwdbdxd <= zgwdbdxd;
  
  -- Multi-driven assignments
  lmywspojlr <= qbewfzmk;
end v;



-- Seed after: 11125294435669911915,5146137579538277371
