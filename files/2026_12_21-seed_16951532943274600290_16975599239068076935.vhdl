-- Seed: 16951532943274600290,16975599239068076935

entity bu is
  port (shc : inout integer_vector(4 to 3); bnbizm : out boolean_vector(0 to 4); fcjdsfkelm : out integer_vector(0 downto 3); pmeoznfhp : inout bit);
end bu;

architecture utvndy of bu is
  
begin
  -- Single-driven assignments
  pmeoznfhp <= '0';
  shc <= shc;
  bnbizm <= bnbizm;
  fcjdsfkelm <= fcjdsfkelm;
end utvndy;

entity gjclddbe is
  port (lspim : inout severity_level);
end gjclddbe;

architecture qvxdmduq of gjclddbe is
  
begin
  -- Single-driven assignments
  lspim <= WARNING;
end qvxdmduq;

library ieee;
use ieee.std_logic_1164.all;

entity kfez is
  port (qjrupib : out boolean_vector(2 to 4); uzbzympry : linkage real; vuy : inout std_logic);
end kfez;

architecture uuekaltwm of kfez is
  signal qgntwe : severity_level;
  signal rmxmn : bit;
  signal feyqw : integer_vector(0 downto 3);
  signal yiordbfx : boolean_vector(0 to 4);
  signal qg : integer_vector(4 to 3);
begin
  okdpgjddh : entity work.bu
    port map (shc => qg, bnbizm => yiordbfx, fcjdsfkelm => feyqw, pmeoznfhp => rmxmn);
  nrtwsmihc : entity work.gjclddbe
    port map (lspim => qgntwe);
  
  -- Single-driven assignments
  qjrupib <= (FALSE, TRUE, TRUE);
end uuekaltwm;

library ieee;
use ieee.std_logic_1164.all;

entity fofqxtpaal is
  port (set : inout time; euwbnft : in std_logic_vector(0 downto 4));
end fofqxtpaal;

library ieee;
use ieee.std_logic_1164.all;

architecture mjsf of fofqxtpaal is
  signal fumh : std_logic;
  signal ilvbosquub : real;
  signal bxrwkjkqh : boolean_vector(2 to 4);
  signal vzy : bit;
  signal f : integer_vector(0 downto 3);
  signal opq : boolean_vector(0 to 4);
  signal c : integer_vector(4 to 3);
begin
  icdotku : entity work.bu
    port map (shc => c, bnbizm => opq, fcjdsfkelm => f, pmeoznfhp => vzy);
  wfimt : entity work.kfez
    port map (qjrupib => bxrwkjkqh, uzbzympry => ilvbosquub, vuy => fumh);
  
  -- Single-driven assignments
  set <= 1304 ns;
end mjsf;



-- Seed after: 5097522554614019718,16975599239068076935
