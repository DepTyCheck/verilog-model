-- Seed: 17359891702156732781,9418493097342925883

library ieee;
use ieee.std_logic_1164.all;

entity gdmz is
  port (pd : linkage integer_vector(2 downto 2); kgzuvapta : linkage std_logic_vector(4 downto 4); yofgvpjuhx : inout integer_vector(3 downto 4));
end gdmz;

architecture sktgyynlcu of gdmz is
  
begin
  
end sktgyynlcu;

library ieee;
use ieee.std_logic_1164.all;

entity izs is
  port (tscozztpv : in std_logic; hgqyjconf : in std_logic_vector(2 to 3); ws : linkage string(5 to 3); m : out integer);
end izs;

library ieee;
use ieee.std_logic_1164.all;

architecture ze of izs is
  signal rplxaj : integer_vector(3 downto 4);
  signal xelj : std_logic_vector(4 downto 4);
  signal kyezm : integer_vector(2 downto 2);
  signal pykzq : integer_vector(3 downto 4);
  signal krt : integer_vector(2 downto 2);
  signal soblomvo : integer_vector(3 downto 4);
  signal xhcmljdb : std_logic_vector(4 downto 4);
  signal oonca : integer_vector(2 downto 2);
begin
  mwipqiwzgo : entity work.gdmz
    port map (pd => oonca, kgzuvapta => xhcmljdb, yofgvpjuhx => soblomvo);
  xvt : entity work.gdmz
    port map (pd => krt, kgzuvapta => xhcmljdb, yofgvpjuhx => pykzq);
  svvj : entity work.gdmz
    port map (pd => kyezm, kgzuvapta => xelj, yofgvpjuhx => rplxaj);
  
  -- Single-driven assignments
  m <= 1222;
  
  -- Multi-driven assignments
  xhcmljdb <= xhcmljdb;
  xhcmljdb <= (others => 'L');
  xhcmljdb <= xhcmljdb;
end ze;



-- Seed after: 9075099730997547847,9418493097342925883
