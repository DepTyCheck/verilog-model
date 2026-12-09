-- Seed: 12274238410633813728,9418493097342925883

library ieee;
use ieee.std_logic_1164.all;

entity ypczxhntm is
  port (lqxyma : buffer std_logic_vector(3 downto 0); zlbofwpu : inout std_logic);
end ypczxhntm;

architecture svkif of ypczxhntm is
  
begin
  -- Multi-driven assignments
  lqxyma <= "WHLW";
end svkif;

library ieee;
use ieee.std_logic_1164.all;

entity jotqmpcd is
  port (xaminydrue : in boolean; cyrxdooz : inout std_logic);
end jotqmpcd;

library ieee;
use ieee.std_logic_1164.all;

architecture hcc of jotqmpcd is
  signal keecxd : std_logic;
  signal wutd : std_logic_vector(3 downto 0);
begin
  l : entity work.ypczxhntm
    port map (lqxyma => wutd, zlbofwpu => keecxd);
  
  -- Multi-driven assignments
  keecxd <= 'L';
  cyrxdooz <= 'L';
  wutd <= ('-', 'H', 'W', 'H');
end hcc;



-- Seed after: 12477187949705245194,9418493097342925883
