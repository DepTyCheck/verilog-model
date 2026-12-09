-- Seed: 17669287452232694437,9418493097342925883

library ieee;
use ieee.std_logic_1164.all;

entity dacgwqget is
  port (adinv : buffer std_logic);
end dacgwqget;

architecture wr of dacgwqget is
  
begin
  -- Multi-driven assignments
  adinv <= adinv;
  adinv <= 'X';
end wr;

library ieee;
use ieee.std_logic_1164.all;

entity gq is
  port (ugd : out std_logic; tkftpjzhm : out real_vector(0 downto 3); tcpq : out boolean);
end gq;

library ieee;
use ieee.std_logic_1164.all;

architecture ggqho of gq is
  signal bgntannhoc : std_logic;
begin
  rxtv : entity work.dacgwqget
    port map (adinv => bgntannhoc);
  lrspieplo : entity work.dacgwqget
    port map (adinv => bgntannhoc);
  
  -- Single-driven assignments
  tcpq <= TRUE;
  tkftpjzhm <= tkftpjzhm;
  
  -- Multi-driven assignments
  ugd <= 'U';
  ugd <= '-';
  ugd <= ugd;
end ggqho;



-- Seed after: 5279124732239076537,9418493097342925883
