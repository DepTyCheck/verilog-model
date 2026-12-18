-- Seed: 13952112155719796414,11247572906553390835

library ieee;
use ieee.std_logic_1164.all;

entity gpdwh is
  port (heaa : out std_logic_vector(4 downto 0); lxwb : inout std_logic_vector(1 to 4); mbawpdm : buffer std_logic);
end gpdwh;

architecture ewvva of gpdwh is
  
begin
  -- Multi-driven assignments
  mbawpdm <= 'U';
  mbawpdm <= mbawpdm;
  mbawpdm <= 'H';
  mbawpdm <= 'U';
end ewvva;

entity iqltop is
  port (lsgfbocmkc : in real);
end iqltop;

architecture alxga of iqltop is
  
begin
  
end alxga;

library ieee;
use ieee.std_logic_1164.all;

entity vlsgubr is
  port (rsau : buffer integer_vector(4 to 0); nsgvnnyi : in std_logic; rvsvyzd : buffer character);
end vlsgubr;

library ieee;
use ieee.std_logic_1164.all;

architecture z of vlsgubr is
  signal nlosmchkn : real;
  signal qpjc : std_logic;
  signal oxrlpmvy : std_logic_vector(1 to 4);
  signal qzqdwqnz : std_logic_vector(4 downto 0);
begin
  s : entity work.gpdwh
    port map (heaa => qzqdwqnz, lxwb => oxrlpmvy, mbawpdm => qpjc);
  kgldhwpg : entity work.iqltop
    port map (lsgfbocmkc => nlosmchkn);
  mhopplx : entity work.iqltop
    port map (lsgfbocmkc => nlosmchkn);
  
  -- Single-driven assignments
  nlosmchkn <= 16#0_3_E_8_0.3_F#;
end z;



-- Seed after: 14357756518764278984,11247572906553390835
