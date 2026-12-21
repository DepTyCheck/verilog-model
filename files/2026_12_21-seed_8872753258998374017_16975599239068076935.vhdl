-- Seed: 8872753258998374017,16975599239068076935

library ieee;
use ieee.std_logic_1164.all;

entity dxwugz is
  port (n : buffer std_logic_vector(2 downto 0));
end dxwugz;

architecture idmhfmyat of dxwugz is
  
begin
  -- Multi-driven assignments
  n <= ('1', 'Z', '1');
end idmhfmyat;

entity fml is
  port (dgdnluhc : out bit; efrnv : out integer);
end fml;

library ieee;
use ieee.std_logic_1164.all;

architecture bjhzbea of fml is
  signal zpn : std_logic_vector(2 downto 0);
  signal tq : std_logic_vector(2 downto 0);
begin
  unluj : entity work.dxwugz
    port map (n => tq);
  b : entity work.dxwugz
    port map (n => zpn);
  tbu : entity work.dxwugz
    port map (n => tq);
  z : entity work.dxwugz
    port map (n => tq);
  
  -- Single-driven assignments
  efrnv <= 8#30#;
  dgdnluhc <= '0';
  
  -- Multi-driven assignments
  tq <= tq;
end bjhzbea;



-- Seed after: 8749449648127625496,16975599239068076935
