-- Seed: 13135987689518406766,1238525327552258959

library ieee;
use ieee.std_logic_1164.all;

entity hlbvtdf is
  port (m : inout std_logic_vector(4 to 0); jstp : inout std_logic; ni : buffer std_logic_vector(3 downto 1); t : in time);
end hlbvtdf;

architecture uvglkra of hlbvtdf is
  
begin
  -- Multi-driven assignments
  ni <= ('-', 'W', 'H');
  jstp <= jstp;
  jstp <= '-';
  ni <= ni;
end uvglkra;

library ieee;
use ieee.std_logic_1164.all;

entity cx is
  port (ic : buffer std_logic; qkeqchvwv : buffer std_logic);
end cx;

library ieee;
use ieee.std_logic_1164.all;

architecture poexoztqhr of cx is
  signal jtil : time;
  signal s : std_logic_vector(3 downto 1);
  signal sw : std_logic_vector(4 to 0);
  signal o : std_logic_vector(4 to 0);
  signal sejy : time;
  signal fdvufjejvh : std_logic_vector(3 downto 1);
  signal ciswdf : std_logic_vector(4 to 0);
begin
  nush : entity work.hlbvtdf
    port map (m => ciswdf, jstp => qkeqchvwv, ni => fdvufjejvh, t => sejy);
  mylti : entity work.hlbvtdf
    port map (m => o, jstp => qkeqchvwv, ni => fdvufjejvh, t => sejy);
  rvat : entity work.hlbvtdf
    port map (m => sw, jstp => qkeqchvwv, ni => s, t => sejy);
  itzw : entity work.hlbvtdf
    port map (m => ciswdf, jstp => qkeqchvwv, ni => fdvufjejvh, t => jtil);
  
  -- Single-driven assignments
  sejy <= 8#4_6_6.33# us;
  jtil <= sejy;
  
  -- Multi-driven assignments
  qkeqchvwv <= 'U';
  qkeqchvwv <= qkeqchvwv;
end poexoztqhr;



-- Seed after: 11547100981210427781,1238525327552258959
