-- Seed: 8190434774181977889,7238686350823622105

library ieee;
use ieee.std_logic_1164.all;

entity kzir is
  port (hv : buffer std_logic_vector(0 downto 1); prvgvwz : inout std_logic_vector(2 to 3); kjzck : out std_logic_vector(3 downto 1));
end kzir;

architecture puwhloczh of kzir is
  
begin
  -- Multi-driven assignments
  hv <= hv;
end puwhloczh;

library ieee;
use ieee.std_logic_1164.all;

entity afghhobi is
  port (uvunxqzwk : linkage std_logic; rz : in std_logic; mbdu : out time_vector(1 downto 1); yrehhxknuw : inout std_logic);
end afghhobi;

library ieee;
use ieee.std_logic_1164.all;

architecture yggkocsq of afghhobi is
  signal yortikv : std_logic_vector(3 downto 1);
  signal txazuqcpyc : std_logic_vector(2 to 3);
  signal zflie : std_logic_vector(0 downto 1);
begin
  uygjgtoj : entity work.kzir
    port map (hv => zflie, prvgvwz => txazuqcpyc, kjzck => yortikv);
  
  -- Single-driven assignments
  mbdu <= (others => 2#0.1_1# us);
  
  -- Multi-driven assignments
  yrehhxknuw <= '1';
  txazuqcpyc <= "--";
  yrehhxknuw <= '0';
end yggkocsq;

entity gizro is
  port (byz : inout string(5 downto 3));
end gizro;

library ieee;
use ieee.std_logic_1164.all;

architecture pcaug of gizro is
  signal gfphqjqv : std_logic_vector(3 downto 1);
  signal cql : std_logic_vector(2 to 3);
  signal djlu : std_logic_vector(0 downto 1);
begin
  svwsia : entity work.kzir
    port map (hv => djlu, prvgvwz => cql, kjzck => gfphqjqv);
  
  -- Single-driven assignments
  byz <= ('y', 'm', 'j');
end pcaug;



-- Seed after: 1142951809747432689,7238686350823622105
