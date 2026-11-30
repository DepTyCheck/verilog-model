-- Seed: 14870787503225911617,14900487057628503029

library ieee;
use ieee.std_logic_1164.all;

entity wxrt is
  port (zcpyripka : out std_logic_vector(1 to 3); y : buffer std_logic_vector(3 downto 4); rwjpjacqg : in time; tu : inout integer);
end wxrt;

architecture zntjoq of wxrt is
  
begin
  -- Single-driven assignments
  tu <= tu;
  
  -- Multi-driven assignments
  zcpyripka <= "1-Z";
  y <= y;
end zntjoq;

entity x is
  port (ewehkl : inout boolean_vector(1 downto 4));
end x;

library ieee;
use ieee.std_logic_1164.all;

architecture xtjgmmawld of x is
  signal oap : integer;
  signal dfdcw : time;
  signal udbyb : std_logic_vector(3 downto 4);
  signal k : integer;
  signal ozfe : std_logic_vector(3 downto 4);
  signal wl : std_logic_vector(1 to 3);
  signal ntgzjli : integer;
  signal kughf : time;
  signal moqxbd : std_logic_vector(3 downto 4);
  signal zb : std_logic_vector(1 to 3);
begin
  qeztiieh : entity work.wxrt
    port map (zcpyripka => zb, y => moqxbd, rwjpjacqg => kughf, tu => ntgzjli);
  h : entity work.wxrt
    port map (zcpyripka => wl, y => ozfe, rwjpjacqg => kughf, tu => k);
  oswm : entity work.wxrt
    port map (zcpyripka => zb, y => udbyb, rwjpjacqg => dfdcw, tu => oap);
  
  -- Multi-driven assignments
  zb <= zb;
  ozfe <= (others => '0');
  zb <= ('0', 'W', '0');
end xtjgmmawld;



-- Seed after: 13956411741895211092,14900487057628503029
