-- Seed: 6612849477307344489,9127757137519758991

library ieee;
use ieee.std_logic_1164.all;

entity nadv is
  port (svx : out std_logic_vector(0 downto 3); kcc : in integer; pgwuphj : inout std_logic; tgebavn : buffer boolean);
end nadv;

architecture imouxvjqxr of nadv is
  
begin
  -- Single-driven assignments
  tgebavn <= tgebavn;
end imouxvjqxr;

library ieee;
use ieee.std_logic_1164.all;

entity xzthbyo is
  port (o : out std_logic);
end xzthbyo;

library ieee;
use ieee.std_logic_1164.all;

architecture qwtmksyt of xzthbyo is
  signal cxfwbpvz : boolean;
  signal wxzje : std_logic;
  signal yodzbcu : std_logic_vector(0 downto 3);
  signal c : boolean;
  signal vavwx : std_logic;
  signal siuensni : boolean;
  signal rimom : std_logic;
  signal n : integer;
  signal krd : boolean;
  signal kg : integer;
  signal xhhaphx : std_logic_vector(0 downto 3);
begin
  hziwzxr : entity work.nadv
    port map (svx => xhhaphx, kcc => kg, pgwuphj => o, tgebavn => krd);
  xzuuduvo : entity work.nadv
    port map (svx => xhhaphx, kcc => n, pgwuphj => rimom, tgebavn => siuensni);
  nmkm : entity work.nadv
    port map (svx => xhhaphx, kcc => n, pgwuphj => vavwx, tgebavn => c);
  e : entity work.nadv
    port map (svx => yodzbcu, kcc => n, pgwuphj => wxzje, tgebavn => cxfwbpvz);
  
  -- Single-driven assignments
  kg <= 3_4_3_4;
  
  -- Multi-driven assignments
  xhhaphx <= (others => '0');
end qwtmksyt;

library ieee;
use ieee.std_logic_1164.all;

entity gbhosrtlcu is
  port (dje : out std_logic; vyu : linkage boolean_vector(1 to 4); aqmbcwmth : buffer integer; s : in time);
end gbhosrtlcu;

architecture ufy of gbhosrtlcu is
  
begin
  ju : entity work.xzthbyo
    port map (o => dje);
  
  -- Single-driven assignments
  aqmbcwmth <= 2;
end ufy;



-- Seed after: 16269854879251639806,9127757137519758991
