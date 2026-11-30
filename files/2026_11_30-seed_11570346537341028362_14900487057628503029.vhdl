-- Seed: 11570346537341028362,14900487057628503029

library ieee;
use ieee.std_logic_1164.all;

entity ubbo is
  port (hd : buffer std_logic; go : linkage std_logic_vector(4 to 4));
end ubbo;

architecture zm of ubbo is
  
begin
  -- Multi-driven assignments
  hd <= hd;
  hd <= hd;
  hd <= 'L';
end zm;

library ieee;
use ieee.std_logic_1164.all;

entity ybpagtrrdi is
  port (mdyssve : in std_logic);
end ybpagtrrdi;

library ieee;
use ieee.std_logic_1164.all;

architecture rgwsgttgzp of ybpagtrrdi is
  signal s : std_logic_vector(4 to 4);
  signal kivi : std_logic;
  signal ztwbyucsf : std_logic_vector(4 to 4);
  signal yg : std_logic;
begin
  pr : entity work.ubbo
    port map (hd => yg, go => ztwbyucsf);
  kz : entity work.ubbo
    port map (hd => kivi, go => s);
  
  -- Multi-driven assignments
  kivi <= 'L';
end rgwsgttgzp;

library ieee;
use ieee.std_logic_1164.all;

entity ydjiukbi is
  port (wzjg : out std_logic; zndbyxyerz : linkage time; prut : in character);
end ydjiukbi;

library ieee;
use ieee.std_logic_1164.all;

architecture e of ydjiukbi is
  signal ofov : std_logic_vector(4 to 4);
  signal mdqqfhg : std_logic;
  signal ggobf : std_logic;
  signal v : std_logic;
begin
  egbyifxruz : entity work.ybpagtrrdi
    port map (mdyssve => v);
  jzslh : entity work.ybpagtrrdi
    port map (mdyssve => ggobf);
  ionsddbu : entity work.ubbo
    port map (hd => mdqqfhg, go => ofov);
end e;



-- Seed after: 14870787503225911617,14900487057628503029
