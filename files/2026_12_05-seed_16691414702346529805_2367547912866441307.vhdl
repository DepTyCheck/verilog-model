-- Seed: 16691414702346529805,2367547912866441307

entity a is
  port (abfsl : inout real; qqw : in character);
end a;

architecture bze of a is
  
begin
  
end bze;

library ieee;
use ieee.std_logic_1164.all;

entity hkgqmzev is
  port (ywzodkvp : out real_vector(3 to 1); grk : out std_logic; lzjyxy : in integer);
end hkgqmzev;

architecture dxjcfc of hkgqmzev is
  
begin
  -- Single-driven assignments
  ywzodkvp <= (others => 0.0);
  
  -- Multi-driven assignments
  grk <= grk;
  grk <= grk;
  grk <= grk;
  grk <= '1';
end dxjcfc;

library ieee;
use ieee.std_logic_1164.all;

entity plm is
  port (gq : out std_logic_vector(2 to 2); dterqgwyfz : inout std_logic);
end plm;

architecture buvzubylwv of plm is
  signal mkdqfmzmv : integer;
  signal ugbli : real_vector(3 to 1);
begin
  stf : entity work.hkgqmzev
    port map (ywzodkvp => ugbli, grk => dterqgwyfz, lzjyxy => mkdqfmzmv);
  
  -- Multi-driven assignments
  dterqgwyfz <= 'W';
  dterqgwyfz <= dterqgwyfz;
end buvzubylwv;

library ieee;
use ieee.std_logic_1164.all;

entity gvt is
  port (uoajgkeyu : out integer; tbhxpyjp : out std_logic; q : out integer; paxgnvygmd : out real);
end gvt;

library ieee;
use ieee.std_logic_1164.all;

architecture o of gvt is
  signal dxqvwpx : std_logic_vector(2 to 2);
  signal usxsgs : real_vector(3 to 1);
  signal e : character;
  signal zmjouiz : real;
begin
  m : entity work.a
    port map (abfsl => zmjouiz, qqw => e);
  okuzvrlbyv : entity work.hkgqmzev
    port map (ywzodkvp => usxsgs, grk => tbhxpyjp, lzjyxy => uoajgkeyu);
  hoa : entity work.a
    port map (abfsl => paxgnvygmd, qqw => e);
  pawsiokiup : entity work.plm
    port map (gq => dxqvwpx, dterqgwyfz => tbhxpyjp);
  
  -- Single-driven assignments
  q <= 2#00110#;
  
  -- Multi-driven assignments
  tbhxpyjp <= 'L';
  tbhxpyjp <= tbhxpyjp;
  tbhxpyjp <= '0';
  tbhxpyjp <= tbhxpyjp;
end o;



-- Seed after: 12766822026680051656,2367547912866441307
