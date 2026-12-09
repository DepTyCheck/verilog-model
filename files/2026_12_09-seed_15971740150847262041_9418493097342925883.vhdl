-- Seed: 15971740150847262041,9418493097342925883

library ieee;
use ieee.std_logic_1164.all;

entity vekgxc is
  port (wpqwxsjtob : out std_logic_vector(1 downto 4); m : inout real; bwre : inout std_logic; qzedvrnaoq : inout std_logic_vector(2 downto 3));
end vekgxc;

architecture pv of vekgxc is
  
begin
  -- Single-driven assignments
  m <= m;
end pv;

entity vayi is
  port (xwd : buffer boolean);
end vayi;

library ieee;
use ieee.std_logic_1164.all;

architecture hyvgc of vayi is
  signal hf : std_logic_vector(2 downto 3);
  signal ncus : std_logic;
  signal hwwjydxm : real;
  signal ymj : std_logic_vector(1 downto 4);
  signal vjgyykurw : std_logic;
  signal bxajwsjit : real;
  signal wtwjajoghr : std_logic_vector(2 downto 3);
begin
  lp : entity work.vekgxc
    port map (wpqwxsjtob => wtwjajoghr, m => bxajwsjit, bwre => vjgyykurw, qzedvrnaoq => wtwjajoghr);
  ebq : entity work.vekgxc
    port map (wpqwxsjtob => ymj, m => hwwjydxm, bwre => ncus, qzedvrnaoq => hf);
  
  -- Single-driven assignments
  xwd <= FALSE;
  
  -- Multi-driven assignments
  vjgyykurw <= 'U';
  ymj <= (others => '0');
  wtwjajoghr <= wtwjajoghr;
end hyvgc;



-- Seed after: 9468394105963400784,9418493097342925883
