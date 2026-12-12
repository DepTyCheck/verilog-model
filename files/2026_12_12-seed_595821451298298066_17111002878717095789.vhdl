-- Seed: 595821451298298066,17111002878717095789

library ieee;
use ieee.std_logic_1164.all;

entity xgof is
  port (igbkwgq : out std_logic; oq : in std_logic; cjstjjp : in time_vector(0 downto 4); yaseiddyi : in time);
end xgof;

architecture zfwvg of xgof is
  
begin
  -- Multi-driven assignments
  igbkwgq <= oq;
  igbkwgq <= igbkwgq;
end zfwvg;

library ieee;
use ieee.std_logic_1164.all;

entity ouwks is
  port ( dvqvvk : in std_logic_vector(0 downto 0)
  ; xyxbal : out std_logic_vector(1 downto 0)
  ; iaeze : inout std_logic
  ; afpybqev : inout std_logic_vector(3 to 2)
  );
end ouwks;

library ieee;
use ieee.std_logic_1164.all;

architecture dbd of ouwks is
  signal rlyyitj : time;
  signal gydke : time_vector(0 downto 4);
  signal xodr : std_logic;
  signal icbqd : std_logic;
  signal dibg : time;
  signal uxakrhszlq : time_vector(0 downto 4);
  signal ktciai : std_logic;
  signal vcy : std_logic;
begin
  rcxxnkk : entity work.xgof
    port map (igbkwgq => vcy, oq => ktciai, cjstjjp => uxakrhszlq, yaseiddyi => dibg);
  jdxxpyhp : entity work.xgof
    port map (igbkwgq => icbqd, oq => xodr, cjstjjp => gydke, yaseiddyi => rlyyitj);
  
  -- Multi-driven assignments
  icbqd <= 'W';
  xodr <= 'X';
end dbd;



-- Seed after: 10161112989965153047,17111002878717095789
