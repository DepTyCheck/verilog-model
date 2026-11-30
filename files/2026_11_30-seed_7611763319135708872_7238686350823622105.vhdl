-- Seed: 7611763319135708872,7238686350823622105

library ieee;
use ieee.std_logic_1164.all;

entity vbbq is
  port (wd : linkage std_logic; yvzelqrbgb : out integer_vector(3 downto 2); mmeoef : inout std_logic);
end vbbq;

architecture hxq of vbbq is
  
begin
  -- Single-driven assignments
  yvzelqrbgb <= (1_2_4_0, 4_2);
end hxq;

library ieee;
use ieee.std_logic_1164.all;

entity dliaow is
  port (rbuug : buffer real; jeen : buffer integer; ayw : buffer std_logic_vector(2 downto 3));
end dliaow;

library ieee;
use ieee.std_logic_1164.all;

architecture sh of dliaow is
  signal werti : std_logic;
  signal dudxqd : integer_vector(3 downto 2);
  signal vlrblqcjbl : integer_vector(3 downto 2);
  signal hhgxic : std_logic;
begin
  arpl : entity work.vbbq
    port map (wd => hhgxic, yvzelqrbgb => vlrblqcjbl, mmeoef => hhgxic);
  fnsomndl : entity work.vbbq
    port map (wd => hhgxic, yvzelqrbgb => dudxqd, mmeoef => werti);
  
  -- Single-driven assignments
  rbuug <= 16#7_A_9_D_5.79#;
  jeen <= 2#0_0_0_1_1#;
  
  -- Multi-driven assignments
  hhgxic <= '0';
  werti <= 'L';
end sh;

library ieee;
use ieee.std_logic_1164.all;

entity l is
  port (y : in std_logic; vdvpuggni : linkage real);
end l;

library ieee;
use ieee.std_logic_1164.all;

architecture x of l is
  signal dqtji : std_logic;
  signal etwouhiqv : integer_vector(3 downto 2);
  signal zogj : std_logic_vector(2 downto 3);
  signal sdh : integer;
  signal tdzap : real;
  signal ltdc : std_logic;
  signal nbahtpto : integer_vector(3 downto 2);
  signal jdtzvee : std_logic;
begin
  hoysti : entity work.vbbq
    port map (wd => jdtzvee, yvzelqrbgb => nbahtpto, mmeoef => ltdc);
  kgps : entity work.dliaow
    port map (rbuug => tdzap, jeen => sdh, ayw => zogj);
  ywmbxzfx : entity work.vbbq
    port map (wd => ltdc, yvzelqrbgb => etwouhiqv, mmeoef => dqtji);
end x;

entity huxsv is
  port (ycq : out real; vqvonxfrr : in integer; ssgsh : in character);
end huxsv;

library ieee;
use ieee.std_logic_1164.all;

architecture pdrnuf of huxsv is
  signal larkcjrli : std_logic_vector(2 downto 3);
  signal qnhnqsubwj : integer;
begin
  cxlyosly : entity work.dliaow
    port map (rbuug => ycq, jeen => qnhnqsubwj, ayw => larkcjrli);
  
  -- Multi-driven assignments
  larkcjrli <= larkcjrli;
  larkcjrli <= "";
  larkcjrli <= (others => '0');
end pdrnuf;



-- Seed after: 15818425954917738310,7238686350823622105
