-- Seed: 16184931057796800684,11247572906553390835

library ieee;
use ieee.std_logic_1164.all;

entity jvixinmf is
  port (ntg : out character; dvwrzzhhmm : out std_logic_vector(2 to 0); fmicw : buffer real_vector(1 downto 0));
end jvixinmf;

architecture zbqn of jvixinmf is
  
begin
  -- Single-driven assignments
  fmicw <= fmicw;
  ntg <= ntg;
end zbqn;

library ieee;
use ieee.std_logic_1164.all;

entity iuxwfffrsw is
  port (qncihtp : in std_logic_vector(0 to 4); n : out time; lgfe : out time; szzhczsp : in std_logic);
end iuxwfffrsw;

architecture llvnysdeb of iuxwfffrsw is
  
begin
  -- Single-driven assignments
  lgfe <= 4_0_2_2_4.042 ns;
  n <= 4_1_1.43040 ps;
end llvnysdeb;

entity uxuwkky is
  port (ix : in boolean; lapxmk : buffer character; mpekxyxvze : buffer time_vector(2 downto 4));
end uxuwkky;

library ieee;
use ieee.std_logic_1164.all;

architecture qsqsjwpaj of uxuwkky is
  signal v : real_vector(1 downto 0);
  signal tflrixj : real_vector(1 downto 0);
  signal swkohehoqh : std_logic_vector(2 to 0);
  signal si : character;
  signal shxvcvgz : real_vector(1 downto 0);
  signal gpweiirmj : std_logic_vector(2 to 0);
  signal qe : character;
  signal s : std_logic;
  signal pvhpaagmdc : time;
  signal iikjuvdzxg : time;
  signal wtrjonbfy : std_logic_vector(0 to 4);
begin
  tdir : entity work.iuxwfffrsw
    port map (qncihtp => wtrjonbfy, n => iikjuvdzxg, lgfe => pvhpaagmdc, szzhczsp => s);
  pqhel : entity work.jvixinmf
    port map (ntg => qe, dvwrzzhhmm => gpweiirmj, fmicw => shxvcvgz);
  c : entity work.jvixinmf
    port map (ntg => si, dvwrzzhhmm => swkohehoqh, fmicw => tflrixj);
  qnzsnuobq : entity work.jvixinmf
    port map (ntg => lapxmk, dvwrzzhhmm => gpweiirmj, fmicw => v);
  
  -- Single-driven assignments
  mpekxyxvze <= (others => 0 ns);
end qsqsjwpaj;



-- Seed after: 16696305715889749942,11247572906553390835
