-- Seed: 17901862514071287710,14000770986744136287

library ieee;
use ieee.std_logic_1164.all;

entity axxqxij is
  port (hpldtlmhxg : inout std_logic_vector(4 to 3); uxkivk : linkage boolean; qhsxrzzq : out integer_vector(0 downto 2));
end axxqxij;

architecture dwmqagoyv of axxqxij is
  
begin
  -- Single-driven assignments
  qhsxrzzq <= (others => 0);
  
  -- Multi-driven assignments
  hpldtlmhxg <= hpldtlmhxg;
  hpldtlmhxg <= hpldtlmhxg;
  hpldtlmhxg <= hpldtlmhxg;
end dwmqagoyv;

entity o is
  port (dze : inout bit; sdcfd : in integer; j : linkage time);
end o;

library ieee;
use ieee.std_logic_1164.all;

architecture m of o is
  signal ctewm : integer_vector(0 downto 2);
  signal tgsvo : boolean;
  signal wjxsbpbpp : integer_vector(0 downto 2);
  signal tbwoehj : boolean;
  signal wrcyk : std_logic_vector(4 to 3);
begin
  wnmioas : entity work.axxqxij
    port map (hpldtlmhxg => wrcyk, uxkivk => tbwoehj, qhsxrzzq => wjxsbpbpp);
  ngx : entity work.axxqxij
    port map (hpldtlmhxg => wrcyk, uxkivk => tgsvo, qhsxrzzq => ctewm);
  
  -- Single-driven assignments
  dze <= '1';
  
  -- Multi-driven assignments
  wrcyk <= wrcyk;
  wrcyk <= "";
  wrcyk <= (others => '0');
  wrcyk <= "";
end m;

entity bw is
  port (mqaujfkwl : buffer time);
end bw;

library ieee;
use ieee.std_logic_1164.all;

architecture yd of bw is
  signal xbuqfetlup : integer_vector(0 downto 2);
  signal djhhyte : boolean;
  signal bnce : std_logic_vector(4 to 3);
  signal b : integer;
  signal xhm : bit;
begin
  apfg : entity work.o
    port map (dze => xhm, sdcfd => b, j => mqaujfkwl);
  n : entity work.axxqxij
    port map (hpldtlmhxg => bnce, uxkivk => djhhyte, qhsxrzzq => xbuqfetlup);
end yd;



-- Seed after: 7098886119474246194,14000770986744136287
