-- Seed: 15664195268679603625,17111002878717095789

library ieee;
use ieee.std_logic_1164.all;

entity n is
  port (oxrihz : inout time_vector(3 to 2); v : in std_logic; ctbobypq : in real);
end n;

architecture isosv of n is
  
begin
  -- Single-driven assignments
  oxrihz <= (others => 0 ns);
end isosv;

library ieee;
use ieee.std_logic_1164.all;

entity pnhsm is
  port (jtcallu : inout std_logic_vector(2 downto 4); ffhivwvwua : out std_logic; texeu : buffer real);
end pnhsm;

library ieee;
use ieee.std_logic_1164.all;

architecture fbyunmj of pnhsm is
  signal inzwj : time_vector(3 to 2);
  signal nwgjvi : std_logic;
  signal wxk : time_vector(3 to 2);
  signal cztrqrj : real;
  signal mqnga : std_logic;
  signal nwbjhunvle : time_vector(3 to 2);
  signal ymgupehtvu : real;
  signal pdwk : std_logic;
  signal kchhxzkc : time_vector(3 to 2);
begin
  pxghkvqtxn : entity work.n
    port map (oxrihz => kchhxzkc, v => pdwk, ctbobypq => ymgupehtvu);
  jwa : entity work.n
    port map (oxrihz => nwbjhunvle, v => mqnga, ctbobypq => cztrqrj);
  ccex : entity work.n
    port map (oxrihz => wxk, v => nwgjvi, ctbobypq => texeu);
  leemst : entity work.n
    port map (oxrihz => inzwj, v => ffhivwvwua, ctbobypq => texeu);
  
  -- Single-driven assignments
  texeu <= texeu;
  cztrqrj <= texeu;
  ymgupehtvu <= texeu;
  
  -- Multi-driven assignments
  nwgjvi <= ffhivwvwua;
end fbyunmj;

library ieee;
use ieee.std_logic_1164.all;

entity oljlsrn is
  port (ueiff : out std_logic);
end oljlsrn;

architecture uqqrybcetm of oljlsrn is
  
begin
  
end uqqrybcetm;

library ieee;
use ieee.std_logic_1164.all;

entity ay is
  port (s : in integer; iwedhs : out std_logic_vector(1 downto 3));
end ay;

library ieee;
use ieee.std_logic_1164.all;

architecture cgnbikjsj of ay is
  signal dskty : real;
  signal lrssiazg : time_vector(3 to 2);
  signal gbs : std_logic;
  signal wjvttad : real;
  signal ifbf : std_logic;
begin
  yahxieq : entity work.pnhsm
    port map (jtcallu => iwedhs, ffhivwvwua => ifbf, texeu => wjvttad);
  tvzb : entity work.oljlsrn
    port map (ueiff => gbs);
  x : entity work.n
    port map (oxrihz => lrssiazg, v => ifbf, ctbobypq => dskty);
  
  -- Single-driven assignments
  dskty <= wjvttad;
  
  -- Multi-driven assignments
  iwedhs <= "";
  ifbf <= 'H';
  iwedhs <= iwedhs;
end cgnbikjsj;



-- Seed after: 14981520818278706711,17111002878717095789
