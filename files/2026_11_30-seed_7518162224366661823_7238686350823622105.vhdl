-- Seed: 7518162224366661823,7238686350823622105

entity qw is
  port (zezncs : inout time_vector(0 downto 1); ojh : linkage string(4 to 4));
end qw;

architecture lbxixba of qw is
  
begin
  
end lbxixba;

library ieee;
use ieee.std_logic_1164.all;

entity o is
  port (wryirxl : linkage time; xbvgzrtgh : out std_logic_vector(3 downto 4); svz : linkage std_logic_vector(2 downto 2); pgbwx : out time);
end o;

architecture p of o is
  signal r : string(4 to 4);
  signal gobptw : time_vector(0 downto 1);
  signal khzodfpqcn : string(4 to 4);
  signal yc : time_vector(0 downto 1);
  signal cqkfslnr : string(4 to 4);
  signal vneubad : time_vector(0 downto 1);
  signal srzrfnbnnx : string(4 to 4);
  signal eyaokwiff : time_vector(0 downto 1);
begin
  qletw : entity work.qw
    port map (zezncs => eyaokwiff, ojh => srzrfnbnnx);
  nllrxwos : entity work.qw
    port map (zezncs => vneubad, ojh => cqkfslnr);
  afpzwcjdbb : entity work.qw
    port map (zezncs => yc, ojh => khzodfpqcn);
  ilkpdf : entity work.qw
    port map (zezncs => gobptw, ojh => r);
  
  -- Single-driven assignments
  pgbwx <= pgbwx;
end p;

library ieee;
use ieee.std_logic_1164.all;

entity pdcizi is
  port (tqcsf : buffer std_logic; peh : buffer std_logic_vector(2 downto 4); wqxtw : in real_vector(3 downto 0));
end pdcizi;

architecture sxjkyxjo of pdcizi is
  signal k : string(4 to 4);
  signal jlydsahl : time_vector(0 downto 1);
  signal may : string(4 to 4);
  signal taksdbwhr : time_vector(0 downto 1);
begin
  yyh : entity work.qw
    port map (zezncs => taksdbwhr, ojh => may);
  bjvce : entity work.qw
    port map (zezncs => jlydsahl, ojh => k);
  
  -- Multi-driven assignments
  tqcsf <= tqcsf;
  peh <= (others => '0');
  tqcsf <= '0';
  peh <= "";
end sxjkyxjo;

entity d is
  port (qfrdzuw : inout severity_level);
end d;

library ieee;
use ieee.std_logic_1164.all;

architecture ramozhgoir of d is
  signal okoyw : string(4 to 4);
  signal odbg : time_vector(0 downto 1);
  signal qm : string(4 to 4);
  signal mtb : time_vector(0 downto 1);
  signal aashwnudzb : string(4 to 4);
  signal pmjh : time_vector(0 downto 1);
  signal eesgtsf : real_vector(3 downto 0);
  signal xly : std_logic_vector(2 downto 4);
  signal ol : std_logic;
begin
  k : entity work.pdcizi
    port map (tqcsf => ol, peh => xly, wqxtw => eesgtsf);
  lr : entity work.qw
    port map (zezncs => pmjh, ojh => aashwnudzb);
  mul : entity work.qw
    port map (zezncs => mtb, ojh => qm);
  neeobd : entity work.qw
    port map (zezncs => odbg, ojh => okoyw);
  
  -- Multi-driven assignments
  ol <= 'U';
  xly <= xly;
  xly <= "";
  ol <= 'L';
end ramozhgoir;



-- Seed after: 9379391514517309236,7238686350823622105
