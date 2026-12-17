-- Seed: 8141505838917908886,14000770986744136287

entity bgjtsc is
  port (nuqqut : linkage boolean; puxs : linkage real; gwro : linkage real; dbjdsanyo : out integer);
end bgjtsc;

architecture nk of bgjtsc is
  
begin
  
end nk;

entity ebf is
  port (eiivvvkjic : linkage integer; b : inout boolean);
end ebf;

architecture rqrcvfoa of ebf is
  signal bco : integer;
  signal xgnp : real;
  signal k : real;
  signal bbhuvi : integer;
  signal orossdpzpp : real;
  signal i : real;
  signal xl : boolean;
  signal svvoz : integer;
  signal cyyludqtl : real;
  signal xjbncfeulz : real;
  signal f : boolean;
begin
  omtimmjrzz : entity work.bgjtsc
    port map (nuqqut => f, puxs => xjbncfeulz, gwro => cyyludqtl, dbjdsanyo => svvoz);
  djm : entity work.bgjtsc
    port map (nuqqut => xl, puxs => i, gwro => orossdpzpp, dbjdsanyo => bbhuvi);
  jzxnwqs : entity work.bgjtsc
    port map (nuqqut => b, puxs => k, gwro => xgnp, dbjdsanyo => bco);
end rqrcvfoa;

library ieee;
use ieee.std_logic_1164.all;

entity cfnu is
  port (tjbrj : out time; hmqs : in boolean; qkjk : in string(2 downto 3); htxkwezq : linkage std_logic);
end cfnu;

architecture fovzcj of cfnu is
  signal zlreaivfj : integer;
  signal f : real;
  signal qd : real;
  signal chld : boolean;
  signal jyojb : integer;
  signal soanyzu : real;
  signal cj : real;
  signal ajyuckf : boolean;
  signal sxvpdkzy : integer;
  signal usujnu : real;
  signal wjulvehr : real;
  signal qevjkdo : boolean;
  signal nisyzm : integer;
  signal rhzce : real;
  signal dhyvsqkb : real;
  signal dxqdmodz : boolean;
begin
  a : entity work.bgjtsc
    port map (nuqqut => dxqdmodz, puxs => dhyvsqkb, gwro => rhzce, dbjdsanyo => nisyzm);
  orpt : entity work.bgjtsc
    port map (nuqqut => qevjkdo, puxs => wjulvehr, gwro => usujnu, dbjdsanyo => sxvpdkzy);
  ysgjf : entity work.bgjtsc
    port map (nuqqut => ajyuckf, puxs => cj, gwro => soanyzu, dbjdsanyo => jyojb);
  qspk : entity work.bgjtsc
    port map (nuqqut => chld, puxs => qd, gwro => f, dbjdsanyo => zlreaivfj);
end fovzcj;

library ieee;
use ieee.std_logic_1164.all;

entity c is
  port (qcaieticp : out std_logic_vector(4 downto 2));
end c;

library ieee;
use ieee.std_logic_1164.all;

architecture dgj of c is
  signal zmggkds : boolean;
  signal aitdzega : integer;
  signal yovuwoq : integer;
  signal grp : real;
  signal cryvbcow : real;
  signal jj : std_logic;
  signal fn : string(2 downto 3);
  signal lxichgmtmy : boolean;
  signal zudcwpqxs : time;
begin
  bpjvxuqos : entity work.cfnu
    port map (tjbrj => zudcwpqxs, hmqs => lxichgmtmy, qkjk => fn, htxkwezq => jj);
  ng : entity work.bgjtsc
    port map (nuqqut => lxichgmtmy, puxs => cryvbcow, gwro => grp, dbjdsanyo => yovuwoq);
  mpybijcro : entity work.ebf
    port map (eiivvvkjic => aitdzega, b => zmggkds);
  
  -- Single-driven assignments
  fn <= fn;
  
  -- Multi-driven assignments
  qcaieticp <= ('1', 'L', 'U');
  qcaieticp <= "0LU";
end dgj;



-- Seed after: 5724689678395315779,14000770986744136287
