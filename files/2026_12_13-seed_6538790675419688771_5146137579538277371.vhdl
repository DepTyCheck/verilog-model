-- Seed: 6538790675419688771,5146137579538277371

entity qn is
  port (nxzwp : linkage bit; d : out boolean_vector(0 to 4); qbzwnysq : linkage real);
end qn;

architecture ymu of qn is
  
begin
  -- Single-driven assignments
  d <= (TRUE, FALSE, FALSE, TRUE, FALSE);
end ymu;

entity bp is
  port (h : linkage real; idwk : linkage time; nkyxy : linkage time);
end bp;

architecture pjgpmkod of bp is
  signal zfrkepn : real;
  signal binbmbgq : boolean_vector(0 to 4);
  signal mnj : bit;
  signal a : real;
  signal selgso : boolean_vector(0 to 4);
  signal zbnazsh : bit;
begin
  sbtfj : entity work.qn
    port map (nxzwp => zbnazsh, d => selgso, qbzwnysq => a);
  m : entity work.qn
    port map (nxzwp => mnj, d => binbmbgq, qbzwnysq => zfrkepn);
end pjgpmkod;

library ieee;
use ieee.std_logic_1164.all;

entity hwuazxkpp is
  port (fbtobker : linkage std_logic_vector(3 downto 3); djuqaypg : in std_logic_vector(1 to 1); n : linkage std_logic);
end hwuazxkpp;

architecture vhi of hwuazxkpp is
  signal ofsafzilh : time;
  signal lel : time;
  signal ugci : real;
  signal nbhotlr : real;
  signal qzxne : boolean_vector(0 to 4);
  signal atfhqxyb : bit;
  signal p : real;
  signal ngdx : boolean_vector(0 to 4);
  signal qjygwzdz : bit;
  signal redwm : real;
  signal tlk : boolean_vector(0 to 4);
  signal wvhftb : bit;
begin
  vf : entity work.qn
    port map (nxzwp => wvhftb, d => tlk, qbzwnysq => redwm);
  rmcgams : entity work.qn
    port map (nxzwp => qjygwzdz, d => ngdx, qbzwnysq => p);
  wpzttln : entity work.qn
    port map (nxzwp => atfhqxyb, d => qzxne, qbzwnysq => nbhotlr);
  yklaipxv : entity work.bp
    port map (h => ugci, idwk => lel, nkyxy => ofsafzilh);
end vhi;

entity pjqnnyd is
  port (sv : in integer; wmfepm : in real);
end pjqnnyd;

architecture odkeno of pjqnnyd is
  
begin
  
end odkeno;



-- Seed after: 12845694586187094213,5146137579538277371
