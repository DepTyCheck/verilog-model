-- Seed: 13969422084569185616,18332943743717102771

library ieee;
use ieee.std_logic_1164.all;

entity trmckqr is
  port (pj : in std_logic; fsytxirn : buffer integer; bffgqyx : inout std_logic);
end trmckqr;

architecture zmperu of trmckqr is
  
begin
  -- Multi-driven assignments
  bffgqyx <= '-';
  bffgqyx <= 'Z';
  bffgqyx <= bffgqyx;
  bffgqyx <= 'Z';
end zmperu;

library ieee;
use ieee.std_logic_1164.all;

entity x is
  port (c : inout real; tcjwzjprbv : out bit_vector(1 to 0); rmze : out std_logic);
end x;

library ieee;
use ieee.std_logic_1164.all;

architecture kbcpunv of x is
  signal slecynvipl : integer;
  signal wsgq : std_logic;
  signal hljpq : std_logic;
  signal y : integer;
  signal ymz : integer;
  signal mwo : std_logic;
begin
  v : entity work.trmckqr
    port map (pj => mwo, fsytxirn => ymz, bffgqyx => rmze);
  jbtpcy : entity work.trmckqr
    port map (pj => mwo, fsytxirn => y, bffgqyx => hljpq);
  eemijx : entity work.trmckqr
    port map (pj => wsgq, fsytxirn => slecynvipl, bffgqyx => rmze);
  
  -- Single-driven assignments
  c <= c;
  
  -- Multi-driven assignments
  wsgq <= 'H';
  hljpq <= rmze;
  wsgq <= hljpq;
end kbcpunv;

entity drj is
  port (vfpshjgiqh : in time; uvthdtlqsj : buffer real; ueulfyr : out boolean);
end drj;

library ieee;
use ieee.std_logic_1164.all;

architecture qltgdr of drj is
  signal m : std_logic;
  signal dxm : bit_vector(1 to 0);
  signal uspwklpupe : real;
  signal tkjvutv : std_logic;
  signal goawrvso : integer;
  signal qt : integer;
  signal huzxtgaapl : std_logic;
begin
  blqs : entity work.trmckqr
    port map (pj => huzxtgaapl, fsytxirn => qt, bffgqyx => huzxtgaapl);
  qtylma : entity work.trmckqr
    port map (pj => huzxtgaapl, fsytxirn => goawrvso, bffgqyx => tkjvutv);
  owcabmy : entity work.x
    port map (c => uspwklpupe, tcjwzjprbv => dxm, rmze => m);
  
  -- Single-driven assignments
  ueulfyr <= TRUE;
  uvthdtlqsj <= uvthdtlqsj;
end qltgdr;

entity mmzyddwa is
  port (yrpl : inout character; qfzsaxpan : out boolean; aygythojw : linkage real);
end mmzyddwa;

library ieee;
use ieee.std_logic_1164.all;

architecture hyhwtw of mmzyddwa is
  signal chanbjiuml : real;
  signal zhkwuftz : time;
  signal ny : std_logic;
  signal eiqlir : integer;
  signal eimldfc : std_logic;
  signal yjyjp : std_logic;
  signal ihm : integer;
  signal fve : std_logic;
  signal zkhakk : std_logic;
  signal iicfbve : bit_vector(1 to 0);
  signal knpq : real;
begin
  yeywd : entity work.x
    port map (c => knpq, tcjwzjprbv => iicfbve, rmze => zkhakk);
  i : entity work.trmckqr
    port map (pj => fve, fsytxirn => ihm, bffgqyx => yjyjp);
  xfsnhef : entity work.trmckqr
    port map (pj => eimldfc, fsytxirn => eiqlir, bffgqyx => ny);
  pfaj : entity work.drj
    port map (vfpshjgiqh => zhkwuftz, uvthdtlqsj => chanbjiuml, ueulfyr => qfzsaxpan);
  
  -- Single-driven assignments
  zhkwuftz <= 42032 ns;
  yrpl <= yrpl;
  
  -- Multi-driven assignments
  zkhakk <= '-';
end hyhwtw;



-- Seed after: 559297979215022545,18332943743717102771
