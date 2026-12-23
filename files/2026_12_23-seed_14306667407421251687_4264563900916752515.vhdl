-- Seed: 14306667407421251687,4264563900916752515

library ieee;
use ieee.std_logic_1164.all;

entity udepjxvihu is
  port (qcbrxocr : out std_logic_vector(1 to 4); ozcecv : in bit; d : in real; cutuazwg : linkage string(3 to 5));
end udepjxvihu;

architecture okrhrsg of udepjxvihu is
  
begin
  
end okrhrsg;

entity dly is
  port (mppf : inout character);
end dly;

library ieee;
use ieee.std_logic_1164.all;

architecture mlznsignno of dly is
  signal iqxvdsram : string(3 to 5);
  signal j : real;
  signal hyhwpbqic : std_logic_vector(1 to 4);
  signal cx : string(3 to 5);
  signal dvdglrnv : real;
  signal qhjlwyzsc : bit;
  signal e : std_logic_vector(1 to 4);
  signal wbprexhw : string(3 to 5);
  signal cseblh : real;
  signal nblnlnvzb : bit;
  signal krvw : std_logic_vector(1 to 4);
begin
  fd : entity work.udepjxvihu
    port map (qcbrxocr => krvw, ozcecv => nblnlnvzb, d => cseblh, cutuazwg => wbprexhw);
  ddmdyg : entity work.udepjxvihu
    port map (qcbrxocr => e, ozcecv => qhjlwyzsc, d => dvdglrnv, cutuazwg => cx);
  loxqakl : entity work.udepjxvihu
    port map (qcbrxocr => hyhwpbqic, ozcecv => nblnlnvzb, d => j, cutuazwg => iqxvdsram);
  
  -- Single-driven assignments
  nblnlnvzb <= '1';
  
  -- Multi-driven assignments
  hyhwpbqic <= ('1', 'U', 'L', '0');
  krvw <= "LZX0";
  krvw <= ('X', '0', 'W', 'L');
end mlznsignno;

entity klolxjzni is
  port (q : buffer boolean_vector(2 to 4));
end klolxjzni;

library ieee;
use ieee.std_logic_1164.all;

architecture yxw of klolxjzni is
  signal s : character;
  signal z : string(3 to 5);
  signal sulrw : bit;
  signal sarv : character;
  signal ghz : string(3 to 5);
  signal vgxlwptbl : real;
  signal tmmpel : bit;
  signal ogqunevj : std_logic_vector(1 to 4);
begin
  cvtvdvb : entity work.udepjxvihu
    port map (qcbrxocr => ogqunevj, ozcecv => tmmpel, d => vgxlwptbl, cutuazwg => ghz);
  d : entity work.dly
    port map (mppf => sarv);
  pfjrlmq : entity work.udepjxvihu
    port map (qcbrxocr => ogqunevj, ozcecv => sulrw, d => vgxlwptbl, cutuazwg => z);
  werngj : entity work.dly
    port map (mppf => s);
  
  -- Single-driven assignments
  q <= (FALSE, FALSE, FALSE);
  sulrw <= '1';
  tmmpel <= tmmpel;
  vgxlwptbl <= vgxlwptbl;
  
  -- Multi-driven assignments
  ogqunevj <= ogqunevj;
  ogqunevj <= "0LWW";
  ogqunevj <= "0HH-";
  ogqunevj <= ogqunevj;
end yxw;



-- Seed after: 14258954650646928673,4264563900916752515
