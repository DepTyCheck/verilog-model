-- Seed: 12395408857920707584,4264563900916752515

entity rzvbizrn is
  port (mesbrn : in real; g : buffer time);
end rzvbizrn;

architecture lwyz of rzvbizrn is
  
begin
  -- Single-driven assignments
  g <= 403 us;
end lwyz;

entity buttnzizis is
  port (nwauhlgwec : buffer integer; zfeadfdmd : buffer time; tfxhuvn : linkage time);
end buttnzizis;

architecture garnh of buttnzizis is
  signal aaydlwn : real;
  signal yyu : time;
  signal anifrzx : time;
  signal tyxm : real;
begin
  aqibk : entity work.rzvbizrn
    port map (mesbrn => tyxm, g => anifrzx);
  tonp : entity work.rzvbizrn
    port map (mesbrn => tyxm, g => yyu);
  ql : entity work.rzvbizrn
    port map (mesbrn => aaydlwn, g => zfeadfdmd);
  
  -- Single-driven assignments
  tyxm <= tyxm;
  aaydlwn <= tyxm;
  nwauhlgwec <= nwauhlgwec;
end garnh;

library ieee;
use ieee.std_logic_1164.all;

entity iegpb is
  port (wtko : linkage time; mxop : buffer integer; jk : inout std_logic; pphzmo : linkage real);
end iegpb;

architecture scakwu of iegpb is
  signal s : time;
  signal mzqgeok : time;
  signal oljwmrubm : time;
  signal ujoofc : time;
  signal a : integer;
  signal jvcouu : time;
  signal tyoi : integer;
begin
  zpnzfrgu : entity work.buttnzizis
    port map (nwauhlgwec => tyoi, zfeadfdmd => jvcouu, tfxhuvn => wtko);
  tcrq : entity work.buttnzizis
    port map (nwauhlgwec => a, zfeadfdmd => ujoofc, tfxhuvn => oljwmrubm);
  izgfdhsow : entity work.buttnzizis
    port map (nwauhlgwec => mxop, zfeadfdmd => mzqgeok, tfxhuvn => s);
  
  -- Multi-driven assignments
  jk <= jk;
  jk <= jk;
  jk <= jk;
end scakwu;



-- Seed after: 12454561784898774303,4264563900916752515
