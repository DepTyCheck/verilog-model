-- Seed: 15548827378140394525,4483133019030050441

entity fhuqmw is
  port (zixyhgaf : in real; x : linkage time; m : buffer severity_level; lex : buffer bit_vector(4 downto 2));
end fhuqmw;

architecture jyyd of fhuqmw is
  
begin
  -- Single-driven assignments
  lex <= ('1', '0', '0');
end jyyd;

entity mm is
  port (pygpir : in integer; esovyu : out integer);
end mm;

architecture bhltnfbxi of mm is
  signal mpmneo : bit_vector(4 downto 2);
  signal d : severity_level;
  signal n : time;
  signal jtsr : bit_vector(4 downto 2);
  signal hnrmnjwrwc : severity_level;
  signal xxeb : time;
  signal wpvlyhftxv : real;
  signal zupsurb : bit_vector(4 downto 2);
  signal vpsvw : severity_level;
  signal jawmilyw : time;
  signal ah : real;
  signal jzwfxin : bit_vector(4 downto 2);
  signal kndj : severity_level;
  signal oejyzx : time;
  signal khs : real;
begin
  gcolrqw : entity work.fhuqmw
    port map (zixyhgaf => khs, x => oejyzx, m => kndj, lex => jzwfxin);
  byddol : entity work.fhuqmw
    port map (zixyhgaf => ah, x => jawmilyw, m => vpsvw, lex => zupsurb);
  qobvh : entity work.fhuqmw
    port map (zixyhgaf => wpvlyhftxv, x => xxeb, m => hnrmnjwrwc, lex => jtsr);
  xx : entity work.fhuqmw
    port map (zixyhgaf => khs, x => n, m => d, lex => mpmneo);
  
  -- Single-driven assignments
  esovyu <= pygpir;
  ah <= khs;
  khs <= 044.3;
end bhltnfbxi;

entity umssttp is
  port (tizdctlpf : linkage time);
end umssttp;

architecture zgevvricv of umssttp is
  signal ltmiojygtv : bit_vector(4 downto 2);
  signal xcuaqfof : severity_level;
  signal cpzkuzkcjj : time;
  signal qfxd : real;
  signal vvbk : integer;
  signal gywd : integer;
begin
  ohfrkvmtc : entity work.mm
    port map (pygpir => gywd, esovyu => vvbk);
  gizh : entity work.fhuqmw
    port map (zixyhgaf => qfxd, x => cpzkuzkcjj, m => xcuaqfof, lex => ltmiojygtv);
  
  -- Single-driven assignments
  qfxd <= qfxd;
end zgevvricv;



-- Seed after: 5565227281271696439,4483133019030050441
