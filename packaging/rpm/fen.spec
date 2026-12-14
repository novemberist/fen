# Paket für Fedora (COPR). Quellarchiv aus tools/release.sh; Ablauf der Veröffentlichung: docs/intern/verteilung.md
# Profil dist ohne -g: kein Debuginfo-Paket.
%global debug_package %{nil}

Name:           fen
Version:        0.1.0
Release:        1%{?dist}
Summary:        3D game engine with editor, scripted in Fennel
# Fen, SMAA, CORTAO und Fennel: MIT; fortran-sdl3 (statisch im Programm): ISC; Schriften: Adwaita OFL-1.1,
# Liberation OFL-1.1-RFN. Einzelheiten in LICENSE.md.
License:        MIT AND ISC AND OFL-1.1 AND OFL-1.1-RFN
URL:            https://github.com/novemberist/fen
Source0:        %{url}/releases/download/v%{version}/fen-%{version}.tar.gz

# Profil dist: x86-64-v2.
ExclusiveArch:  x86_64

BuildRequires:  gcc-gfortran
BuildRequires:  fortran-fpm
BuildRequires:  glslc
BuildRequires:  fennel
BuildRequires:  lua
BuildRequires:  luajit
BuildRequires:  luajit-devel
BuildRequires:  python3
BuildRequires:  SDL3-devel
BuildRequires:  SDL3_image-devel
BuildRequires:  desktop-file-utils
BuildRequires:  appstream

# Packer (python3) und Übersetzer der Projektskripte (lua, luajit) laufen aus der Installation.
Requires:       python3
Requires:       lua
Requires:       luajit
Requires:       vulkan-loader
Requires:       hicolor-icon-theme
Recommends:     mesa-vulkan-drivers
# Fennel liegt als vendor/fennel.lua in der Installation, die SDL3-Bindung ist statisch im Programm.
Provides:       bundled(lua-fennel)
Provides:       bundled(fortran-sdl3)

%description
Fen is a lightweight 3D game engine written in Fortran, rendering with SDL3 GPU
(Vulkan). Games are written in Fennel and run on LuaJIT. The built-in editor
edits scenes, materials, animations and scripts and exports a project as a
folder that players start without the engine.

%prep
%autosetup

%build
PROFILE=dist ./build.sh

%install
# Das Programm aus %%build, ohne neu zu bauen.
program="$(PROFILE=dist FPM_COMMAND=run ./build.sh fen --runner echo | tail -n 1)"
PROFILE=dist ./build.sh install --system --destdir %{buildroot} --libdir %{_libdir} --prefix %{_prefix} \
    --program "$program"
cp -p %{buildroot}%{_libdir}/fen/vendor/fennel-LICENSE.txt fennel-LICENSE.txt
cp -p vendor/fortran-sdl3/LICENCE fortran-sdl3-LICENCE

%check
FEN_ROOT=%{buildroot}%{_libdir}/fen %{buildroot}%{_libdir}/fen/fen --version | grep -q '^fen %{version} (Commit '
desktop-file-validate %{buildroot}%{_datadir}/applications/io.github.novemberist.fen.desktop
appstreamcli validate --no-net %{buildroot}%{_metainfodir}/io.github.novemberist.fen.metainfo.xml

%files
%license LICENSE.md fennel-LICENSE.txt fortran-sdl3-LICENCE
%license assets/fonts/LiberationSans-LICENSE.txt assets/fonts/Adwaita-LICENSE.txt
%doc README.md
%{_bindir}/fen
%{_libdir}/fen/
%{_datadir}/applications/io.github.novemberist.fen.desktop
%{_datadir}/icons/hicolor/scalable/apps/io.github.novemberist.fen.svg
%{_datadir}/mime/packages/io.github.novemberist.fen.xml
%{_metainfodir}/io.github.novemberist.fen.metainfo.xml

%changelog
* Mon Dec 14 2026 Alexander Koppe <koppe@posteo.de> - 0.1.0-1
- Erste Fassung
