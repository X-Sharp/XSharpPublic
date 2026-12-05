using System;
using System.IO;
using XSharpModel;
using Xunit;

namespace XSharp.LanguageService.Tests
{
    // XAssembly asks the disk at most once per DiskCheckInterval whether its DLL exists or changed
    public class XAssemblyDiskCheckTests : IDisposable
    {
        private readonly TimeSpan _savedInterval;
        private readonly string _dir;
        private readonly string _path;

        public XAssemblyDiskCheckTests()
        {
            _savedInterval = XAssembly.DiskCheckInterval;
            _dir = Path.Combine(Path.GetTempPath(), "XAssemblyDiskCheckTests", Guid.NewGuid().ToString("N"));
            Directory.CreateDirectory(_dir);
            _path = Path.Combine(_dir, "Sample.dll");
        }

        public void Dispose()
        {
            XAssembly.DiskCheckInterval = _savedInterval;
            try
            {
                Directory.Delete(_dir, true);
            }
            catch (IOException)
            {
            }
        }

        private void CopySampleDll()
        {
            File.Copy(typeof(Assert).Assembly.Location, _path, true);
        }

        private XAssembly CreateAssembly()
        {
            CopySampleDll();
            return new XAssembly(_path, DateTime.MinValue);
        }

        private DateTime MakeOlder()
        {
            var t = File.GetLastWriteTime(_path).AddMinutes(-10);
            File.SetLastWriteTime(_path, t);
            return t;
        }

        [Fact]
        public void Construct_IsNotModified()
        {
            XAssembly.DiskCheckInterval = TimeSpan.FromHours(1);
            var asm = CreateAssembly();
            Assert.True(asm.Exists);
            Assert.False(asm.IsModifiedOnDisk);
        }

        [Fact]
        public void Modified_IsThrottled_ThenSeen()
        {
            XAssembly.DiskCheckInterval = TimeSpan.FromHours(1);
            var asm = CreateAssembly();
            var t = MakeOlder();
            Assert.False(asm.IsModifiedOnDisk);
            XAssembly.DiskCheckInterval = TimeSpan.Zero;
            Assert.True(asm.IsModifiedOnDisk);
            asm.Refresh();
            Assert.False(asm.IsModifiedOnDisk);
            Assert.Equal(t, asm.LastChanged);
        }

        [Fact]
        public void Exists_IsThrottled_ThenSeesDeletion()
        {
            XAssembly.DiskCheckInterval = TimeSpan.FromHours(1);
            var asm = CreateAssembly();
            File.Delete(_path);
            Assert.True(asm.Exists);
            XAssembly.DiskCheckInterval = TimeSpan.Zero;
            Assert.False(asm.Exists);
            asm.Refresh();
        }

        [Fact]
        public void Exists_IsThrottled_ThenSeesNewFile()
        {
            XAssembly.DiskCheckInterval = TimeSpan.FromHours(1);
            var asm = new XAssembly(_path, DateTime.MinValue);
            Assert.False(asm.Exists);
            CopySampleDll();
            Assert.False(asm.Exists);
            XAssembly.DiskCheckInterval = TimeSpan.Zero;
            Assert.True(asm.Exists);
        }

        [Fact]
        public void GetType_OnMissingDll_IsThrottled()
        {
            XAssembly.DiskCheckInterval = TimeSpan.FromHours(1);
            var asm = new XAssembly(_path, DateTime.MinValue);
            Assert.Null(asm.GetType("Xunit.Assert"));
            CopySampleDll();
            Assert.Null(asm.GetType("Xunit.Assert"));
            XAssembly.DiskCheckInterval = TimeSpan.Zero;
            Assert.NotNull(asm.GetType("Xunit.Assert"));
        }

        [Fact]
        public void Refresh_AfterRebuild_IncrementsReadCount()
        {
            XAssembly.DiskCheckInterval = TimeSpan.Zero;
            var asm = CreateAssembly();
            var before = asm.ReadCount;
            asm.Refresh();
            Assert.Equal(before, asm.ReadCount);
            MakeOlder();
            asm.Refresh();
            Assert.Equal(before + 1, asm.ReadCount);
        }

        [Fact]
        public void Read_UsesFreshProbe()
        {
            XAssembly.DiskCheckInterval = TimeSpan.FromHours(1);
            var asm = CreateAssembly();
            var t = MakeOlder();
            asm.Read();
            Assert.Equal(t, asm.LastChanged);
            Assert.False(asm.IsModifiedOnDisk);
        }
    }
}
